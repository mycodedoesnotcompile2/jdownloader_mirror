package jd.controlling.accountchecker;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.Iterator;
import java.util.LinkedList;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;

import org.appwork.exceptions.WTFException;

import jd.controlling.AccountController;
import jd.plugins.Account;
import jd.plugins.AccountInfo;

public class AccountChecker {
    public static enum State {
        WAITING,
        RUNNING,
        CHECKED,
        ABORT
    }

    public class AccountCheckJob {
        private final Account                account;
        private final AtomicReference<State> state = new AtomicReference<State>(State.WAITING);
        private final boolean                force;
        private volatile AccountInfo         ai    = null;

        private AccountCheckJob(Account account, boolean force) {
            this.account = account;
            this.force = force;
            /* Counted here, so every job that notifyRemove counts as done has been counted as requested before. */
            jobsRequested.incrementAndGet();
            accountJobs.add(this);
        }

        public boolean isForce() {
            return force;
        }

        public Account getAccount() {
            return account;
        }

        public AccountCheckJob(Account account) {
            this(account, false);
        }

        protected void check() {
            if (!state.compareAndSet(State.WAITING, State.RUNNING)) {
                return;
            }
            try {
                ai = AccountController.getInstance().updateAccountInfo(account, force);
            } finally {
                /* Same lock as waitChecked: It must not return before the job has been removed. */
                synchronized (AccountCheckJob.this) {
                    if (state.compareAndSet(State.RUNNING, State.CHECKED)) {
                        notifyRemove();
                    }
                }
            }
        }

        private synchronized boolean notifyRemove() {
            if (accountJobs.remove(this)) {
                jobsDone.incrementAndGet();
                notifyAll();
                return true;
            }
            return false;
        }

        /** Finishes this job without a check, because it has been removed from the queue by {@link AccountChecker#abort(Account)}. */
        protected synchronized boolean abort() {
            abortLoop: while (true) {
                final State state = getState();
                switch (state) {
                case CHECKED:
                case ABORT:
                    return false;
                default:
                    if (this.state.compareAndSet(state, State.ABORT)) {
                        break abortLoop;
                    }
                    break;
                }
            }
            return notifyRemove();
        }

        public State getState() {
            return this.state.get();
        }

        public boolean isChecked() {
            final State state = getState();
            switch (state) {
            case CHECKED:
            case ABORT:
                return true;
            default:
                return false;
            }
        }

        public boolean isChecking() {
            return State.RUNNING == getState();
        }

        public AccountInfo getAccountInfo() {
            return ai;
        }

        public AccountInfo waitChecked() {
            synchronized (AccountCheckJob.this) {
                while (!isChecked()) {
                    try {
                        AccountCheckJob.this.wait();
                    } catch (InterruptedException e) {
                        return null;
                    }
                }
            }
            return ai;
        }
    }

    private static AccountChecker                              INSTANCE      = new AccountChecker();
    private final HashMap<String, Thread>                      checkThreads  = new HashMap<String, Thread>();
    private final HashMap<String, LinkedList<AccountCheckJob>> jobs          = new HashMap<String, LinkedList<AccountCheckJob>>();
    private final CopyOnWriteArrayList<Object>                 accountJobs   = new CopyOnWriteArrayList<Object>();
    private final AtomicLong                                   jobsRequested = new AtomicLong(0);
    private final AtomicLong                                   jobsDone      = new AtomicLong(0);
    private final AccountCheckerEventSender                    eventSender   = new AccountCheckerEventSender();;

    /**
     * @return the eventSender
     */
    public AccountCheckerEventSender getEventSender() {
        return eventSender;
    }

    public static AccountChecker getInstance() {
        return INSTANCE;
    }

    private AccountChecker() {
    }

    public AccountCheckJob check(Account account, boolean force) {
        AccountCheckJob ret = null;
        boolean started = false;
        Thread thread = null;
        synchronized (AccountChecker.this) {
            /* get joblist for same host */
            final String hoster = account.getHoster();
            if (hoster == null) {
                throw new WTFException("no hoster?");
            }
            LinkedList<AccountCheckJob> list = jobs.get(hoster);
            if (list == null) {
                list = new LinkedList<AccountCheckJob>();
                jobs.put(hoster, list);
            }
            /* add job to joblist */
            ret = new AccountCheckJob(account, force);
            list.add(ret);
            /* get thread to check this hoster */
            thread = checkThreads.get(hoster);
            if (thread == null || !thread.isAlive()) {
                started = checkThreads.isEmpty();
                thread = new AccountCheckerThread() {
                    @Override
                    public void run() {
                        AccountCheckJob job = null;
                        boolean stopped = false;
                        while (true) {
                            synchronized (AccountChecker.this) {
                                /*
                                 * Clear an interrupt of abort(Account) that arrived after its job was already finished, so it does not hit
                                 * the next job.
                                 */
                                Thread.interrupted();
                                final LinkedList<AccountCheckJob> joblist = jobs.get(hoster);
                                if (joblist != null && joblist.size() > 0) {
                                    job = joblist.removeFirst();
                                    /* Set inside the lock, so abort(Account) always finds the job either in the queue or in this thread. */
                                    this.setJob(job);
                                } else {
                                    jobs.remove(hoster);
                                    checkThreads.remove(hoster);
                                    stopped = checkThreads.isEmpty();
                                    break;
                                }
                            }
                            try {
                                job.check();
                            } catch (final Throwable e) {
                                e.printStackTrace();
                            } finally {
                                this.setJob(null);
                            }
                        }
                        if (stopped) {
                            eventSender.fireEvent(new AccountCheckerEvent(AccountChecker.this, AccountCheckerEvent.Types.CHECK_STOPPED, null));
                        }
                    }

                    @Override
                    public boolean isVerbose() {
                        return true;
                    }

                    @Override
                    public boolean isDebug() {
                        return true;
                    }
                };
                thread.setName("AccountChecker: " + hoster);
                thread.setDaemon(true);
                checkThreads.put(hoster, thread);
                thread.start();
            }
        }
        if (started) {
            this.eventSender.fireEvent(new AccountCheckerEvent(this, AccountCheckerEvent.Types.CHECK_STARTED, null));
        }
        return ret;
    }

    public boolean isRunning() {
        return this.jobsRequested.get() != this.jobsDone.get();
    }

    /**
     * Aborts the checks of the given account, e.g. because the account has been removed or disabled: Waiting checks are dropped, a running
     * check is interrupted. The interrupt also ends a pending login captcha of that check (including its captcha solvers). A check that
     * calls this for its own account is not interrupted.
     */
    public void abort(final Account account) {
        if (account == null) {
            return;
        }
        final List<AccountCheckJob> dropped = new ArrayList<AccountCheckJob>();
        synchronized (AccountChecker.this) {
            for (final LinkedList<AccountCheckJob> list : jobs.values()) {
                for (final Iterator<AccountCheckJob> it = list.iterator(); it.hasNext();) {
                    final AccountCheckJob job = it.next();
                    if (job.getAccount() == account) {
                        it.remove();
                        dropped.add(job);
                    }
                }
            }
            for (final Thread thread : checkThreads.values()) {
                if (thread instanceof AccountCheckerThread && thread != Thread.currentThread()) {
                    ((AccountCheckerThread) thread).interruptJob(account);
                }
            }
        }
        for (final AccountCheckJob job : dropped) {
            job.abort();
        }
    }

    public boolean contains(final Account account) {
        return this.accountJobs.contains(new Object() {
            @Override
            public boolean equals(Object obj) {
                if (!(obj instanceof AccountCheckJob)) {
                    return false;
                }
                return ((AccountCheckJob) obj).getAccount() == account;
            }
        });
    }
}
