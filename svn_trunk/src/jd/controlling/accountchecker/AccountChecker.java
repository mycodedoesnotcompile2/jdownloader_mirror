package jd.controlling.accountchecker;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.Iterator;
import java.util.LinkedList;
import java.util.List;
import java.util.concurrent.atomic.AtomicLong;

import jd.controlling.AccountController;
import jd.plugins.Account;
import jd.plugins.AccountInfo;

import org.appwork.exceptions.WTFException;

public class AccountChecker {

    public class AccountCheckJob {

        private final Account        account;
        private volatile boolean     isChecked  = false;
        private volatile boolean     isChecking = false;
        private final boolean        force;
        private volatile AccountInfo ai         = null;

        private AccountCheckJob(Account account, boolean force) {
            this.account = account;
            this.force = force;
            synchronized (AccountCheckJob.this) {
                accountJobs.add(account);
            }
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
            isChecking = true;
            try {
                ai = AccountController.getInstance().updateAccountInfo(account, force);
            } finally {
                isChecking = false;
                synchronized (AccountCheckJob.this) {
                    isChecked = true;
                    accountJobs.remove(account);
                    AccountCheckJob.this.notify();
                }
                jobsDone.incrementAndGet();
            }
        }

        /** Finishes this job without a check, because it has been removed from the queue by {@link AccountChecker#abort(Account)}. */
        private void dropQueued() {
            synchronized (AccountCheckJob.this) {
                isChecked = true;
                accountJobs.remove(account);
                AccountCheckJob.this.notifyAll();
            }
            jobsDone.incrementAndGet();
        }

        public boolean isChecked() {
            return isChecked;
        }

        public boolean isChecking() {
            return isChecking;
        }

        public AccountInfo getAccountInfo() {
            return ai;
        }

        public AccountInfo waitChecked() {
            while (isChecked == false) {
                synchronized (AccountCheckJob.this) {
                    if (isChecked == true) {
                        break;
                    }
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

    private static AccountChecker                        INSTANCE      = new AccountChecker();

    private HashMap<String, Thread>                      checkThreads  = new HashMap<String, Thread>();
    private HashMap<String, LinkedList<AccountCheckJob>> jobs          = new HashMap<String, LinkedList<AccountCheckJob>>();
    private java.util.List<Account>                      accountJobs   = new ArrayList<Account>();
    private AtomicLong                                   jobsRequested = new AtomicLong(0);
    private AtomicLong                                   jobsDone      = new AtomicLong(0);

    private AccountCheckerEventSender                    eventSender   = new AccountCheckerEventSender();                    ;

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
            jobsRequested.incrementAndGet();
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
                                LinkedList<AccountCheckJob> joblist = jobs.get(hoster);
                                if (joblist != null && joblist.size() > 0) {
                                    job = joblist.removeFirst();
                                    /* Set inside the lock, so abort(Account) always finds the job either in the queue or in this thread. */
                                    this.job = job;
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
                                this.job = null;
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
                    final AccountCheckJob job = ((AccountCheckerThread) thread).getJob();
                    if (job != null && job.getAccount() == account) {
                        thread.interrupt();
                    }
                }
            }
        }
        for (final AccountCheckJob job : dropped) {
            job.dropQueued();
        }
    }

    public boolean contains(Account account) {
        synchronized (AccountChecker.this) {
            return this.accountJobs.contains(account);
        }
    }
}
