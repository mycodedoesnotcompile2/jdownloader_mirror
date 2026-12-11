package jd.controlling.accountchecker;

import jd.controlling.accountchecker.AccountChecker.AccountCheckJob;
import jd.http.BrowserSettingsThread;
import jd.plugins.Account;
import jd.plugins.PluginForHost;

public class AccountCheckerThread extends BrowserSettingsThread {
    protected volatile AccountCheckJob job;
    protected volatile PluginForHost   plugin;

    public AccountCheckJob getJob() {
        return job;
    }

    public PluginForHost getPlugin() {
        return plugin;
    }

    public void setPlugin(PluginForHost plugin) {
        this.plugin = plugin;
    }

    protected synchronized void setJob(AccountCheckJob job) {
        this.job = job;
    }

    public synchronized void interruptJob(Account account) {
        synchronized (this) {
            final AccountCheckJob job = getJob();
            if (job == null || job.getAccount() != account) {
                return;
            }
            if (job.abort()) {
                this.interrupt();
            }
        }
    }

    public AccountCheckerThread() {
        super();
    }

    public static boolean isForced() {
        final Thread thread = Thread.currentThread();
        if (!(thread instanceof AccountCheckerThread)) {
            return false;
        }
        final AccountCheckJob job = ((AccountCheckerThread) thread).getJob();
        return job != null && job.isForce();
    }
}
