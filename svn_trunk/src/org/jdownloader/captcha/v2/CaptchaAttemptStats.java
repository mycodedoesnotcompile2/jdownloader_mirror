package org.jdownloader.captcha.v2;

import java.util.Collections;
import java.util.EnumSet;
import java.util.Set;

import jd.config.Property;
import jd.controlling.captcha.SkipRequest;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;

import org.jdownloader.gui.translate._GUI;

/**
 * Counts the captcha attempts of one {@link DownloadLink} (only in the RAM, nothing is stored): How often a captcha was requested for the
 * link and how these requests ended, plus the captcha type and the solver of the last request. Shown in the download list column
 * "Captcha Attempts". The counting itself is done by {@link CaptchaCounters}, which is shared with {@link CaptchaSolverStatistics}.
 */
public class CaptchaAttemptStats {
    private static final String   TEMP_PROPERTY_KEY = "CaptchaAttemptStats";
    private final CaptchaCounters counters          = new CaptchaCounters();
    /** The captcha type of the last request, null if there was none. */
    private volatile CAPTCHA_TYPE lastCaptchaType;
    /** All captcha types that were requested for the link. Never modified, a new type replaces the Set (copy on write). */
    private volatile Set<CAPTCHA_TYPE> captchaTypes = Collections.emptySet();
    /** The name of the solver which was started last for this link, null if there was none. */
    private volatile String       lastSolverName;

    /**
     * Returns the stats of the link, or null if no captcha was requested for it yet (read only, does not create anything).
     */
    public static CaptchaAttemptStats get(final DownloadLink link) {
        if (link == null || !link.hasTempProperties()) {
            return null;
        }
        final Object ret = link.getTempProperties().getProperty(TEMP_PROPERTY_KEY);
        if (ret instanceof CaptchaAttemptStats) {
            return (CaptchaAttemptStats) ret;
        } else {
            return null;
        }
    }

    /**
     * Returns the stats of the link and creates them if they do not exist yet.
     */
    public static CaptchaAttemptStats getOrCreate(final DownloadLink link) {
        final Property properties = link.getTempProperties();
        synchronized (properties) {
            final Object existing = properties.getProperty(TEMP_PROPERTY_KEY);
            if (existing instanceof CaptchaAttemptStats) {
                return (CaptchaAttemptStats) existing;
            }
            final CaptchaAttemptStats ret = new CaptchaAttemptStats();
            properties.setProperty(TEMP_PROPERTY_KEY, ret);
            return ret;
        }
    }

    /**
     * Returns all captcha types that were requested for the link so far (unmodifiable, empty if there were none).
     */
    public static Set<CAPTCHA_TYPE> getCaptchaTypes(final DownloadLink link) {
        final CaptchaAttemptStats stats = get(link);
        if (stats != null) {
            return stats.captchaTypes;
        }
        return Collections.emptySet();
    }

    /**
     * Returns all captcha types that were requested for any link of the package so far (empty if there were none).
     */
    public static Set<CAPTCHA_TYPE> getCaptchaTypes(final FilePackage fp) {
        final Set<CAPTCHA_TYPE> ret = EnumSet.noneOf(CAPTCHA_TYPE.class);
        final boolean readL = fp.getModifyLock().readLock();
        try {
            for (final DownloadLink link : fp.getChildren()) {
                ret.addAll(getCaptchaTypes(link));
            }
        } finally {
            fp.getModifyLock().readUnlock(readL);
        }
        return ret;
    }

    /**
     * Sums up the counters of all links of the package. The last captcha type and solver are not summed up (they stay empty).
     */
    public static CaptchaAttemptStats sum(final FilePackage fp) {
        final CaptchaAttemptStats ret = new CaptchaAttemptStats();
        final boolean readL = fp.getModifyLock().readLock();
        try {
            for (final DownloadLink link : fp.getChildren()) {
                final CaptchaAttemptStats stats = get(link);
                if (stats != null) {
                    ret.counters.add(stats.counters);
                }
            }
        } finally {
            fp.getModifyLock().readUnlock(readL);
        }
        return ret;
    }

    /**
     * Builds a tooltip: the given first line, followed by the last captcha type and the last solver of the stats, each in a line of its own.
     * Lines without a value are left out. Without stats (or without any of these values) the first line is returned as it is.
     */
    public static String createTooltip(final String firstLine, final CaptchaAttemptStats stats) {
        if (stats == null || (stats.lastCaptchaType == null && stats.lastSolverName == null)) {
            return firstLine;
        }
        final StringBuilder sb = new StringBuilder("<html>");
        sb.append(escapeHtml(firstLine));
        if (stats.lastCaptchaType != null) {
            sb.append("<br>").append(escapeHtml(_GUI.T.CaptchaAttemptsColumn_tooltip_lastCaptchaType(stats.lastCaptchaType.getDisplayName())));
        }
        if (stats.lastSolverName != null) {
            sb.append("<br>").append(escapeHtml(_GUI.T.CaptchaAttemptsColumn_tooltip_lastSolver(stats.lastSolverName)));
        }
        sb.append("</html>");
        return sb.toString();
    }

    private static String escapeHtml(final String text) {
        return text.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
    }

    public CaptchaCounters getCounters() {
        return counters;
    }

    public void onRequest(final CAPTCHA_TYPE captchaType) {
        counters.increment(CaptchaCounter.REQUESTED);
        lastCaptchaType = captchaType;
        if (captchaType != null) {
            synchronized (this) {
                if (!captchaTypes.contains(captchaType)) {
                    final Set<CAPTCHA_TYPE> copy = EnumSet.noneOf(CAPTCHA_TYPE.class);
                    copy.addAll(captchaTypes);
                    copy.add(captchaType);
                    captchaTypes = Collections.unmodifiableSet(copy);
                }
            }
        }
    }

    public void onAnswered() {
        counters.increment(CaptchaCounter.ANSWERED);
    }

    public void onAborted() {
        counters.increment(CaptchaCounter.ABORTED);
    }

    /**
     * Counts how a request that did not get an answer ended.
     */
    public void onSkip(final SkipRequest skipRequest) {
        switch (skipRequest) {
        case TIMEOUT:
            counters.increment(CaptchaCounter.TIMEOUT);
            break;
        case REFRESH:
            counters.increment(CaptchaCounter.REFRESH);
            break;
        default:
            counters.increment(CaptchaCounter.SKIPPED);
            break;
        }
    }

    public void setLastSolverName(final String lastSolverName) {
        this.lastSolverName = lastSolverName;
    }

    public CAPTCHA_TYPE getLastCaptchaType() {
        return lastCaptchaType;
    }

    public String getLastSolverName() {
        return lastSolverName;
    }
}
