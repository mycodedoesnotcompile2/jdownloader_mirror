package org.jdownloader.gui.views.components.packagetable.columns;

import java.util.Collections;
import java.util.EnumSet;
import java.util.Set;

import org.jdownloader.captcha.v2.CaptchaAttemptStats;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.gui.views.downloads.columns.CaptchaTypeColumn;

import jd.controlling.linkcrawler.CrawledLink;
import jd.controlling.linkcrawler.CrawledPackage;
import jd.controlling.packagecontroller.AbstractNode;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;

/**
 * Shows the captcha types which can be expected for a link (a package shows the types of all its links), not the ones which were really
 * requested, see {@link CaptchaTypeColumn} for those. A link which already had captcha requests shows their types (the next captcha is
 * expected to be the same). Else the source are the plugins and their auto cache, see
 * {@link HasCaptchaColumn#getExpectedCaptchaTypes(DownloadLink)}. Can be used in the download list and in the linkgrabber.
 */
public class ExpectedCaptchaTypeColumn extends CaptchaTypeColumn {
    private static final long serialVersionUID = 1L;

    public ExpectedCaptchaTypeColumn() {
        super(_GUI.T.ExpectedCaptchaTypeColumn_title());
    }

    /**
     * If captchas were already requested for the link (RAM only), the next one is expected to be of the same type(s): these are shown.
     * Else the types of the plugin and its auto cache. The Set must not be modified.
     */
    private static Set<CAPTCHA_TYPE> getExpectedTypes(final DownloadLink link) {
        final Set<CAPTCHA_TYPE> requested = CaptchaAttemptStats.getCaptchaTypes(link);
        return requested.isEmpty() ? HasCaptchaColumn.getExpectedCaptchaTypes(link) : requested;
    }

    @Override
    protected Set<CAPTCHA_TYPE> collectTypes(final AbstractNode value) {
        if (value instanceof DownloadLink) {
            /* The Set is only read, no copy needed. */
            return getExpectedTypes((DownloadLink) value);
        } else if (value instanceof CrawledLink) {
            final DownloadLink link = ((CrawledLink) value).getDownloadLink();
            if (link != null) {
                return getExpectedTypes(link);
            }
            return Collections.emptySet();
        }
        final Set<CAPTCHA_TYPE> ret = EnumSet.noneOf(CAPTCHA_TYPE.class);
        if (value instanceof FilePackage) {
            final FilePackage fp = (FilePackage) value;
            final boolean readL = fp.getModifyLock().readLock();
            try {
                for (final DownloadLink link : fp.getChildren()) {
                    ret.addAll(getExpectedTypes(link));
                }
            } finally {
                fp.getModifyLock().readUnlock(readL);
            }
        } else if (value instanceof CrawledPackage) {
            final CrawledPackage cp = (CrawledPackage) value;
            final boolean readL = cp.getModifyLock().readLock();
            try {
                for (final CrawledLink crawledLink : cp.getChildren()) {
                    final DownloadLink link = crawledLink.getDownloadLink();
                    if (link != null) {
                        ret.addAll(getExpectedTypes(link));
                    }
                }
            } finally {
                cp.getModifyLock().readUnlock(readL);
            }
        }
        return ret;
    }
}
