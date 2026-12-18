package org.jdownloader.gui.views.components.packagetable.columns;

import java.util.EnumSet;
import java.util.Set;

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
 * requested, see {@link CaptchaTypeColumn} for those. Source are the plugins and their auto cache, see
 * {@link HasCaptchaColumn#getExpectedCaptchaTypes(DownloadLink)}. Can be used in the download list and in the linkgrabber.
 */
public class ExpectedCaptchaTypeColumn extends CaptchaTypeColumn {
    private static final long serialVersionUID = 1L;

    public ExpectedCaptchaTypeColumn() {
        super(_GUI.T.ExpectedCaptchaTypeColumn_title());
    }

    @Override
    protected Set<CAPTCHA_TYPE> collectTypes(final AbstractNode value) {
        final Set<CAPTCHA_TYPE> ret = EnumSet.noneOf(CAPTCHA_TYPE.class);
        if (value instanceof DownloadLink) {
            ret.addAll(HasCaptchaColumn.getExpectedCaptchaTypes((DownloadLink) value));
        } else if (value instanceof CrawledLink) {
            final DownloadLink link = ((CrawledLink) value).getDownloadLink();
            if (link != null) {
                ret.addAll(HasCaptchaColumn.getExpectedCaptchaTypes(link));
            }
        } else if (value instanceof FilePackage) {
            final FilePackage fp = (FilePackage) value;
            final boolean readL = fp.getModifyLock().readLock();
            try {
                for (final DownloadLink link : fp.getChildren()) {
                    ret.addAll(HasCaptchaColumn.getExpectedCaptchaTypes(link));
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
                        ret.addAll(HasCaptchaColumn.getExpectedCaptchaTypes(link));
                    }
                }
            } finally {
                cp.getModifyLock().readUnlock(readL);
            }
        }
        return ret;
    }
}
