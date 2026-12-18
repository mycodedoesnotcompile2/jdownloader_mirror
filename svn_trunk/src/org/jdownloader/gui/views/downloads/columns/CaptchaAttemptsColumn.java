package org.jdownloader.gui.views.downloads.columns;

import javax.swing.JPopupMenu;
import javax.swing.SwingConstants;

import jd.controlling.packagecontroller.AbstractNode;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;

import org.appwork.swing.exttable.ExtColumn;
import org.appwork.swing.exttable.ExtDefaultRowSorter;
import org.appwork.swing.exttable.columns.ExtTextColumn;
import org.jdownloader.captcha.v2.CaptchaAttemptStats;
import org.jdownloader.captcha.v2.CaptchaCounter;
import org.jdownloader.captcha.v2.CaptchaCounters;
import org.jdownloader.gui.translate._GUI;

/**
 * Shows how often a captcha was requested for a download link (sum of the links for a package). The values only live in the RAM, see
 * {@link CaptchaAttemptStats}. The tooltip shows how the requests ended.
 */
public class CaptchaAttemptsColumn extends ExtTextColumn<AbstractNode> {
    private static final long serialVersionUID = 1L;

    public CaptchaAttemptsColumn() {
        super(_GUI.T.CaptchaAttemptsColumn_title());
        rendererField.setHorizontalAlignment(SwingConstants.RIGHT);
        this.setRowSorter(new ExtDefaultRowSorter<AbstractNode>() {
            @Override
            public int compare(final AbstractNode o1, final AbstractNode o2) {
                final int i1 = getRequests(o1);
                final int i2 = getRequests(o2);
                if (i1 == i2) {
                    return 0;
                } else if (this.getSortOrderIdentifier() == ExtColumn.SORT_ASC) {
                    return i1 < i2 ? -1 : 1;
                } else {
                    return i1 > i2 ? -1 : 1;
                }
            }
        });
    }

    /**
     * Returns the stats of a link, the sum of all links for a package, or null if there is nothing to show.
     */
    private CaptchaAttemptStats getStats(final AbstractNode value) {
        if (value instanceof DownloadLink) {
            return CaptchaAttemptStats.get((DownloadLink) value);
        } else if (value instanceof FilePackage) {
            return CaptchaAttemptStats.sum((FilePackage) value);
        } else {
            return null;
        }
    }

    private int getRequests(final AbstractNode value) {
        final CaptchaAttemptStats stats = getStats(value);
        return stats != null ? stats.getCounters().get(CaptchaCounter.REQUESTED) : 0;
    }

    @Override
    public String getStringValue(final AbstractNode value) {
        /* Always shown, 0 if no captcha was requested so far. */
        return String.valueOf(getRequests(value));
    }

    @Override
    protected String getTooltipText(final AbstractNode value) {
        CaptchaAttemptStats stats = getStats(value);
        if (stats == null) {
            /* No captcha requested so far: all counters are 0. */
            stats = new CaptchaAttemptStats();
        }
        final CaptchaCounters counters = stats.getCounters();
        return CaptchaAttemptStats.createTooltip(_GUI.T.CaptchaAttemptsColumn_tooltip(counters.get(CaptchaCounter.REQUESTED), counters.get(CaptchaCounter.ANSWERED), counters.get(CaptchaCounter.SKIPPED), counters.get(CaptchaCounter.TIMEOUT), counters.get(CaptchaCounter.REFRESH), counters.get(CaptchaCounter.ABORTED)), stats);
    }

    @Override
    public boolean isEnabled(final AbstractNode obj) {
        return obj.isEnabled();
    }

    @Override
    public boolean isSortable(final AbstractNode obj) {
        return true;
    }

    @Override
    public boolean isDefaultVisible() {
        return false;
    }

    @Override
    protected boolean isDefaultResizable() {
        return false;
    }

    @Override
    public int getDefaultWidth() {
        return 60;
    }

    @Override
    public JPopupMenu createHeaderPopup() {
        return FileColumn.createColumnPopup(this, getMinWidth() == getMaxWidth() && getMaxWidth() > 0);
    }
}
