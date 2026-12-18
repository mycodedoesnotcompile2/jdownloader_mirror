package jd.gui.swing.jdgui.views.settings.panels.anticaptcha;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import javax.swing.Icon;
import javax.swing.SwingConstants;

import jd.gui.swing.jdgui.views.settings.panels.anticaptcha.SolverStatisticsTableModel.StatRow;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;

import org.appwork.swing.exttable.ExtColumn;
import org.appwork.swing.exttable.ExtDefaultRowSorter;
import org.appwork.swing.exttable.ExtTableModel;
import org.appwork.swing.exttable.columns.ExtTextColumn;
import org.jdownloader.captcha.v2.CaptchaCounter;
import org.jdownloader.captcha.v2.CaptchaCounters;
import org.jdownloader.captcha.v2.CaptchaSolveTimes;
import org.jdownloader.captcha.v2.CaptchaSolverStatistics;
import org.jdownloader.captcha.v2.CaptchaSolverStatistics.Bucket;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.images.AbstractIcon;

/**
 * The statistics of one solver in this session (see {@link CaptchaSolverStatistics}): The first row is the total, followed by one row per
 * captcha type the solver was used for. The total row always stays on top, no matter how the table is sorted.
 */
public class SolverStatisticsTableModel extends ExtTableModel<StatRow> {
    private static final long serialVersionUID = 1L;

    /** A row of the table: The counters of one captcha type, or the total over all captcha types if the type is null. */
    public static final class StatRow {
        private final CAPTCHA_TYPE type;
        private final Bucket       bucket;

        private StatRow(final CAPTCHA_TYPE type, final Bucket bucket) {
            this.type = type;
            this.bucket = bucket;
        }

        public boolean isTotal() {
            return type == null;
        }

        public CAPTCHA_TYPE getType() {
            return type;
        }

        public CaptchaCounters getCounters() {
            return bucket.getCounters();
        }

        public CaptchaSolveTimes getSolveTimes() {
            return bucket.getSolveTimes();
        }
    }

    public SolverStatisticsTableModel(final String solverId) {
        super("SolverStatisticsTableModel");
        update(solverId);
    }

    /** Reads the current statistics of the solver. */
    public void update(final String solverId) {
        final List<StatRow> rows = new ArrayList<StatRow>();
        final Map<CAPTCHA_TYPE, Bucket> byType = CaptchaSolverStatistics.getInstance().getBucketsByType(solverId);
        rows.add(new StatRow(null, CaptchaSolverStatistics.getInstance().getTotal(solverId)));
        for (final Map.Entry<CAPTCHA_TYPE, Bucket> entry : byType.entrySet()) {
            rows.add(new StatRow(entry.getKey(), entry.getValue()));
        }
        _fireTableStructureChanged(rows, true);
    }

    /** A column with one counter, sorted by the number. */
    private static class CounterColumn extends ExtTextColumn<StatRow> {
        private static final long   serialVersionUID = 1L;
        private final CaptchaCounter counter;

        private CounterColumn(final String title, final CaptchaCounter counter) {
            super(title);
            this.counter = counter;
            rendererField.setHorizontalAlignment(SwingConstants.RIGHT);
            this.setRowSorter(new ExtDefaultRowSorter<StatRow>() {
                @Override
                public int compare(final StatRow o1, final StatRow o2) {
                    if (o1.isTotal() != o2.isTotal()) {
                        /* The total row stays on top. */
                        return o1.isTotal() ? -1 : 1;
                    }
                    final int i1 = o1.getCounters().get(CounterColumn.this.counter);
                    final int i2 = o2.getCounters().get(CounterColumn.this.counter);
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

        /*
         * The default id of a column is built from its class: All counter columns share this class, so they would share one id, too, and the
         * table would only keep one of them (visibility, order and width are stored under this id). Every counter gets an id of its own.
         */
        @Override
        public String getID() {
            return counter != null ? "CounterColumn." + counter.name() : super.getID();
        }

        @Override
        public String getStringValue(final StatRow value) {
            return String.valueOf(value.getCounters().get(counter));
        }

        @Override
        public boolean isEnabled(final StatRow obj) {
            return true;
        }

        @Override
        public boolean isSortable(final StatRow obj) {
            return true;
        }

        @Override
        public int getDefaultWidth() {
            return 80;
        }
    }

    /** Which value of {@link CaptchaSolveTimes} a solve time column shows. */
    private enum SolveTimeKind {
        AVERAGE,
        MIN,
        MAX;
        /** The time in ms, -1 if there is no data. */
        long getMillis(final CaptchaSolveTimes times) {
            switch (this) {
            case MIN:
                return times.getMinMillis();
            case MAX:
                return times.getMaxMillis();
            case AVERAGE:
            default:
                return times.getAverageMillis();
            }
        }
    }

    /** A column with the average, shortest or longest time a solver needed for its answers, in seconds. */
    private static class TimeColumn extends ExtTextColumn<StatRow> {
        private static final long serialVersionUID = 1L;
        private final SolveTimeKind kind;

        private TimeColumn(final String title, final SolveTimeKind kind) {
            super(title);
            this.kind = kind;
            rendererField.setHorizontalAlignment(SwingConstants.RIGHT);
            this.setRowSorter(new ExtDefaultRowSorter<StatRow>() {
                @Override
                public int compare(final StatRow o1, final StatRow o2) {
                    if (o1.isTotal() != o2.isTotal()) {
                        /* The total row stays on top. */
                        return o1.isTotal() ? -1 : 1;
                    }
                    final long l1 = getMillis(o1);
                    final long l2 = getMillis(o2);
                    if (l1 == l2) {
                        return 0;
                    } else if (this.getSortOrderIdentifier() == ExtColumn.SORT_ASC) {
                        return l1 < l2 ? -1 : 1;
                    } else {
                        return l1 > l2 ? -1 : 1;
                    }
                }
            });
        }

        /* Every kind needs an id of its own, see CounterColumn#getID. */
        @Override
        public String getID() {
            return kind != null ? "TimeColumn." + kind.name() : super.getID();
        }

        /** The time in ms, -1 if the solver delivered no answer yet. */
        private long getMillis(final StatRow row) {
            return kind.getMillis(row.getSolveTimes());
        }

        @Override
        public String getStringValue(final StatRow value) {
            final long millis = getMillis(value);
            return millis < 0 ? _GUI.T.SolverStatisticsDialog_noTime() : CaptchaSolveTimes.formatSeconds(millis);
        }

        @Override
        protected String getTooltipText(final StatRow value) {
            if (value.getSolveTimes().hasData()) {
                return _GUI.T.SolverStatisticsDialog_time_tooltip(String.valueOf(value.getSolveTimes().getCount()));
            }
            return value.isTotal() ? _GUI.T.SolverStatisticsDialog_noTime_tooltip_total() : _GUI.T.SolverStatisticsDialog_noTime_tooltip_type();
        }

        @Override
        public boolean isEnabled(final StatRow obj) {
            return true;
        }

        @Override
        public boolean isSortable(final StatRow obj) {
            return true;
        }

        @Override
        public int getDefaultWidth() {
            return 90;
        }
    }

    @Override
    protected void initColumns() {
        addColumn(new ExtTextColumn<StatRow>(_GUI.T.SolverStatisticsDialog_column_captchaType()) {
            private static final long serialVersionUID = 1L;
            {
                this.setRowSorter(new ExtDefaultRowSorter<StatRow>() {
                    @Override
                    public int compare(final StatRow o1, final StatRow o2) {
                        if (o1.isTotal() != o2.isTotal()) {
                            /* The total row stays on top. */
                            return o1.isTotal() ? -1 : 1;
                        }
                        final String s1 = getStringValue(o1);
                        final String s2 = getStringValue(o2);
                        return this.getSortOrderIdentifier() == ExtColumn.SORT_ASC ? s1.compareToIgnoreCase(s2) : s2.compareToIgnoreCase(s1);
                    }
                });
            }

            @Override
            public boolean isHidable() {
                return false;
            }

            @Override
            public boolean isSortable(final StatRow obj) {
                return true;
            }

            @Override
            public boolean isEnabled(final StatRow obj) {
                return true;
            }

            @Override
            protected Icon getIcon(final StatRow value) {
                return value.isTotal() ? new AbstractIcon(IconKey.ICON_OCR, 16) : value.getType().getIcon();
            }

            @Override
            public int getDefaultWidth() {
                return 240;
            }

            @Override
            public String getStringValue(final StatRow value) {
                return value.isTotal() ? _GUI.T.SolverStatisticsDialog_total() : value.getType().getDisplayName();
            }
        });
        addColumn(new CounterColumn(_GUI.T.SolverStatisticsDialog_column_sent(), CaptchaCounter.REQUESTED));
        addColumn(new CounterColumn(_GUI.T.SolverStatisticsDialog_column_answered(), CaptchaCounter.ANSWERED));
        addColumn(new CounterColumn(_GUI.T.SolverStatisticsDialog_column_correct(), CaptchaCounter.CORRECT));
        addColumn(new CounterColumn(_GUI.T.SolverStatisticsDialog_column_incorrect(), CaptchaCounter.INCORRECT));
        addColumn(new CounterColumn(_GUI.T.SolverStatisticsDialog_column_timeout(), CaptchaCounter.TIMEOUT));
        addColumn(new CounterColumn(_GUI.T.SolverStatisticsDialog_column_aborted(), CaptchaCounter.ABORTED));
        addColumn(new CounterColumn(_GUI.T.SolverStatisticsDialog_column_failed(), CaptchaCounter.FAILED));
        addColumn(new TimeColumn(_GUI.T.SolverStatisticsDialog_column_avgTime(), SolveTimeKind.AVERAGE));
        addColumn(new TimeColumn(_GUI.T.SolverStatisticsDialog_column_minTime(), SolveTimeKind.MIN));
        addColumn(new TimeColumn(_GUI.T.SolverStatisticsDialog_column_maxTime(), SolveTimeKind.MAX));
    }
}
