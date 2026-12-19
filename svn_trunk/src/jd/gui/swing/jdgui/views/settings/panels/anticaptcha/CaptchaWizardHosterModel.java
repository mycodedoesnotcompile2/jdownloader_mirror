package jd.gui.swing.jdgui.views.settings.panels.anticaptcha;

import java.util.Collections;
import java.util.Comparator;
import java.util.List;
import java.util.Set;

import javax.swing.Icon;

import org.appwork.swing.exttable.ExtColumn;
import org.appwork.swing.exttable.columns.ExtTextColumn;
import org.appwork.utils.CompareUtils;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.plugins.controller.host.LazyHostPlugin;

import jd.gui.swing.dialog.HosterChooserTableModel;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;

/**
 * Hoster table model of the {@link CaptchaWizardAddDomainDialog}: Instead of the features it shows the captcha types the plugin of the
 * hoster is expected to request (see {@link CaptchaWizardExpectedTypes}: session, plugin, history). One type is shown with icon and name, several types comma
 * separated (the tooltip lists them one per line). The user cannot choose here: all expected types are added to the wizard table and can
 * be deselected there. For a hoster without expected captcha types the user chooses the type in the wizard table.
 */
public class CaptchaWizardHosterModel extends HosterChooserTableModel {
    private static final long                serialVersionUID = 1L;
    private final CaptchaWizardExpectedTypes expectedTypes;

    public CaptchaWizardHosterModel(final List<LazyHostPlugin> plugins, final CaptchaWizardExpectedTypes expectedTypes) {
        super("CaptchaWizardHosterModel", plugins);
        this.expectedTypes = expectedTypes;
    }

    /**
     * Without a search text the hosters which expect at least one captcha type come first, then the rest. Both groups are sorted by name.
     * While searching the order of the search relevance is kept.
     */
    @Override
    public List<LazyHostPlugin> sort(final List<LazyHostPlugin> data, final ExtColumn<LazyHostPlugin> column) {
        final List<LazyHostPlugin> sorted = super.sort(data, column);
        if (!getFilterText().isEmpty()) {
            return sorted;
        }
        /* The sort is stable, so the names stay sorted inside each group. */
        Collections.sort(sorted, new Comparator<LazyHostPlugin>() {
            @Override
            public int compare(final LazyHostPlugin o1, final LazyHostPlugin o2) {
                return CompareUtils.compareBoolean(!expectedTypes.get(o2).isEmpty(), !expectedTypes.get(o1).isEmpty());
            }
        });
        return sorted;
    }

    @Override
    protected void addLastColumn() {
        addColumn(new ExtTextColumn<LazyHostPlugin>(_GUI.T.ExpectedCaptchaTypeColumn_title()) {
            private static final long serialVersionUID = 1L;

            @Override
            public boolean isSortable(final LazyHostPlugin obj) {
                return false;
            }

            @Override
            public boolean isHidable() {
                return false;
            }

            /* The icon is only shown for a single type, several types are listed by name. */
            @Override
            protected Icon getIcon(final LazyHostPlugin value) {
                final Set<CAPTCHA_TYPE> expected = expectedTypes.get(value);
                return expected.size() == 1 ? expected.iterator().next().getIcon() : null;
            }

            /*
             * All expected types, comma separated.
             * TODO: Revise this once the plugin refactoring is finished and all plugins return correct values from their
             * getExpectedCaptchaTypes methods. Then an empty set really means "no captcha" and "None or unknown" can become "None".
             */
            @Override
            public String getStringValue(final LazyHostPlugin value) {
                final Set<CAPTCHA_TYPE> expected = expectedTypes.get(value);
                if (expected.isEmpty()) {
                    return _GUI.T.CaptchaWizard_expectedTypes_noneOrUnknown();
                }
                final StringBuilder sb = new StringBuilder();
                for (final CAPTCHA_TYPE type : expected) {
                    if (sb.length() > 0) {
                        sb.append(", ");
                    }
                    sb.append(type.getDisplayName());
                }
                return sb.toString();
            }

            /* All expected types, one per line. */
            @Override
            protected String getTooltipText(final LazyHostPlugin value) {
                final Set<CAPTCHA_TYPE> expected = expectedTypes.get(value);
                if (expected.size() < 2) {
                    return null;
                }
                final StringBuilder sb = new StringBuilder("<html>");
                boolean first = true;
                for (final CAPTCHA_TYPE type : expected) {
                    if (!first) {
                        sb.append("<br>");
                    }
                    first = false;
                    sb.append(type.getDisplayName().replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;"));
                }
                sb.append("</html>");
                return sb.toString();
            }
        });
    }
}
