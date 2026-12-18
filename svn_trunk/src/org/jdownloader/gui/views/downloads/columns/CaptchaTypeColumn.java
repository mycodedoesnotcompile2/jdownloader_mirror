package org.jdownloader.gui.views.downloads.columns;

import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.EnumSet;
import java.util.List;
import java.util.Set;

import javax.swing.Icon;
import javax.swing.JComponent;
import javax.swing.JPopupMenu;

import org.appwork.swing.MigPanel;
import org.appwork.swing.exttable.ExtColumn;
import org.appwork.swing.exttable.ExtDefaultRowSorter;
import org.appwork.utils.swing.renderer.RenderLabel;
import org.appwork.utils.swing.renderer.RendererMigPanel;
import org.jdownloader.captcha.v2.CaptchaAttemptStats;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.images.NewTheme;

import jd.controlling.packagecontroller.AbstractNode;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;
import net.miginfocom.swing.MigLayout;

/**
 * Shows the captcha types which were requested for a download link (RAM only, see {@link CaptchaAttemptStats}). A link shows icon and name
 * of its type. A package shows icon and name if all its links used the same type, else only the icons (like the hoster column). "~" if no
 * captcha was requested. The tooltip lists all types, one per line. The types are always ordered alphabetically by their display name.
 */
public class CaptchaTypeColumn extends ExtColumn<AbstractNode> {
    private static final long                serialVersionUID = 1L;
    /** Text shown if no captcha was requested. */
    private static final String              NONE             = "~";
    private static final int                 MAX_ICONS        = 10;
    private static final int                 ICON_WIDTH       = 19;
    private static final Comparator<CAPTCHA_TYPE> BY_NAME     = new Comparator<CAPTCHA_TYPE>() {
                                                                  @Override
                                                                  public int compare(final CAPTCHA_TYPE o1, final CAPTCHA_TYPE o2) {
                                                                      return o1.getDisplayName().compareToIgnoreCase(o2.getDisplayName());
                                                                  }
                                                              };
    private final MigPanel                   panel;
    private final RenderLabel[]              labels;
    private final Icon                       moreIcon;

    public CaptchaTypeColumn() {
        this(_GUI.T.CaptchaTypeColumn_title());
    }

    protected CaptchaTypeColumn(final String title) {
        super(title, null);
        panel = new RendererMigPanel("ins 0 0 0 0", "[]", "[grow,fill]");
        labels = new RenderLabel[MAX_ICONS + 1];
        final StringBuilder sb = new StringBuilder();
        for (int i = 0; i <= MAX_ICONS; i++) {
            labels[i] = new RenderLabel();
            labels[i].setOpaque(false);
            labels[i].setBackground(null);
            sb.append("[]");
            panel.add(labels[i]);
        }
        moreIcon = NewTheme.I().getIcon(IconKey.ICON_MORE, -1);
        panel.setLayout(new MigLayout("ins 0 0 0 0", sb.toString(), "[fill,grow]"));
        this.setRowSorter(new ExtDefaultRowSorter<AbstractNode>() {
            @Override
            public int compare(final AbstractNode o1, final AbstractNode o2) {
                final String s1 = getSortValue(o1);
                final String s2 = getSortValue(o2);
                /* Nodes without a captcha type always come last. */
                if (s1.length() == 0 || s2.length() == 0) {
                    if (s1.length() == s2.length()) {
                        return 0;
                    }
                    final int noneLast = s1.length() == 0 ? 1 : -1;
                    return this.getSortOrderIdentifier() == ExtColumn.SORT_ASC ? noneLast : -noneLast;
                }
                final int ret = s1.compareToIgnoreCase(s2);
                return this.getSortOrderIdentifier() == ExtColumn.SORT_ASC ? ret : -ret;
            }
        });
        resetRenderer();
    }

    /** The captcha types of the node ordered by name: the types of the link, of all links of the package, empty for anything else. */
    private List<CAPTCHA_TYPE> getTypes(final AbstractNode value) {
        final Set<CAPTCHA_TYPE> types = collectTypes(value);
        final List<CAPTCHA_TYPE> ret = new ArrayList<CAPTCHA_TYPE>(types);
        Collections.sort(ret, BY_NAME);
        return ret;
    }

    /** The captcha types of the node, empty if there are none. Subclasses can show other types, e.g. the expected ones. */
    protected Set<CAPTCHA_TYPE> collectTypes(final AbstractNode value) {
        if (value instanceof DownloadLink) {
            return CaptchaAttemptStats.getCaptchaTypes((DownloadLink) value);
        } else if (value instanceof FilePackage) {
            return CaptchaAttemptStats.getCaptchaTypes((FilePackage) value);
        } else {
            return EnumSet.noneOf(CAPTCHA_TYPE.class);
        }
    }

    /** Name of the first type, empty if there is none. */
    private String getSortValue(final AbstractNode value) {
        final List<CAPTCHA_TYPE> types = getTypes(value);
        return types.isEmpty() ? "" : types.get(0).getDisplayName();
    }

    @Override
    public void configureRendererComponent(final AbstractNode value, final boolean isSelected, final boolean hasFocus, final int row, final int column) {
        final List<CAPTCHA_TYPE> types = getTypes(value);
        if (types.isEmpty()) {
            labels[0].setVisible(true);
            labels[0].setIcon(null);
            labels[0].setText(NONE);
        } else if (types.size() == 1) {
            /* One type for the link or for all links of the package: icon and name. */
            labels[0].setVisible(true);
            labels[0].setIcon(types.get(0).getIcon());
            labels[0].setText(types.get(0).getDisplayName());
        } else {
            /* Several types: only the icons, a "more" icon if they do not fit. */
            final int count = (getTableColumn().getWidth() - 6) / ICON_WIDTH;
            int i = 0;
            iconLoop: for (final CAPTCHA_TYPE type : types) {
                if (i == MAX_ICONS || i == count) {
                    labels[i].setIcon(moreIcon);
                    labels[i].setVisible(true);
                    break iconLoop;
                }
                labels[i].setVisible(true);
                labels[i].setIcon(type.getIcon());
                i++;
            }
        }
    }

    /** All captcha types, one per line. */
    @Override
    protected String getTooltipText(final AbstractNode value) {
        final List<CAPTCHA_TYPE> types = getTypes(value);
        if (types.isEmpty()) {
            return null;
        }
        final StringBuilder sb = new StringBuilder("<html>");
        for (int i = 0; i < types.size(); i++) {
            if (i > 0) {
                sb.append("<br>");
            }
            sb.append(types.get(i).getDisplayName().replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;"));
        }
        sb.append("</html>");
        return sb.toString();
    }

    @Override
    public JPopupMenu createHeaderPopup() {
        return FileColumn.createColumnPopup(this, getMinWidth() == getMaxWidth() && getMaxWidth() > 0);
    }

    @Override
    public Object getCellEditorValue() {
        return null;
    }

    @Override
    public boolean isEditable(final AbstractNode obj) {
        return false;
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
    public void setValue(final Object value, final AbstractNode object) {
    }

    @Override
    public int getDefaultWidth() {
        return 130;
    }

    @Override
    public JComponent getEditorComponent(final AbstractNode value, final boolean isSelected, final int row, final int column) {
        return null;
    }

    @Override
    public JComponent getRendererComponent(final AbstractNode value, final boolean isSelected, final boolean hasFocus, final int row, final int column) {
        return panel;
    }

    @Override
    public void resetEditor() {
    }

    @Override
    public void resetRenderer() {
        for (int i = 0; i <= MAX_ICONS; i++) {
            labels[i].setVisible(false);
            labels[i].setIcon(null);
            labels[i].setText(null);
        }
        this.panel.setOpaque(false);
        this.panel.setBackground(null);
    }

    @Override
    public void configureEditorComponent(final AbstractNode value, final boolean isSelected, final int row, final int column) {
    }
}
