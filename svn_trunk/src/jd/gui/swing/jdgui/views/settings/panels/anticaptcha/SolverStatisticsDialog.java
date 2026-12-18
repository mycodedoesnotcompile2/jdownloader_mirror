package jd.gui.swing.jdgui.views.settings.panels.anticaptcha;

import java.awt.Dimension;
import java.awt.Insets;

import javax.swing.BorderFactory;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JPanel;
import javax.swing.JScrollPane;
import javax.swing.JTextArea;
import javax.swing.ListSelectionModel;

import jd.gui.swing.jdgui.BasicJDTable;
import jd.gui.swing.jdgui.views.settings.panels.anticaptcha.SolverStatisticsTableModel.StatRow;
import net.miginfocom.swing.MigLayout;

import org.appwork.uio.UIOManager;
import org.appwork.utils.swing.SwingUtils;
import org.appwork.utils.swing.dialog.AbstractDialog;
import org.appwork.utils.swing.dialog.Dialog;
import org.appwork.utils.swing.dialog.dimensor.RememberLastDialogDimension;
import org.appwork.utils.swing.dialog.locator.RememberAbsoluteDialogLocator;
import org.jdownloader.captcha.v2.SolverService;
import org.jdownloader.gui.translate._GUI;

/**
 * Shows the statistics of one solver in this session (see {@link SolverStatisticsTableModel}): the total and one row per captcha type. The
 * values are read when the dialog opens.
 */
public class SolverStatisticsDialog extends AbstractDialog<Object> {
    /* Number of table rows visible without scrolling. */
    private static final int                MAX_VISIBLE_ROWS = 12;
    private final SolverStatisticsTableModel model;
    private final BasicJDTable<StatRow>     table;

    public SolverStatisticsDialog(final SolverService service) {
        super(Dialog.STYLE_HIDE_ICON | UIOManager.BUTTONS_HIDE_CANCEL, _GUI.T.SolverStatisticsDialog_title(service.getName()), null, _GUI.T.lit_close(), null);
        setLocator(new RememberAbsoluteDialogLocator(getClass().getSimpleName()));
        setDimensor(new RememberLastDialogDimension(getClass().getSimpleName()));
        model = new SolverStatisticsTableModel(service.getID());
        table = new BasicJDTable<StatRow>(model);
        table.setSearchEnabled(true);
        table.setSelectionMode(ListSelectionModel.MULTIPLE_INTERVAL_SELECTION);
        /* Focusable (click on a row): Without focus the table never receives keyboard shortcuts like Ctrl+A (select all). */
        table.setFocusable(true);
    }

    @Override
    public JComponent layoutDialogContent() {
        final JPanel panel = new JPanel(new MigLayout("ins 0,wrap 1", "[grow,fill]", "[][grow,fill]"));
        /* Wrapping text: It follows the width of the dialog when it is resized. */
        final JTextArea intro = new JTextArea(_GUI.T.SolverStatisticsDialog_intro());
        intro.setEditable(false);
        intro.setFocusable(false);
        intro.setLineWrap(true);
        intro.setWrapStyleWord(true);
        SwingUtils.setOpaque(intro, false);
        intro.setBorder(BorderFactory.createEmptyBorder());
        intro.setMargin(new Insets(0, 0, 0, 0));
        final JLabel template = new JLabel();
        intro.setFont(template.getFont());
        intro.setForeground(template.getForeground());
        panel.add(intro, "wmin 0");
        final JScrollPane scrollPane = table.createScrollPane();
        scrollPane.setPreferredSize(new Dimension(760, table.getTableHeader().getPreferredSize().height + MAX_VISIBLE_ROWS * table.getRowHeight() + 2));
        panel.add(scrollPane, "hmin 100");
        return panel;
    }

    @Override
    protected Object createReturnValue() {
        return null;
    }
}
