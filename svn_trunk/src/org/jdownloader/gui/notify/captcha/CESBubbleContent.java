package org.jdownloader.gui.notify.captcha;

import java.awt.Component;
import java.awt.event.ActionEvent;
import java.awt.event.ActionListener;
import java.awt.event.MouseEvent;
import java.awt.event.MouseListener;
import java.io.IOException;
import java.util.ArrayList;
import java.util.List;

import javax.swing.DefaultComboBoxModel;
import javax.swing.DefaultListCellRenderer;
import javax.swing.ImageIcon;
import javax.swing.JCheckBox;
import javax.swing.JComboBox;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JSeparator;

import jd.gui.swing.jdgui.components.IconedProcessIndicator;
import net.miginfocom.swing.MigLayout;

import org.appwork.swing.MigPanel;
import org.appwork.swing.components.ExtButton;
import org.appwork.utils.Time;
import org.appwork.utils.formatter.TimeFormatter;
import org.appwork.utils.images.IconIO;
import org.appwork.utils.swing.SwingUtils;
import org.jdownloader.DomainInfo;
import org.jdownloader.actions.AppAction;
import org.jdownloader.captcha.v2.Challenge;
import org.jdownloader.captcha.v2.ChallengeSolver;
import org.jdownloader.captcha.v2.SolverService;
import org.jdownloader.captcha.v2.SolverStatus;
import org.jdownloader.captcha.v2.challenge.stringcaptcha.ImageCaptchaChallenge;
import org.jdownloader.captcha.v2.solver.CESSolverJob;
import org.jdownloader.captcha.v2.solverjob.SolverJob;
import org.jdownloader.gui.notify.AbstractBubbleContentPanel;
import org.jdownloader.gui.notify.BubbleNotify;
import org.jdownloader.gui.notify.Element;
import org.jdownloader.gui.notify.gui.CFG_BUBBLE;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.images.AbstractIcon;
import org.jdownloader.images.NewTheme;
import org.jdownloader.settings.staticreferences.CFG_CAPTCHA;
import org.jdownloader.updatev2.gui.LAFOptions;

import jd.controlling.captcha.SkipRequest;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.Plugin;

public class CESBubbleContent extends AbstractBubbleContentPanel {
    private JLabel                   status;
    /* When the shown solver started to work on the captcha. */
    private long                     startTime;
    private JLabel                   duration;
    private final SolverJob<?>       job;
    /* The external solver which works on the captcha, null while the bubble offers to send it. */
    private CESSolverJob<?>          solverJob;
    private boolean                  stopped;
    private JLabel                   solverQuestionLbl;
    private JComboBox                solverBox;
    private JCheckBox                closeDialogsBox;
    /* The solvers which can be chosen in the dropdown and the "Auto" entry, which means: the one which would be used first anyway. */
    private List<ChallengeSolver<?>> offered      = new ArrayList<ChallengeSolver<?>>();
    private final Object             auto         = new Object();
    private String                   layoutState  = "";
    private JLabel                   statusLbl;
    private JLabel                   timeoutLbl;
    private JLabel                   durationLbl;
    private ExtButton                button;
    private ExtButton                sendNowButton;
    private CESBubble                bubble;
    private SolverStatus             latestStatus;
    protected IconedProcessIndicator progressCircle = null;

    public CESBubbleContent(final SolverJob<?> job, final ChallengeSolver<?> first) {
        super(first.getService().getIcon(20));
        this.job = job;
        // super("ins 0,wrap 2", "[][grow,fill]", "[grow,fill]");
        setLayout(new MigLayout("ins 3 3 0 3,wrap 2", "[fill][grow,fill]", "[]"));
        // , _GUI.T.balloon_reconnect_start_msg(), new AbstractIcon(IconKey.ICON_RECONNECT, 32)
        solverBox = new JComboBox();
        solverBox.setRenderer(new DefaultListCellRenderer() {
            private static final long serialVersionUID = 1L;

            @Override
            public Component getListCellRendererComponent(final JList list, final Object value, final int index, final boolean isSelected, final boolean cellHasFocus) {
                if (value instanceof ChallengeSolver) {
                    final SolverService service = ((ChallengeSolver<?>) value).getService();
                    final JLabel ret = (JLabel) super.getListCellRendererComponent(list, service.getName(), index, isSelected, cellHasFocus);
                    ret.setIcon(service.getIcon(18));
                    return ret;
                }
                final JLabel ret = (JLabel) super.getListCellRendererComponent(list, _GUI.T.AbstractCaptchaDialog_autoSolver(), index, isSelected, cellHasFocus);
                ret.setIcon(NewTheme.I().getIcon(IconKey.ICON_OCR, 18));
                return ret;
            }
        });
        /* Which captcha this is about. */
        final Challenge<?> challenge = job.getChallenge();
        final Plugin plugin = challenge.getPlugin();
        if (plugin != null) {
            final DomainInfo domainInfo = challenge.getDomainInfo();
            final JLabel hosterLbl = new JLabel(domainInfo.getTld());
            hosterLbl.setIcon(domainInfo.getFavIcon());
            SwingUtils.toBold(hosterLbl);
            add(hosterLbl, "spanx");
            if (plugin.isAccountLoginCaptchaChallenge(challenge)) {
                add(new JLabel(_GUI.T.CESBubbleContent_loginCaptcha()), "spanx");
            }
        }
        final CAPTCHA_TYPE captchaType = CAPTCHA_TYPE.getCaptchaTypeForChallenge(challenge);
        if (captchaType != null) {
            /* Two labels in one row so the icon is between the prefix and the name of the type. */
            add(new JLabel(_GUI.T.CESBubbleContent_captchaType()), "spanx,split 2");
            final JLabel captchaTypeLbl = new JLabel(captchaType.getDisplayName());
            captchaTypeLbl.setIcon(captchaType.getIcon());
            add(captchaTypeLbl);
        }
        add(solverQuestionLbl = new JLabel(_GUI.T.AbstractCaptchaDialog_useExternalSolverQuestion()), "hidemode 3,spanx");
        add(solverBox, "hidemode 3,spanx,pushx,growx");
        closeDialogsBox = new JCheckBox(_GUI.T.CESBubbleContent_closeManualCaptchaDialogs(), CFG_CAPTCHA.CFG.isCloseManualCaptchaDialogsOnExternalSolverUse());
        SwingUtils.setOpaque(closeDialogsBox, false);
        closeDialogsBox.addActionListener(new ActionListener() {
            @Override
            public void actionPerformed(final ActionEvent e) {
                CFG_CAPTCHA.CFG.setCloseManualCaptchaDialogsOnExternalSolverUse(closeDialogsBox.isSelected());
            }
        });
        add(closeDialogsBox, "hidemode 3,spanx");
        /* The chosen solver starts right away instead of when it is its turn. */
        add(sendNowButton = new ExtButton(new AppAction() {
            {
                setName(_GUI.T.AbstractCaptchaDialog_useExternalSolver());
            }

            @Override
            public void actionPerformed(ActionEvent e) {
                sendNow();
            }
        }), "hidemode 3,spanx,pushx,growx");
        MigPanel east = new MigPanel("ins 0 0 0 0,wrap 2", "[fill][grow,fill]", "[]");
        east.setOpaque(false);
        east.add(timeoutLbl = new JLabel(), "hidemode 3,spanx");
        timeoutLbl.setForeground(LAFOptions.getInstance().getColorForErrorForeground());
        SwingUtils.toBold(timeoutLbl);
        east.add(durationLbl = createHeaderLabel((_GUI.T.ReconnectDialog_layoutDialogContent_duration())), "hidemode 3");
        east.add(duration = new JLabel(""), "hidemode 3");
        east.add(statusLbl = createHeaderLabel((_GUI.T.CESBubbleContent_CESBubbleContent_status())), "hidemode 3");
        east.add(status = new JLabel(""), "hidemode 3");
        progressCircle = createProgress(first.getService().getIcon(20));
        add(progressCircle, "width 32!,height 32!,pushx,growx,pushy,growy,aligny top");
        add(east);
        if (CFG_BUBBLE.CFG.isExternalCaptchaSolverNotificationImageVisible()) {
            if (challenge instanceof ImageCaptchaChallenge) {
                try {
                    ImageIcon icon = null;
                    icon = new ImageIcon(((ImageCaptchaChallenge) challenge).getAnnotatedImage());
                    if (icon.getIconWidth() > 300 || icon.getIconHeight() > 300) {
                        icon = new ImageIcon(IconIO.getScaledInstance(icon.getImage(), 300, 300));
                    }
                    add(new JSeparator(), "spanx,pushx,growx");
                    add(new JLabel(icon), "spanx,pushx,growx");
                } catch (IOException e) {
                    e.printStackTrace();
                }
            }
        }
        progressCircle.setIndeterminate(true);
        progressCircle.setValue(0);
        addMouseListener(new MouseListener() {
            @Override
            public void mouseReleased(MouseEvent e) {
            }

            @Override
            public void mousePressed(MouseEvent e) {
            }

            @Override
            public void mouseExited(MouseEvent e) {
            }

            @Override
            public void mouseEntered(MouseEvent e) {
            }

            @Override
            public void mouseClicked(MouseEvent e) {
                /* Only closes the bubble like its X button, skipping the captcha is up to the skip button. */
                if (bubble != null) {
                    bubble.hideBubble(0);
                }
            }
        });
        add(button = new ExtButton(new AppAction() {
            {
                setName(_GUI.T.CESBubbleContent_skipCaptcha());
                setSmallIcon(new AbstractIcon(IconKey.ICON_SKIPPED, 16));
            }

            @Override
            public void actionPerformed(ActionEvent e) {
                skipCaptcha();
            }
        }), "hidemode 3,spanx,pushx,growx");
        update();
    }

    /** Like the single skip of the captcha dialog: skips this captcha, which stops all solvers and closes their dialogs. */
    private void skipCaptcha() {
        job.setSkipRequest(SkipRequest.SINGLE);
        if (bubble != null) {
            bubble.hideBubble(0);
        }
    }

    private void sendNow() {
        if (offered.isEmpty()) {
            return;
        }
        final Object selected = solverBox.getSelectedItem();
        final ChallengeSolver<?> solver = selected instanceof ChallengeSolver ? (ChallengeSolver<?>) selected : offered.get(0);
        if (job.getLogger() != null) {
            job.getLogger().info("User chose external solver " + solver + " in the bubble -> start it now");
        }
        /*
         * Like in the captcha dialog: only the chosen solver is used and the dialog is closed. The order is important: the solver must be
         * released before the dialog solvers are stopped.
         */
        job.forceStart(solver);
        job.abortPendingExternalSolversExcept(solver);
        if (closeDialogsBox.isSelected()) {
            job.abortDialogSolvers(solver);
        }
    }

    /** True if a solver which asks the user in a captcha dialog (JDownloader or browser) is not done yet. */
    private <T> boolean isDialogSolverLeft(final SolverJob<T> job) {
        for (final ChallengeSolver<T> solver : job.getSolverList()) {
            switch (solver.getSolverType()) {
            case JD_LOCAL_DIALOG:
            case JD_LOCAL_BROWSER:
                if (!job.isDone(solver)) {
                    return true;
                }
                break;
            default:
                break;
            }
        }
        return false;
    }

    CESSolverJob<?> getShownSolver() {
        return solverJob;
    }

    /** Shows the status of the given solver, null shows the offer to send the captcha. */
    void showSolver(final CESSolverJob<?> solverJob) {
        this.solverJob = solverJob;
        latestStatus = null;
        startTime = Time.systemIndependentCurrentJVMTimeMillis();
        if (solverJob != null && bubble != null) {
            bubble.setHeaderText(CESBubble.getCaption(solverJob.getSolver()));
        }
        update();
    }

    private <T> boolean isExternalSolverLeft(final SolverJob<T> job) {
        for (final ChallengeSolver<T> solver : job.getSolverList()) {
            switch (solver.getSolverType()) {
            case EXTERNAL:
                if (!job.isDone(solver)) {
                    return true;
                }
                break;
            default:
                break;
            }
        }
        return false;
    }

    @Override
    public void stop() {
        stopped = true;
        final IconedProcessIndicator progressCircle = this.progressCircle;
        if (progressCircle != null) {
            progressCircle.setIndeterminate(false);
            progressCircle.setMaximum(100);
            progressCircle.setValue(100);
        }
        super.stop();
        update();
    }

    /** Shows the current state of the job. Closes the bubble if there is nothing to offer anymore. */
    public void update() {
        final boolean offer = solverJob == null && !stopped;
        long remaining = 0;
        if (offer) {
            if (job.isSolved() || !job.isAlive() || !isExternalSolverLeft(job)) {
                if (bubble != null) {
                    bubble.hideBubble(0);
                }
                return;
            }
            final List<ChallengeSolver<?>> pending = job.getPendingExternalSolvers();
            if (!pending.equals(offered)) {
                final Object selected = solverBox.getSelectedItem();
                offered = pending;
                final List<Object> items = new ArrayList<Object>(pending);
                if (pending.size() > 1) {
                    items.add(0, auto);
                }
                solverBox.setModel(new DefaultComboBoxModel(items.toArray()));
                if (items.contains(selected)) {
                    solverBox.setSelectedItem(selected);
                }
            }
            if (!offered.isEmpty()) {
                remaining = job.getRemainingWaitMillis(offered.get(0));
                timeoutLbl.setText(_GUI.T.CESBubbleContent_sendingToExternalSolverIn(TimeFormatter.formatMilliSeconds(remaining, 0)));
                if (bubble != null) {
                    bubble.setHeaderText(CESBubble.getCaption(offered.get(0)));
                }
            }
        } else if (solverJob != null) {
            final SolverStatus s = solverJob.getStatus();
            if (s != null) {
                latestStatus = s;
            }
            duration.setText(TimeFormatter.formatMilliSeconds(Time.systemIndependentCurrentJVMTimeMillis() - startTime, 0));
        }
        solverQuestionLbl.setVisible(offer && offered.size() > 1);
        solverBox.setVisible(offer && offered.size() > 1);
        /* Only if there is a dialog which could be closed. */
        final boolean closeDialogsOption = offer && !offered.isEmpty() && isDialogSolverLeft(job);
        closeDialogsBox.setVisible(closeDialogsOption);
        sendNowButton.setVisible(offer && !offered.isEmpty());
        /* Less than a second is displayed as 0 seconds. */
        timeoutLbl.setVisible(offer && remaining >= 1000);
        button.setVisible(!stopped);
        durationLbl.setVisible(solverJob != null);
        duration.setVisible(solverJob != null);
        statusLbl.setVisible(solverJob != null && latestStatus != null);
        status.setVisible(solverJob != null && latestStatus != null);
        if (latestStatus != null) {
            status.setText(latestStatus.getLabel());
            status.setIcon(latestStatus.getIcon());
        }
        final String state = offer + "|" + closeDialogsOption + "|" + offered.size() + "|" + (remaining / 1000) + "|" + stopped + "|" + status.getText();
        if (bubble != null && !state.equals(layoutState)) {
            layoutState = state;
            bubble.pack();
            BubbleNotify.getInstance().relayout();
        }
    }

    @Override
    public void updateLayout() {
    }

    public static void fill(ArrayList<Element> elements) {
    }

    public void setBubble(CESBubble cesBubble) {
        bubble = cesBubble;
        update();
    }
}
