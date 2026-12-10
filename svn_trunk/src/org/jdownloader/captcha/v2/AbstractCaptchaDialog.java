package org.jdownloader.captcha.v2;

import java.awt.Component;
import java.awt.Cursor;
import java.awt.Dialog.ModalExclusionType;
import java.awt.Dialog.ModalityType;
import java.awt.Dimension;
import java.awt.Graphics;
import java.awt.Image;
import java.awt.Insets;
import java.awt.Point;
import java.awt.Window;
import java.awt.event.ActionEvent;
import java.awt.event.ActionListener;
import java.awt.event.MouseAdapter;
import java.awt.event.MouseEvent;
import java.awt.event.MouseListener;
import java.awt.event.MouseMotionListener;
import java.net.URL;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

import javax.sound.sampled.AudioFormat;
import javax.sound.sampled.AudioInputStream;
import javax.sound.sampled.AudioSystem;
import javax.sound.sampled.BooleanControl;
import javax.sound.sampled.Clip;
import javax.sound.sampled.DataLine;
import javax.sound.sampled.FloatControl;
import javax.sound.sampled.LineEvent;
import javax.sound.sampled.LineEvent.Type;
import javax.sound.sampled.LineListener;
import javax.swing.BorderFactory;
import javax.swing.DefaultListCellRenderer;
import javax.swing.Icon;
import javax.swing.JButton;
import javax.swing.JComboBox;
import javax.swing.JComponent;
import javax.swing.JLabel;
import javax.swing.JList;
import javax.swing.JMenuItem;
import javax.swing.JPanel;
import javax.swing.JPopupMenu;
import javax.swing.JSlider;
import javax.swing.JToggleButton;
import javax.swing.KeyStroke;
import javax.swing.event.ChangeEvent;
import javax.swing.event.ChangeListener;

import jd.controlling.linkcrawler.CrawledLink;
import jd.controlling.captcha.CaptchaSettings;
import jd.controlling.captcha.CaptchaSettings.CrawlerCaptchaDialogDefaultAction;
import jd.controlling.captcha.CaptchaSettings.HosterCaptchaDialogDefaultAction;
import jd.gui.swing.dialog.DialogType;
import jd.gui.swing.jdgui.JDGui;
import jd.gui.swing.jdgui.views.settings.components.Checkbox;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.DownloadLink;
import jd.plugins.Plugin;
import jd.plugins.PluginForDecrypt;
import jd.plugins.PluginForHost;
import net.miginfocom.swing.MigLayout;

import org.appwork.exceptions.WTFException;
import org.appwork.storage.config.JsonConfig;
import org.appwork.swing.MigPanel;
import org.appwork.swing.components.ExtButton;
import org.appwork.utils.formatter.SizeFormatter;
import org.appwork.utils.formatter.TimeFormatter;
import org.appwork.utils.swing.SwingUtils;
import org.appwork.utils.swing.dialog.AbstractDialog;
import org.appwork.utils.swing.dialog.DefaultButtonPanel;
import org.appwork.utils.swing.dialog.Dialog;
import org.appwork.utils.swing.dialog.DialogCanceledException;
import org.appwork.utils.swing.dialog.DialogClosedException;
import org.appwork.utils.swing.dialog.dimensor.RememberLastDialogDimension;
import org.appwork.utils.swing.dialog.locator.RememberAbsoluteDialogLocator;
import org.appwork.utils.swing.windowmanager.WindowManager;
import org.appwork.utils.swing.windowmanager.WindowManager.FrameState;
import org.jdownloader.DomainInfo;
import org.jdownloader.actions.AppAction;
import org.jdownloader.captcha.v2.ChallengeSolver.SolverType;
import org.jdownloader.captcha.v2.solver.gui.Header;
import org.jdownloader.captcha.v2.solverjob.SolverJob;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.gui.views.components.HeaderScrollPane;
import org.jdownloader.images.AbstractIcon;
import org.jdownloader.images.BadgeIcon;
import org.jdownloader.images.NewTheme;
import org.jdownloader.plugins.controller.host.HostPluginController;
import org.jdownloader.plugins.controller.host.LazyHostPlugin;
import org.jdownloader.premium.PremiumInfoDialog;
import org.jdownloader.settings.GeneralSettings;
import org.jdownloader.settings.GraphicalUserInterfaceSettings;
import org.jdownloader.settings.SoundSettings;
import org.jdownloader.settings.staticreferences.CFG_CAPTCHA;
import org.jdownloader.settings.staticreferences.CFG_GUI;
import org.jdownloader.settings.staticreferences.CFG_SOUND;
import org.jdownloader.updatev2.gui.LAFOptions;

public abstract class AbstractCaptchaDialog<T> extends AbstractDialog<T> {
    // private LocationStorage config;
    protected boolean hideCaptchasForHost = false;

    @Override
    protected FrameState getWindowStateOnVisible() {
        return AbstractCaptchaDialog.getWindowState();
    }

    @Override
    public boolean isExpired(long currentTimeout) {
        boolean is = super.isExpired(currentTimeout);
        boolean cesActive = false;
        SolverJob<?> job = challenge.getJob();
        if (challenge != null) {
            // don't autoclose captcha dialog if an external solver is still active
            for (ChallengeSolver s : challenge.getJob().getSolverList()) {
                if (s.getSolverType() == SolverType.EXTERNAL && !challenge.getJob().isDone(s)) {
                    cesActive = true;
                }
            }
        }
        return is && !cesActive;
    }

    @Override
    public String formatCountdown(long currentTimeout) {
        if (currentTimeout < 0) {
            return "wait for C.E.S.";
        }
        return super.formatCountdown(currentTimeout);
    }

    @Override
    protected T createReturnValue() {
        return null;
    }

    /** The skip actions a captcha dialog can offer. Which of them a dialog offers depends on its type, see {@link #getSkipActions()}. */
    protected static enum SkipAction {
        SKIP_SINGLE,
        BLOCK_HOSTER,
        BLOCK_PACKAGE,
        BLOCK_ALL_CAPTCHAS,
        STOP_DOWNLOADS,
        CANCEL_LINKGRABBING,
        STOP_SHOWING_CRAWLER_CAPTCHAS
    }

    /** The skip actions of this dialog in the order of the dropdown: Download captchas have other actions than the other dialogs. */
    protected List<SkipAction> getSkipActions() {
        switch (getType()) {
        case HOSTER:
            return Arrays.asList(SkipAction.SKIP_SINGLE, SkipAction.BLOCK_HOSTER, SkipAction.BLOCK_PACKAGE, SkipAction.BLOCK_ALL_CAPTCHAS, SkipAction.STOP_DOWNLOADS);
        case CRAWLER:
        case ACCOUNT:
        case OTHER:
        default:
            return Arrays.asList(SkipAction.SKIP_SINGLE, SkipAction.CANCEL_LINKGRABBING, SkipAction.STOP_SHOWING_CRAWLER_CAPTCHAS);
        }
    }

    /** The skip action behind the visible cancel button: The setting of the dialog type (hoster, else crawler). */
    protected SkipAction getDefaultSkipAction() {
        if (isLoginCaptcha()) {
            /* Login captchas can only be skipped one by one, there is no dropdown. */
            return SkipAction.SKIP_SINGLE;
        }
        switch (getType()) {
        case HOSTER:
            final HosterCaptchaDialogDefaultAction hoster = CaptchaSettings.CFG.getHosterCaptchaDialogDefaultAction();
            if (hoster == null) {
                return SkipAction.SKIP_SINGLE;
            }
            switch (hoster) {
            case BLOCK_HOSTER:
                return SkipAction.BLOCK_HOSTER;
            case BLOCK_PACKAGE:
                return SkipAction.BLOCK_PACKAGE;
            case BLOCK_ALL_CAPTCHAS:
                return SkipAction.BLOCK_ALL_CAPTCHAS;
            case STOP_DOWNLOADS:
                return SkipAction.STOP_DOWNLOADS;
            case SKIP_SINGLE:
            default:
                return SkipAction.SKIP_SINGLE;
            }
        case CRAWLER:
        case ACCOUNT:
        case OTHER:
        default:
            final CrawlerCaptchaDialogDefaultAction crawler = CaptchaSettings.CFG.getCrawlerCaptchaDialogDefaultAction();
            if (crawler == null) {
                return SkipAction.SKIP_SINGLE;
            }
            switch (crawler) {
            case CANCEL_LINKGRABBING:
                return SkipAction.CANCEL_LINKGRABBING;
            case STOP_SHOWING_CRAWLER_CAPTCHAS:
                return SkipAction.STOP_SHOWING_CRAWLER_CAPTCHAS;
            case SKIP_SINGLE:
            default:
                return SkipAction.SKIP_SINGLE;
            }
        }
    }

    /** Sets the flag of the skip action, so the handler knows what to do after the dialog is closed, see ChallengeDialogHandler. */
    protected void applySkipAction(final SkipAction action) {
        switch (action) {
        case BLOCK_HOSTER:
            hideCaptchasForHost = true;
            break;
        case BLOCK_PACKAGE:
            hideCaptchasForPackage = true;
            break;
        case BLOCK_ALL_CAPTCHAS:
            hideAllCaptchas = true;
            break;
        case STOP_DOWNLOADS:
            stopDownloads = true;
            break;
        case CANCEL_LINKGRABBING:
            stopCrawling = true;
            break;
        case STOP_SHOWING_CRAWLER_CAPTCHAS:
            stopShowingCrawlerCaptchas = true;
            break;
        case SKIP_SINGLE:
        default:
            break;
        }
    }

    protected String getSkipActionName(final SkipAction action) {
        switch (action) {
        case BLOCK_HOSTER:
            return _GUI.T.AbstractCaptchaDialog_createPopup_skip_and_disable_all_downloads_from(getHost());
        case BLOCK_PACKAGE:
            return _GUI.T.AbstractCaptchaDialog_createPopup_skip_and_disable_package(getPackageName());
        case BLOCK_ALL_CAPTCHAS:
            return _GUI.T.AbstractCaptchaDialog_createPopup_skip_and_hide_all_captchas_download();
        case STOP_DOWNLOADS:
            return _GUI.T.AbstractCaptchaDialog_createPopup_skip_and_stop_all_downloads();
        case CANCEL_LINKGRABBING:
            return _GUI.T.AbstractCaptchaDialog_createPopup_cancel_linkgrabbing();
        case STOP_SHOWING_CRAWLER_CAPTCHAS:
            return _GUI.T.AbstractCaptchaDialog_createPopup_cancel_stop_showing_crawlercaptchs();
        case SKIP_SINGLE:
        default:
            if (isLoginCaptcha()) {
                return _GUI.T.AbstractCaptchaDialog_skipLoginCaptcha();
            }
            return type == DialogType.CRAWLER ? _GUI.T.lit_cancel() : _GUI.T.AbstractCaptchaDialog_AbstractCaptchaDialog_cancel();
        }
    }

    protected Icon getSkipActionIcon(final SkipAction action) {
        switch (action) {
        case BLOCK_HOSTER:
            try {
                return getDomainInfo().getIcon(16);
            } catch (final Throwable e) {
                e.printStackTrace();
                return null;
            }
        case BLOCK_PACKAGE:
            return new BadgeIcon(IconKey.ICON_PACKAGE_OPEN, IconKey.ICON_SKIPPED, 16);
        case BLOCK_ALL_CAPTCHAS:
            return NewTheme.I().getIcon(IconKey.ICON_CLEAR, 16);
        case STOP_DOWNLOADS:
        case CANCEL_LINKGRABBING:
            return new AbstractIcon(IconKey.ICON_STOP, 16);
        case STOP_SHOWING_CRAWLER_CAPTCHAS:
            return new AbstractIcon(IconKey.ICON_FIND, 16);
        case SKIP_SINGLE:
        default:
            return new AbstractIcon(IconKey.ICON_SKIPPED, 16);
        }
    }

    /** Gives the visible cancel button the name and the icon of the default skip action (like in the dropdown), see {@link #getDefaultSkipAction()}. */
    protected void customizeCancelButton(final JButton cancelButton) {
        final SkipAction action = getDefaultSkipAction();
        cancelButton.setText(getSkipActionName(action));
        cancelButton.setIcon(getSkipActionIcon(action));
    }

    /** The click on the cancel button does the default skip action. Closing the dialog (ESC, close button) does not, it skips only the single captcha. */
    @Override
    public void actionPerformed(final ActionEvent e) {
        if (e.getSource() == cancelButton) {
            applySkipAction(getDefaultSkipAction());
        }
        super.actionPerformed(e);
    }

    /** The dropdown of the cancel button: All skip actions of this dialog except the one that is already behind the button. */
    protected void createPopup() {
        final JPopupMenu popup = new JPopupMenu();
        final SkipAction defaultAction = getDefaultSkipAction();
        for (final SkipAction action : getSkipActions()) {
            if (action.equals(defaultAction)) {
                continue;
            }
            popup.add(new JMenuItem(new AppAction() {
                {
                    setName(getSkipActionName(action));
                    setSmallIcon(getSkipActionIcon(action));
                }

                @Override
                public void actionPerformed(ActionEvent e) {
                    applySkipAction(action);
                    setReturnmask(false);
                    dispose();
                }
            }));
        }
        Insets insets = LAFOptions.getInstance().getExtension().customizePopupBorderInsets();
        Dimension pref = popup.getPreferredSize();
        pref.height = popup.getComponentCount() * 24 + insets.top + insets.bottom;
        popup.setPreferredSize(pref);
        popup.show(cancelButton, +insets.left - pref.width + cancelButton.getWidth() + 8 + 5, +cancelButton.getHeight());
    }

    @Override
    public void onSetVisible(boolean b) {
        super.onSetVisible(b);
        if (b) {
            playCaptchaSound();
        }
    }

    @Override
    public ModalityType getModalityType() {
        return ModalityType.MODELESS;
    }

    protected volatile ChallengeSolver<?> externalSolverToUse;
    protected boolean                     hideCaptchasForPackage = false;
    protected final String                explain;
    protected boolean                     hideAllCaptchas;
    protected DomainInfo                  hosterInfo;
    protected JPanel                      iconPanel;

    public boolean isHideAllCaptchas() {
        return hideAllCaptchas;
    }

    protected Plugin              plugin;
    protected boolean             stopDownloads = false;
    protected DialogType          type;
    protected boolean             refresh;
    protected boolean             stopCrawling;
    protected boolean             stopShowingCrawlerCaptchas;
    protected final Challenge<T>  challenge;
    protected MouseMotionListener mouseMotionListener;
    protected MouseListener       mouseListener;

    public AbstractCaptchaDialog(Challenge<T> challenge, int flags, String title, DialogType type, DomainInfo domainInfo, String explain) {
        super(flags, title, null, _GUI.T.AbstractCaptchaDialog_AbstractCaptchaDialog_continue(), type == DialogType.CRAWLER ? _GUI.T.lit_cancel() : _GUI.T.AbstractCaptchaDialog_AbstractCaptchaDialog_cancel());
        this.challenge = challenge;
        if (JsonConfig.create(GraphicalUserInterfaceSettings.class).isCaptchaDialogUniquePositionByHosterEnabled()) {
            setLocator(new RememberAbsoluteDialogLocator("CaptchaDialog_" + domainInfo.getTld()));
        } else {
            setLocator(new RememberAbsoluteDialogLocator("CaptchaDialog"));
        }
        setDimensor(new RememberLastDialogDimension("Captcha-" + domainInfo.getTld()));
        if (explain != null) {
            this.explain = explain;
        } else {
            this.explain = challenge.getExplain();
        }
        this.hosterInfo = domainInfo;
        this.type = type;
        setPlugin(challenge.getPlugin());
        if (!challenge.canKeepAlive()) {
            // no reason to let the user stop the countdown if the result cannot be used after the countdown anyway
            setCountdownPausable(false);
        }
    }

    protected Challenge<T> getChallenge() {
        return challenge;
    }

    public static FrameState getWindowState() {
        for (Window w : Window.getWindows()) {
            if (WindowManager.getInstance().hasFocus(w)) {
                return FrameState.TO_FRONT_FOCUSED;
            }
        }
        FrameState ret = (FrameState) CFG_GUI.NEW_DIALOG_FRAME_STATE.getValue();
        if (ret == null) {
            ret = FrameState.TO_FRONT;
        }
        switch (ret) {
        case OS_DEFAULT:
        case TO_BACK:
            JDGui.getInstance().flashTaskbar();
        }
        return ret;
    }

    public static void playCaptchaSound() {
        URL soundUrl = null;
        if (JsonConfig.create(SoundSettings.class).isCaptchaSoundEnabled() && (soundUrl = NewTheme.I().getURL("sounds/", "captcha", ".wav")) != null) {
            final URL finalSoundUrl = soundUrl;
            new Thread("Captcha Sound") {
                public void run() {
                    AudioInputStream stream = null;
                    Clip clip = null;
                    try {
                        stream = AudioSystem.getAudioInputStream(finalSoundUrl);
                        final AudioFormat format = stream.getFormat();
                        final DataLine.Info info = new DataLine.Info(Clip.class, format);
                        if (AudioSystem.isLineSupported(info)) {
                            clip = (Clip) AudioSystem.getLine(info);
                            clip.open(stream);
                            try {
                                final FloatControl gainControl = (FloatControl) clip.getControl(FloatControl.Type.MASTER_GAIN);
                                float db = (20f * (float) Math.log(JsonConfig.create(SoundSettings.class).getCaptchaSoundVolumePercent() / 100f));
                                gainControl.setValue(Math.max(-80f, db));
                                BooleanControl muteControl = (BooleanControl) clip.getControl(BooleanControl.Type.MUTE);
                                muteControl.setValue(true);
                                muteControl.setValue(false);
                            } catch (Exception e) {
                                org.appwork.utils.logging2.extmanager.LoggerFactory.getDefaultLogger().log(e);
                            }
                            final AtomicBoolean runningFlag = new AtomicBoolean(true);
                            clip.addLineListener(new LineListener() {
                                @Override
                                public void update(LineEvent event) {
                                    if (event.getType() == Type.STOP) {
                                        runningFlag.set(false);
                                    }
                                }
                            });
                            clip.start();
                            Thread.sleep(1000);
                            while (clip.isRunning() && runningFlag.get()) {
                                Thread.sleep(100);
                            }
                        }
                    } catch (Throwable e) {
                        org.appwork.utils.logging2.extmanager.LoggerFactory.getDefaultLogger().log(e);
                    } finally {
                        try {
                            if (clip != null) {
                                final Clip finalClip = clip;
                                Thread thread = new Thread() {
                                    public void run() {
                                        finalClip.close();
                                    };
                                };
                                thread.setName("AudioStop");
                                thread.setDaemon(true);
                                thread.start();
                                thread.join(2000);
                            }
                        } catch (Throwable e) {
                        }
                        try {
                            if (stream != null) {
                                stream.close();
                            }
                        } catch (Throwable e) {
                        }
                    }
                }
            }.start();
        }
    }

    public boolean isStopCrawling() {
        return stopCrawling;
    }

    public boolean isStopShowingCrawlerCaptchas() {
        return stopShowingCrawlerCaptchas;
    }

    public void dispose() {
        if (!isInitialized()) {
            return;
        }
        super.dispose();
    }

    public String getCrawlerStatus() {
        switch (type) {
        case CRAWLER:
            return ((PluginForDecrypt) plugin).getCrawlerStatusString();
        default:
            return null;
        }
    }

    /** Hook for subclasses to add further buttons to the toolbar, right before the sound toggle. */
    protected void addAdditionalButtons(final JPanel toolbar) {
    }

    /**
     * The toolbar of the dialog: The additional buttons of the subclass, the sound toggle and the refresh button. It has a row of its own
     * above the countdown and the buttons (see {@link #createBottomPanel()}), so the dialog does not get wider if a button (e.g. the skip
     * button with the name of a long skip action) is wide.
     */
    protected MigPanel createCaptchaToolbar() {
        final MigPanel ret = new MigPanel("ins 0", "[]", "[grow,fill]");
        ret.setOpaque(false);
        addAdditionalButtons(ret);
        if (isSoundToggleVisible()) {
            ret.add(createSoundToggle(), "width 28!");
        }
        ret.add(createRefreshButton(), "width 28!");
        return ret;
    }

    /** The toolbar of the dialog, created together with the button panel. */
    protected MigPanel captchaToolbar;

    /** Two rows: The toolbar, then the countdown, the "Hate captchas" text and the buttons which the dialog adds. */
    @Override
    protected MigPanel createBottomPanel() {
        final MigPanel ret = new MigPanel("ins 0", "[]20[grow,fill][]", "[][]");
        if (captchaToolbar != null) {
            ret.add(captchaToolbar, "spanx 3,alignx left,wrap");
        }
        return ret;
    }

    /** True if the dialog shows the toggle for the (global) captcha sound. Not the case for dialogs that are no real captchas. */
    protected boolean isSoundToggleVisible() {
        return true;
    }

    /**
     * Creates the toggle for the global captcha sound setting (CaptchaSoundEnabled). It is the same setting for all captcha dialogs. Left
     * click: sound on/off. Right click: popup with a volume slider (CaptchaSoundVolumePercent).
     */
    protected JToggleButton createSoundToggle() {
        final Icon iconOn = new AbstractIcon(IconKey.ICON_AUDIO, 18);
        /* The theme has no mute icon: grayed out note with a red cancel badge */
        final Icon iconOff = new BadgeIcon(NewTheme.I().getDisabledIcon(iconOn), new AbstractIcon(IconKey.ICON_CANCEL, 11), 0, 0);
        final JToggleButton ret = new JToggleButton(iconOn);
        final Runnable update = new Runnable() {
            @Override
            public void run() {
                final boolean enabled = CFG_SOUND.CAPTCHA_SOUND_ENABLED.getValue().booleanValue();
                ret.setSelected(enabled);
                ret.setIcon(enabled ? iconOn : iconOff);
                ret.setToolTipText(_GUI.T.AbstractCaptchaDialog_soundToggle_tooltip(enabled ? CFG_SOUND.CAPTCHA_SOUND_VOLUME_PERCENT.getValue().intValue() + "%" : "off"));
            }
        };
        update.run();
        ret.setFocusable(false);
        final Runnable showVolumePopup = new Runnable() {
            @Override
            public void run() {
                final JSlider slider = new JSlider(0, 100, CFG_SOUND.CAPTCHA_SOUND_VOLUME_PERCENT.getValue().intValue());
                slider.setOpaque(false);
                slider.addChangeListener(new ChangeListener() {
                    @Override
                    public void stateChanged(ChangeEvent ev) {
                        CFG_SOUND.CAPTCHA_SOUND_VOLUME_PERCENT.setValue(slider.getValue());
                        /* Changing the volume enables the sound, a volume of 0 disables it */
                        CFG_SOUND.CAPTCHA_SOUND_ENABLED.setValue(slider.getValue() > 0);
                        update.run();
                        if (!slider.getValueIsAdjusting()) {
                            /* Preview of the new volume */
                            playCaptchaSound();
                        }
                    }
                });
                final JPopupMenu popup = new JPopupMenu();
                popup.add(slider);
                popup.show(ret, 0, ret.getHeight());
            }
        };
        ret.addActionListener(new ActionListener() {
            @Override
            public void actionPerformed(ActionEvent e) {
                if (ret.isSelected() && CFG_SOUND.CAPTCHA_SOUND_VOLUME_PERCENT.getValue().intValue() <= 0) {
                    /* Volume is 0: enabling the sound makes no sense without a volume. Only open the slider and keep the sound disabled. */
                    update.run();
                    showVolumePopup.run();
                    return;
                }
                CFG_SOUND.CAPTCHA_SOUND_ENABLED.setValue(ret.isSelected());
                update.run();
            }
        });
        ret.addMouseListener(new MouseAdapter() {
            @Override
            public void mousePressed(MouseEvent e) {
                showPopup(e);
            }

            @Override
            public void mouseReleased(MouseEvent e) {
                showPopup(e);
            }

            private void showPopup(MouseEvent e) {
                if (!e.isPopupTrigger()) {
                    return;
                }
                showVolumePopup.run();
            }
        });
        return ret;
    }

    /**
     * Creates the refresh button. A click sets the refresh flag and closes the dialog, see {@link #isRefresh()}. It is disabled if
     * {@link #isRefreshAllowed()} returns false.
     */
    protected ExtButton createRefreshButton() {
        final boolean refreshAllowed = Plugin.ChallengeRefreshVeto.NONE.equals(getRefreshVeto());
        final ExtButton refreshBtn = new ExtButton(new AppAction() {
            {
                setSmallIcon(new AbstractIcon(IconKey.ICON_REFRESH, 18));
                /* A disabled button explains why a refresh is not possible anymore. */
                setTooltipText(getRefreshTooltip());
                if (refreshAllowed) {
                    /* No shortcut (and no shortcut hint in the tooltip) if a refresh is not possible anymore. */
                    KeyStroke ks = KeyStroke.getKeyStroke(CFG_GUI.CFG.getShortcutForCaptchaDialogRefresh());
                    if (ks == null) {
                        ks = KeyStroke.getKeyStroke("pressed F5");
                    }
                    setAccelerator(ks);
                }
                setEnabled(refreshAllowed);
            }

            @Override
            public void actionPerformed(ActionEvent e) {
                refresh = true;
                setReturnmask(false);
                dispose();
            }
        }) {
            @Override
            public int getTooltipDelay(Point mousePositionOnScreen) {
                return 500;
            }
        };
        refreshBtn.setRolloverEffectEnabled(true);
        return refreshBtn;
    }

    @Override
    protected DefaultButtonPanel getDefaultButtonPanel() {
        final DefaultButtonPanel ret = new DefaultButtonPanel("ins 0", "[]", "0[grow,fill]0") {
            @Override
            public void addCancelButton(final JButton cancelButton) {
                super.addCancelButton(cancelButton);
                customizeCancelButton(cancelButton);
                if (isLoginCaptcha()) {
                    /* Login captchas can only be skipped one by one, so there is no dropdown. */
                    return;
                }
                final JButton bt = new JButton(new AbstractIcon(IconKey.ICON_POPDOWNSMALL, -1)) {
                    public void setBounds(int x, int y, int width, int height) {
                        int delta = 5;
                        super.setBounds(x - delta, y, width + delta, height);
                    }
                };
                bt.addActionListener(new ActionListener() {
                    @Override
                    public void actionPerformed(ActionEvent e) {
                        createPopup();
                    }
                });
                super.add(bt, "gapleft 0,width 8!");
            }
        };
        ret.setOpaque(false);
        captchaToolbar = createCaptchaToolbar();
        ExtButton premium = new ExtButton(new AppAction() {
            /**
             *
             */
            private static final long serialVersionUID = -3551320196255605774L;
            {
                setName(_GUI.T.CaptchaDialog_getDefaultButtonPanel_premium());
            }

            public void actionPerformed(ActionEvent e) {
                if (CFG_CAPTCHA.CFG.isCancelDialogCountdownOnHateCaptchaClick()) {
                    cancel();
                }
                PremiumInfoDialog d = new PremiumInfoDialog(hosterInfo, _GUI.T.PremiumInfoDialog_PremiumInfoDialog_(hosterInfo.getTld()), "CaptchaDialog");
                try {
                    Dialog.getInstance().showDialog(d);
                } catch (DialogClosedException e1) {
                    e1.printStackTrace();
                } catch (DialogCanceledException e1) {
                    e1.printStackTrace();
                }
            }
        });
        premium.setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR));
        premium.setRolloverEffectEnabled(true);
        // premium.setBorder(BorderFactory.createMatteBorder(0, 0, 1, 0,
        // premium.getForeground()));
        LazyHostPlugin plg = HostPluginController.getInstance().get(hosterInfo.getTld());
        if (plg != null && plg.isPremium() && CFG_GUI.CFG.isHateCaptchasTextInCaptchaDialogVisible()) {
            ret.add(premium);
        }
        SwingUtils.setOpaque(premium, false);
        return ret;
    }

    public DomainInfo getDomainInfo() {
        return hosterInfo;
    }

    public long getFilesize() {
        switch (type) {
        case HOSTER:
            if (plugin == null || ((PluginForHost) plugin).getDownloadLink() == null) {
                return -1;
            }
            return ((PluginForHost) plugin).getDownloadLink().getView().getBytesTotal();
        default:
            return -1;
        }
    }

    public String getHelpText() {
        return explain;
    }

    public String getHost() {
        switch (type) {
        case HOSTER:
            return ((PluginForHost) plugin).getHost(((PluginForHost) plugin).getDownloadLink(), null, false);
        case ACCOUNT:
        case CRAWLER:
            return plugin.getHost();
        default:
            return challenge.getHost();
        }
    }

    protected String getPackageName() {
        switch (type) {
        case HOSTER:
            if (plugin == null || ((PluginForHost) plugin).getDownloadLink() == null) {
                return null;
            }
            return ((PluginForHost) plugin).getDownloadLink().getFilePackage().getName();
        default:
            return null;
        }
    }

    public DialogType getType() {
        return type;
    }

    public boolean isHideCaptchasForHost() {
        return hideCaptchasForHost;
    }

    public boolean isHideCaptchasForPackage() {
        return hideCaptchasForPackage;
    }

    public boolean isStopDownloads() {
        return stopDownloads;
    }

    public String getFilename() {
        switch (type) {
        case HOSTER: {
            final DownloadLink link;
            if (plugin == null || (link = ((PluginForHost) plugin).getDownloadLink()) == null) {
                return null;
            }
            return link.getView().getDisplayName();
        }
        case CRAWLER: {
            final CrawledLink link;
            if (plugin == null || (link = plugin.getCurrentLink()) == null) {
                return null;
            }
            return link.getName();
        }
        default:
            return null;
        }
    }

    protected Header createHeader() {
        final Header headerPanel;
        final String headerText;
        if (type == DialogType.ACCOUNT) {
            // TODO:
            throw new WTFException("FIXME");
        } else if (type == DialogType.HOSTER) {
            if (!JsonConfig.create(GeneralSettings.class).isShowFileNameInCaptchaDialogEnabled()) {
                return null;
            }
            final String fileName = getFilename();
            headerPanel = new Header("ins 0 0 1 0", "[grow,fill]", "[]");
            final long fileSize = getFilesize();
            if (fileSize > 0) {
                headerText = (_GUI.T.CaptchaDialog_layoutDialogContent_header(fileName, SizeFormatter.formatBytes(fileSize), hosterInfo.getTld()));
            } else {
                headerText = (_GUI.T.CaptchaDialog_layoutDialogContent_header2(fileName, hosterInfo.getTld()));
            }
        } else if (type == DialogType.CRAWLER) {
            headerPanel = new Header("ins 0 0 1 0", "[grow,fill]", "[grow,fill]");
            final String crawlerStatus = getCrawlerStatus();
            if (crawlerStatus == null) {
                headerText = (_GUI.T.CaptchaDialog_layoutDialogContent_header_crawler(hosterInfo.getTld()));
            } else {
                headerText = (_GUI.T.CaptchaDialog_layoutDialogContent_header_crawler2(crawlerStatus, hosterInfo.getTld()));
            }
        } else {
            return null;
        }
        final JLabel header = new JLabel() {
            private boolean setting = false;

            protected void paintComponent(Graphics g) {
                if (headerText != null) {
                    setting = true;
                    try {
                        setText(org.appwork.sunwrapper.sun.swing.SwingUtilities2Wrapper.clipStringIfNecessary(this, this.getFontMetrics(getFont()), headerText, getWidth() - 30));
                    } catch (Throwable e) {
                        // http://www.oracle.com/technetwork/java/faq-sun-packages-142232.html
                        e.printStackTrace();
                        setText(headerText);
                    }
                    setting = false;
                }
                super.paintComponent(g);
            }

            public void repaint() {
                if (setting) {
                    return;
                }
                super.repaint();
            }

            public void revalidate() {
                if (setting) {
                    return;
                }
                super.revalidate();
            }
        };
        header.setIcon(hosterInfo.getFavIcon());
        headerPanel.add(header);
        return headerPanel;
    }

    @Override
    public JComponent layoutDialogContent() {
        getDialog().setModalityType(getModalityType());
        final LAFOptions lafOptions = LAFOptions.getInstance();
        MigPanel field = new MigPanel("ins 0,wrap 1", "[grow,fill]", "[grow,fill]");
        SwingUtils.setOpaque(field, false);
        getDialog().setMinimumSize(new Dimension(0, 0));
        final JPanel panel = new JPanel(getDialogLayout());
        SwingUtils.setOpaque(panel, false);
        LAFOptions.applyBackground(lafOptions.getColorForPanelBackground(), field);
        getDialog().setModalExclusionType(ModalExclusionType.TOOLKIT_EXCLUDE);
        addBeforeImage(field);
        iconPanel = createCaptchaPanel();
        if (iconPanel != null) {
            SwingUtils.setOpaque(iconPanel, false);
            // iconPanel.add(refreshBtn, "alignx right,aligny bottom");
            if (CFG_CAPTCHA.CFG.isCancelDialogCountdownOnMouseMove()) {
                iconPanel.addMouseMotionListener(mouseMotionListener = new MouseMotionListener() {
                    private Point lastMouse;

                    @Override
                    public void mouseDragged(MouseEvent e) {
                        cancel();
                    }

                    @Override
                    public void mouseMoved(MouseEvent e) {
                        if (lastMouse != null && !lastMouse.equals(e.getPoint())) {
                            cancel();
                        }
                        lastMouse = e.getPoint();
                    }
                });
            }
            if (CFG_CAPTCHA.CFG.isCancelDialogCountdownOnMouseClick()) {
                iconPanel.addMouseListener(mouseListener = new MouseListener() {
                    @Override
                    public void mouseClicked(MouseEvent e) {
                        cancel();
                    }

                    @Override
                    public void mousePressed(MouseEvent e) {
                        cancel();
                    }

                    @Override
                    public void mouseReleased(MouseEvent e) {
                        cancel();
                    }

                    @Override
                    public void mouseEntered(MouseEvent e) {
                        // no cancel here. this would cancel the timeout if the dialog appears under the mouse - even if it does not move
                    }

                    @Override
                    public void mouseExited(MouseEvent e) {
                        cancel();
                    }
                });
            }
            field.add(iconPanel);
        }
        final HeaderScrollPane sp = createHeaderScrollPane(field);
        if (!CFG_GUI.CFG.isCaptchaDialogBorderAroundImageEnabled()) {
            sp.setBorder(BorderFactory.createEmptyBorder(0, 0, 0, 0));
            SwingUtils.setOpaque(field, false);
        }
        panel.add(sp);
        final Header header = createHeader();
        if (header != null) {
            sp.setColumnHeaderView(header);
        }
        return panel;
    }

    protected void addBeforeImage(MigPanel field) {
    }

    /**
     * Returns the external solver the user chose to use right now instead of solving manually, or null. If set, the dialog was closed by
     * the "use external solver now" button and must not be handled like a skip.
     */
    public ChallengeSolver<?> getExternalSolverToUse() {
        return externalSolverToUse;
    }

    /**
     * Adds a hint and one button per pending external solver to the given dialog content. Does nothing if there is no external solver that
     * would be used after this dialog. Has to be called by the subclass after the rest of the content has been added.
     */
    protected void addExternalSolverPanel(final JComponent container) {
        final SolverJob<?> job = challenge.getJob();
        if (job == null) {
            return;
        }
        final List<ChallengeSolver<?>> solvers = job.getPendingExternalSolvers();
        if (solvers.size() == 0) {
            return;
        }
        /*
         * The pending solvers are already in the order in which they are used (the order of the solvers in the job, see
         * SolverJob#getPreviousSolver). Only the wait until the captcha is sent to the first external solver is shown.
         */
        final ChallengeSolver<?> first = solvers.get(0);
        final long remaining = job.getRemainingWaitMillis(first);
        final MigPanel externalPanel = new MigPanel("ins 5 0 0 0,wrap 1", "[grow,fill]", "[]");
        SwingUtils.setOpaque(externalPanel, false);
        /* Fixed html width: a plain label would make the whole dialog as wide as the text. */
        externalPanel.add(new JLabel("<html><body style='width:320px'>" + _GUI.T.AbstractCaptchaDialog_externalSolverHint(TimeFormatter.formatMilliSeconds(remaining, 0), first.getService().getName()) + "</body></html>"), "wmin 0");
        externalPanel.add(new JLabel(_GUI.T.AbstractCaptchaDialog_useExternalSolverQuestion()), "gaptop 5");
        /* Dropdown + one button: the dialog does not grow with the number of configured external solvers. */
        final MigPanel selectPanel = new MigPanel("ins 0", "[][]", "[]");
        SwingUtils.setOpaque(selectPanel, false);
        /* "Auto" entry (only if there is a choice) is selected by default and means: the solver that would be used first anyway. */
        final Object auto = new Object();
        final List<Object> items = new ArrayList<Object>();
        if (solvers.size() > 1) {
            items.add(auto);
        }
        items.addAll(solvers);
        final JComboBox solverBox = new JComboBox(items.toArray());
        solverBox.setRenderer(new DefaultListCellRenderer() {
            private static final long serialVersionUID = 1L;

            @Override
            public Component getListCellRendererComponent(final JList list, final Object value, final int index, final boolean isSelected, final boolean cellHasFocus) {
                if (value == auto) {
                    final JLabel autoLabel = (JLabel) super.getListCellRendererComponent(list, _GUI.T.AbstractCaptchaDialog_autoSolver(), index, isSelected, cellHasFocus);
                    autoLabel.setIcon(NewTheme.I().getIcon(IconKey.ICON_OCR, 18));
                    return autoLabel;
                }
                final SolverService service = ((ChallengeSolver<?>) value).getService();
                final JLabel ret = (JLabel) super.getListCellRendererComponent(list, service.getName(), index, isSelected, cellHasFocus);
                ret.setIcon(service.getIcon(18));
                return ret;
            }
        });
        solverBox.setMaximumRowCount(10);
        final JButton button = new JButton(new AppAction() {
            {
                setName(_GUI.T.AbstractCaptchaDialog_useExternalSolver());
            }

            @Override
            public void actionPerformed(final ActionEvent e) {
                final Object selected = solverBox.getSelectedItem();
                /* Auto = first solver of the list, i.e. the one that would be used first anyway. */
                final ChallengeSolver<?> solver = selected == auto ? solvers.get(0) : (ChallengeSolver<?>) selected;
                final SolverJob<?> job = challenge.getJob();
                if (job.getLogger() != null) {
                    job.getLogger().info("User chose external solver " + solver + " in " + AbstractCaptchaDialog.this.getClass().getSimpleName() + " -> close dialog and start it now");
                }
                /* Order is important: the solver must be released before this dialog's solver is stopped. */
                externalSolverToUse = solver;
                job.forceStart(solver);
                /* Only the chosen solver is used: the other waiting external solvers would start as soon as this dialog is closed. */
                job.abortPendingExternalSolversExcept(solver);
                setReturnmask(false);
                dispose();
            }
        });
        selectPanel.add(solverBox);
        selectPanel.add(button);
        externalPanel.add(selectPanel, "alignx left");
        container.add(externalPanel, "growy 0");
    }

    /** True if the captcha is needed to log in to an account, see {@link Plugin#isAccountLoginCaptchaChallenge(Challenge)}. */
    protected boolean isLoginCaptcha() {
        final Plugin plugin = this.plugin;
        return plugin != null && plugin.isAccountLoginCaptchaChallenge(challenge);
    }

    /**
     * Adds the setting "Avoid external solvers for login captchas" with a short description (the long one is the tooltip) to the given
     * dialog content. It is only shown for login captchas (see {@link Plugin#isAccountLoginCaptchaChallenge(Challenge)}) and only if the
     * user has at least one usable external solver which could solve this captcha type, because otherwise the setting has no effect. Has
     * to be called by the subclass after the rest of the content has been added.
     */
    protected void addLoginCaptchaPanel(final JComponent container) {
        if (!isLoginCaptcha()) {
            return;
        }
        if (!ChallengeResponseController.getInstance().isUsableExternalSolverAvailable(CAPTCHA_TYPE.getCaptchaTypeForChallenge(challenge))) {
            return;
        }
        final MigPanel loginPanel = new MigPanel("ins 5 0 0 0,wrap 1", "[grow,fill]", "[]");
        SwingUtils.setOpaque(loginPanel, false);
        final Checkbox avoidExternalSolvers = new Checkbox(CFG_CAPTCHA.AVOID_AUTO_SOLVER_FOR_LOGIN_CAPTCHAS);
        avoidExternalSolvers.setText(_GUI.T.AbstractCaptchaDialog_avoidExternalSolversForLoginCaptchas());
        avoidExternalSolvers.setToolTipText("<html><body style='width:400px'>" + _GUI.T.AbstractCaptchaDialog_avoidExternalSolversForLoginCaptchas_tooltip() + "</body></html>");
        loginPanel.add(avoidExternalSolvers);
        /* Fixed html width: a plain label would make the whole dialog as wide as the text. */
        /* Indented so it starts about where the text of the checkbox starts. */
        loginPanel.add(new JLabel("<html><body style='width:320px'>" + _GUI.T.AbstractCaptchaDialog_avoidExternalSolversForLoginCaptchas_description() + "</body></html>"), "wmin 0,gapleft 22");
        container.add(loginPanel, "growy 0");
    }

    protected HeaderScrollPane createHeaderScrollPane(MigPanel field) {
        return new HeaderScrollPane(field);
    }

    protected MigLayout getDialogLayout() {
        return new MigLayout("ins 0,wrap 1", "[fill,grow]", "[grow,fill]");
    }

    protected abstract JPanel createCaptchaPanel();

    /** Returns the reason why the challenge cannot be refreshed */
    protected Plugin.ChallengeRefreshVeto getRefreshVeto() {
        final Plugin plugin = this.plugin;
        if (plugin == null) {
            return Plugin.ChallengeRefreshVeto.REFRESH_CAPTCHA_TYPE_NOT_ALLOWED;
        }
        return plugin.getChallengeRefreshVeto(getChallenge());
    }

    /** Returns the tooltip of the refresh button */
    protected String getRefreshTooltip() {
        /* The plugin tells why the challenge cannot be refreshed. */
        final Plugin.ChallengeRefreshVeto veto = getRefreshVeto();
        switch (veto) {
        case NONE:
            return _GUI.T.CaptchaDialog_layoutDialogContent_refresh();
        default:
            return veto.getLabel();
        }
    }

    public boolean isRefresh() {
        return refresh;
    }

    public void setRefresh(boolean refresh) {
        this.refresh = refresh;
    }

    public List<? extends Image> getIconList() {
        return JDGui.getInstance().getMainFrame().getIconImages();
    }

    @Override
    public Window getOwner() {
        return JDGui.getInstance().getMainFrame();
    }

    protected void setPlugin(Plugin plugin) {
        this.plugin = plugin;
    }
}
