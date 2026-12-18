package jd.gui.swing.jdgui.views.settings.panels.anticaptcha;

import java.awt.Dimension;
import java.awt.Font;
import java.awt.event.ActionEvent;
import java.awt.event.ActionListener;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Map;
import java.util.Set;

import javax.swing.ButtonGroup;
import javax.swing.Icon;
import javax.swing.JButton;
import javax.swing.JCheckBox;
import javax.swing.JLabel;
import javax.swing.JRadioButton;
import javax.swing.JScrollPane;
import javax.swing.SwingUtilities;
import javax.swing.event.TableModelEvent;
import javax.swing.event.TableModelListener;

import org.appwork.storage.config.ConfigInterface;
import org.appwork.storage.config.ValidationException;
import org.appwork.storage.config.events.GenericConfigEventListener;
import org.appwork.storage.config.handler.KeyHandler;
import org.appwork.swing.MigPanel;
import org.appwork.uio.UIOManager;
import org.appwork.utils.swing.EDTRunner;
import org.appwork.utils.swing.SwingUtils;
import org.jdownloader.actions.AppAction;
import org.jdownloader.api.myjdownloader.MyJDownloaderConnectionStatus;
import org.jdownloader.api.myjdownloader.MyJDownloaderController;
import org.jdownloader.api.myjdownloader.event.MyJDownloaderListener;
import org.jdownloader.captcha.v2.CaptchaSolverCaptchaTypesSettingsPanelBuilder;
import org.jdownloader.captcha.v2.CaptchaSolverCaptchaTypesSettingsPanelBuilder.SolverServiceCaptchaTypeAccessor;
import org.jdownloader.captcha.v2.CaptchaSolverLimitRule;
import org.jdownloader.captcha.v2.CaptchaSolverStatistics;
import org.jdownloader.captcha.v2.ChallengeResponseController;
import org.jdownloader.captcha.v2.ChallengeSolver.SolverFeature;
import org.jdownloader.captcha.v2.SolverService;
import org.jdownloader.captcha.v2.solver.service.BrowserSolverService;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.images.AbstractIcon;
import org.jdownloader.images.NewTheme;
import org.jdownloader.plugins.components.captchasolver.PluginForCaptchaSolverSolverService;
import org.jdownloader.plugins.components.config.CaptchaSolverPluginConfig;
import org.jdownloader.settings.staticreferences.CFG_GENERAL;

import jd.controlling.AccountController;
import jd.controlling.AccountControllerEvent;
import jd.controlling.AccountControllerListener;
import jd.gui.swing.jdgui.BasicJDTable;
import jd.gui.swing.jdgui.views.settings.components.SettingsButton;
import jd.gui.swing.jdgui.views.settings.components.SettingsComponent;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.PluginConfigPanelNG;

public class SolverOrderContainer extends org.appwork.swing.MigPanel implements SettingsComponent {
    private final SolverOrderTable     solverOrder;
    /** Opens the timing dialog, shown directly below the solver table. */
    private final JButton              timingButton;
    /** Opens the statistics of the selected solver in this session, greyed out as long as there are none. */
    private final JButton              statisticsButton;
    private BasicJDTable<CAPTCHA_TYPE> detailTable;
    private JScrollPane                detailScrollPane;
    private JLabel                     detailLabel;
    private JLabel                     descriptionLabel;
    private MigPanel                   limitsPanel;
    private JLabel                     settingsLabel;
    private JScrollPane                configScrollPane;
    private MigPanel                   displayModePanel;
    /** "Enable custom limits" switch below the solver's settings, only shown for external (plugin based) solvers. */
    private JCheckBox                  customLimitsCheckBox;
    /** Holds the custom limits table, only filled and visible while the "Enable custom limits" switch is on. */
    private MigPanel                   customLimitsContainer;
    /** The solver currently shown below the solver table, or null if none is selected. */
    private SolverService              selectedSolver;
    /** The generic config panel of the selected solver (knows which config to reset), or null if no solver is selected. */
    private PluginConfigPanelNG        configPanel;
    /** Resets all settings of the selected solver. */
    private SettingsButton             resetButton;
    private SolverOrderTable.SelectionListener selectionListener;
    /** True if the details and settings of {@link #selectedSolver} are currently shown (only done for usable solvers, see {@link SolverService#isUsable()}). */
    private boolean                    detailsShown         = false;
    /** The config keys of the selected solver which are observed to keep the reset button's enabled state up to date. */
    @SuppressWarnings("rawtypes")
    private final List<KeyHandler>             observedKeys         = new ArrayList<KeyHandler>();
    private final GenericConfigEventListener<Object> defaultStateListener = new GenericConfigEventListener<Object>() {
        @Override
        public void onConfigValueModified(final KeyHandler<Object> keyHandler, final Object newValue) {
            updateResetButtonState();
            onSelectedSolverConfigChanged();
        }

        @Override
        public void onConfigValidatorError(final KeyHandler<Object> keyHandler, final Object invalidValue, final ValidationException validateException) {
        }
    };
    /* The ready state of the selected solver depends on these (accounts, global account setting, MyJDownloader connection). */
    private final AccountControllerListener           accountListener   = new AccountControllerListener() {
        @Override
        public void onAccountControllerEvent(final AccountControllerEvent event) {
            onSelectedSolverConfigChanged();
        }
    };
    private final MyJDownloaderListener               myJDListener      = new MyJDownloaderListener() {
        @Override
        public void onMyJDownloaderConnectionStatusChanged(final MyJDownloaderConnectionStatus status, final int connections) {
            onSelectedSolverConfigChanged();
        }
    };
    private final GenericConfigEventListener<Boolean> accountsSettingListener = new GenericConfigEventListener<Boolean>() {
        @Override
        public void onConfigValueModified(final KeyHandler<Boolean> keyHandler, final Boolean newValue) {
            onSelectedSolverConfigChanged();
        }

        @Override
        public void onConfigValidatorError(final KeyHandler<Boolean> keyHandler, final Boolean invalidValue, final ValidationException validateException) {
        }
    };
    /**
     * Display mode of the captcha types table: true = only the captcha types the solver supports, false = all captcha types. Global, i.e.
     * not stored per solver, so it stays as the user last chose it when another solver gets selected. Not persisted: after a restart the
     * default (supported types only) applies again.
     */
    private boolean                    showOnlySupportedCaptchaTypes = true;

    public SolverOrderContainer(SolverOrderTable urlOrder) {
        /* gapy 0: no implicit inter-row gaps, so the height reserved in getConstraints() stays exact (all gaps are set explicitly). */
        super("ins 0, gapy 0", "[grow,fill]", "[][][][][][][][][][][][]");
        this.solverOrder = urlOrder;
        /* Main solver order table. Slightly narrower on the right; never shows any scrollbar. */
        final JScrollPane sp = urlOrder.createScrollPane();
        SwingUtils.setOpaque(this, false);
        add(sp, "wrap");
        /*
         * Opens the timing dialog (how a captcha runs through the solvers). Always shown, left aligned below the table, but only usable
         * for usable solvers, see updateTimingButton().
         */
        timingButton = new JButton(new AppAction() {
            {
                setIconKey(IconKey.ICON_SETTINGS);
                setName(_GUI.T.SolverOrderContainer_configureTimings());
                setTooltipText(_GUI.T.SolverOrderContainer_configureTimings_tooltip());
            }

            @Override
            public void actionPerformed(final ActionEvent e) {
                UIOManager.I().show(null, new SolverTimingDialog(selectedSolver));
            }
        });
        statisticsButton = new JButton(new AppAction() {
            {
                setIconKey(IconKey.ICON_LIST);
                setName(_GUI.T.SolverOrderContainer_viewStatistics());
                setTooltipText(_GUI.T.SolverOrderContainer_viewStatistics_tooltip());
            }

            @Override
            public void actionPerformed(final ActionEvent e) {
                final SolverService solver = selectedSolver;
                if (solver != null) {
                    UIOManager.I().show(null, new SolverStatisticsDialog(solver));
                }
            }
        });
        updateTimingButton();
        /* Enabled/ready state of the solvers changes: the table model is updated then. */
        urlOrder.getModel().addTableModelListener(new TableModelListener() {
            @Override
            public void tableChanged(final TableModelEvent e) {
                updateTimingButton();
            }
        });
        /*
         * Button row below the table, left aligned: the captcha wizard (only if the debug panel is available) comes first, then the timing button.
         */
        final MigPanel buttonRow = new MigPanel("ins 0", "[][][]", "[]");
        SwingUtils.setOpaque(buttonRow, false);
        if (CaptchaConfigPanel.isDebugPanelAvailable()) {
            final JButton wizardButton = new JButton(new AppAction() {
                {
                    setIconKey(IconKey.ICON_WIZARD);
                    setName(_GUI.T.CaptchaWizard_button());
                    setTooltipText(_GUI.T.CaptchaWizard_button_tooltip());
                }

                @Override
                public void actionPerformed(final ActionEvent e) {
                    CaptchaWizardDialog.showWizard();
                    /* The wizard may have changed the solver order: show it in the table. */
                    ((SolverOrderTableModel) solverOrder.getModel()).reloadOrder();
                }
            });
            buttonRow.add(wizardButton);
        }
        buttonRow.add(timingButton);
        buttonRow.add(statisticsButton);
        add(buttonRow, "gaptop 6, alignx left, growx 0, wrap");
        /* Header label shown above the detail table; separated from the solver table above by a gap. */
        detailLabel = new JLabel();
        detailLabel.setVisible(false);
        add(detailLabel, "gaptop 15, wrap");
        // Optional per-solver description shown above the detail table
        descriptionLabel = new JLabel();
        descriptionLabel.setVisible(false);
        add(descriptionLabel, "growx, wmin 10, wrap");
        /* "Captcha types to display" switch above the captcha types table: supported captcha types only vs. all captcha types. */
        displayModePanel = new MigPanel("ins 0", "[][][]", "[]");
        SwingUtils.setOpaque(displayModePanel, false);
        final JRadioButton supportedOnlyRadio = new JRadioButton(_GUI.T.CaptchaTypesTable_displayMode_supportedOnly(), showOnlySupportedCaptchaTypes);
        final JRadioButton allRadio = new JRadioButton(_GUI.T.CaptchaTypesTable_displayMode_all(), !showOnlySupportedCaptchaTypes);
        supportedOnlyRadio.setOpaque(false);
        allRadio.setOpaque(false);
        final ButtonGroup displayModeGroup = new ButtonGroup();
        displayModeGroup.add(supportedOnlyRadio);
        displayModeGroup.add(allRadio);
        supportedOnlyRadio.addActionListener(new ActionListener() {
            @Override
            public void actionPerformed(final ActionEvent e) {
                setShowOnlySupportedCaptchaTypes(true);
            }
        });
        allRadio.addActionListener(new ActionListener() {
            @Override
            public void actionPerformed(final ActionEvent e) {
                setShowOnlySupportedCaptchaTypes(false);
            }
        });
        displayModePanel.add(new JLabel(_GUI.T.CaptchaTypesTable_displayMode()));
        displayModePanel.add(supportedOnlyRadio);
        displayModePanel.add(allRadio);
        displayModePanel.setVisible(false);
        add(displayModePanel, "gaptop 6, wrap");
        // Detail table, initially hidden
        detailScrollPane = new JScrollPane();
        /* Never scroll: the detail table is always shown at full size (all rows). */
        detailScrollPane.setVerticalScrollBarPolicy(JScrollPane.VERTICAL_SCROLLBAR_NEVER);
        detailScrollPane.setHorizontalScrollBarPolicy(JScrollPane.HORIZONTAL_SCROLLBAR_NEVER);
        detailScrollPane.setVisible(false);
        passMouseWheelToParent(detailScrollPane);
        add(detailScrollPane, "gaptop 6, growx, wrap");
        /* Server-side limits info line, shown below the captcha-types table for plugin-based (account) solvers only. */
        limitsPanel = new MigPanel("ins 0, wrap 1, gapy 2", "[]", "[]");
        SwingUtils.setOpaque(limitsPanel, false);
        limitsPanel.setVisible(false);
        add(limitsPanel, "gaptop 12, wrap");
        /* "<solver> Settings" section header (gear icon) shown BELOW the captcha-types table, above the config panel. */
        settingsLabel = new JLabel("Settings", NewTheme.I().getIcon(IconKey.ICON_SETTINGS, 18), JLabel.LEADING);
        settingsLabel.setVisible(false);
        add(settingsLabel, "gaptop 12, wrap");
        /* Config panel of the selected solver, shown below the "Settings" header. */
        configScrollPane = new JScrollPane();
        configScrollPane.setHorizontalScrollBarPolicy(JScrollPane.HORIZONTAL_SCROLLBAR_NEVER);
        /*
         * No border/background: the settings are meant to be on the same level (left edge) as the items around them, like the "Enable
         * custom limit rules" switch below, and not look like they lie in an extra panel.
         */
        configScrollPane.setBorder(null);
        configScrollPane.setViewportBorder(null);
        configScrollPane.setOpaque(false);
        configScrollPane.getViewport().setOpaque(false);
        /*
         * Like the two scroll panes above, this one is sized to show its content in full, so it never needs its own scrollbar; forward the
         * mouse wheel to the surrounding scroll pane so scrolling keeps working while the mouse is over the solver's settings panel.
         */
        passMouseWheelToParent(configScrollPane);
        configScrollPane.setVisible(false);
        add(configScrollPane, "gaptop 6, growx, wrap");
        /* Last item of the solver's settings: switch for the custom limits, only shown for external solvers. */
        customLimitsCheckBox = new JCheckBox(_GUI.T.CaptchaSolverLimits_enable());
        customLimitsCheckBox.setToolTipText(_GUI.T.CaptchaSolverLimits_enable_tooltip());
        customLimitsCheckBox.setOpaque(false);
        customLimitsCheckBox.setVisible(false);
        customLimitsCheckBox.addActionListener(new ActionListener() {
            @Override
            public void actionPerformed(final ActionEvent e) {
                onCustomLimitsToggled();
            }
        });
        add(customLimitsCheckBox, "gaptop 6, wrap");
        /* The limits table below the switch, only shown while the switch is on. */
        customLimitsContainer = new MigPanel("ins 0", "[grow,fill]", "[]");
        SwingUtils.setOpaque(customLimitsContainer, false);
        customLimitsContainer.setVisible(false);
        add(customLimitsContainer, "gaptop 6, growx, wrap");
        /* Resets all settings of the selected solver (similar to the reset button of the plugin settings). */
        resetButton = new SettingsButton(new AppAction() {
            {
                setIconKey(IconKey.ICON_RESET);
                setName(_GUI.T.lit_reset());
                setTooltipText(_GUI.T.SolverOrderContainer_reset_tooltip());
            }

            @Override
            public void actionPerformed(final ActionEvent e) {
                resetSelectedSolver();
            }
        });
        resetButton.setVisible(false);
        add(resetButton, "gaptop 12, alignx right");
        selectionListener = new SolverOrderTable.SelectionListener() {
            @Override
            public void onSolverSelected(SolverService solver) {
                selectedSolver = solver;
                updateTimingButton();
                /*
                 * Details and settings are only shown for usable solvers (enabled and ready). The selection itself is kept for the others,
                 * though.
                 */
                final boolean show = solver != null && solver.isUsable();
                detailsShown = show;
                if (!show) {
                    detailLabel.setVisible(false);
                    descriptionLabel.setVisible(false);
                    displayModePanel.setVisible(false);
                    limitsPanel.setVisible(false);
                    settingsLabel.setVisible(false);
                    detailScrollPane.setVisible(false);
                    detailTable = null;
                    configScrollPane.setViewportView(null);
                    configPanel = null;
                    configScrollPane.setVisible(false);
                    updateCustomLimits(null);
                } else {
                    // Header label, prefixed with the selected solver's icon
                    detailLabel.setIcon(solver.getIcon(18));
                    detailLabel.setText(solver.getName() + ": Supported captcha types overview and settings");
                    detailLabel.setVisible(true);
                    /*
                     * Description above the table (no icon; the icon is shown on the header above): the solver's own description plus a
                     * hint that unchecking a captcha type disables it globally for this solver. Always shown when a solver is selected.
                     */
                    final StringBuilder description = new StringBuilder("<html>");
                    final String descriptionText = solver.getDescription();
                    if (descriptionText != null && descriptionText.length() > 0) {
                        description.append(descriptionText).append("<br>");
                    }
                    description.append("Unchecking a captcha type will disable it globally for this solver.");
                    description.append("</html>");
                    descriptionLabel.setText(description.toString());
                    descriptionLabel.setVisible(true);
                    /* Settings header below the table names the selected solver, e.g. "9kw.eu Settings". */
                    settingsLabel.setText(solver.getName() + " Settings");
                    settingsLabel.setVisible(true);
                    displayModePanel.setVisible(true);
                    buildDetailTable(solver);
                    /*
                     * Server-side limits info line: only meaningful for plugin-based (account) solvers, which are the only ones that
                     * implement getServerSideMaxSimultaneousCaptchaThreadsLimit()/getServerSideMaxPollingTimeoutMillis().
                     */
                    if (solver instanceof PluginForCaptchaSolverSolverService) {
                        final PluginForCaptchaSolverSolverService pluginSolver = (PluginForCaptchaSolverSolverService) solver;
                        final int maxThreads = pluginSolver.getServerSideMaxSimultaneousCaptchaThreadsLimit();
                        final long maxPollingMillis = pluginSolver.getServerSideMaxPollingTimeoutMillis();
                        final String maxThreadsText = maxThreads == Integer.MAX_VALUE ? "~" : String.valueOf(maxThreads);
                        final String maxPollingText = maxPollingMillis == Long.MAX_VALUE ? "~" : String.valueOf(maxPollingMillis / 1000L);
                        final long minPollingIntervalMillis = pluginSolver.getServerSideMinPollingIntervalMillis();
                        final String minPollingIntervalText = minPollingIntervalMillis <= 0 ? "~" : (minPollingIntervalMillis % 1000 == 0 ? String.valueOf(minPollingIntervalMillis / 1000) : String.valueOf(minPollingIntervalMillis / 1000.0d));
                        limitsPanel.removeAll();
                        final JLabel limitsHeader = new JLabel("Other Features & Limits");
                        limitsHeader.setFont(limitsHeader.getFont().deriveFont(Font.BOLD));
                        limitsPanel.add(limitsHeader, "gapbottom 2");
                        final Icon clockIcon = NewTheme.I().getIcon(IconKey.ICON_WAIT, 16);
                        limitsPanel.add(new JLabel("Max concurrent captcha threads per account: " + maxThreadsText, NewTheme.I().getIcon(IconKey.ICON_PARALELL, 16), JLabel.LEADING));
                        limitsPanel.add(new JLabel("Server side max polling time: " + maxPollingText + (maxPollingMillis == Long.MAX_VALUE ? "" : "s"), clockIcon, JLabel.LEADING));
                        limitsPanel.add(new JLabel("Server side min polling interval: " + minPollingIntervalText + (minPollingIntervalMillis <= 0 ? "" : "s"), clockIcon, JLabel.LEADING));
                        final Set<SolverFeature> feedbackTypes = pluginSolver.getSolverFeatures();
                        for (final SolverFeature type : SolverFeature.values()) {
                            final boolean supported = feedbackTypes != null && feedbackTypes.contains(type);
                            limitsPanel.add(new JLabel(type.getLabel(), NewTheme.I().getIcon(supported ? IconKey.ICON_TRUE : IconKey.ICON_FALSE, 16), JLabel.LEADING));
                        }
                        limitsPanel.revalidate();
                        limitsPanel.setVisible(true);
                    } else {
                        limitsPanel.setVisible(false);
                    }
                    /* Show the selected solver's config below the table (plugin config if available, else the local solver's config). */
                    /* Built generically from the solver's V3 config interface, just like plugin config panels. */
                    final PluginConfigPanelNG configComponent = new PluginConfigPanelNG() {
                        @Override
                        public void updateContents() {
                        }

                        @Override
                        public void save() {
                        }
                    };
                    configComponent.build(solver.getConfigV3());
                    configPanel = configComponent;
                    /* Width tracking wrapper: long setting descriptions wrap instead of pushing the input fields out of the visible area. */
                    final WidthTrackingPanel configWrapper = new WidthTrackingPanel("ins 0", "[grow,fill]", "[]");
                    configWrapper.add(configComponent, "growx, wmin 10");
                    if (solver instanceof BrowserSolverService) {
                        /* The browser command line has no generic editor (hidden config entry), so offer the same dialog as the table does. */
                        final BrowserSolverService browserSolver = (BrowserSolverService) solver;
                        final JButton chooseBrowser = new JButton(_GUI.T.SolverOrderContainer_chooseBrowser(), new AbstractIcon(IconKey.ICON_BROWSE, 16));
                        chooseBrowser.addActionListener(new ActionListener() {
                            @Override
                            public void actionPerformed(final ActionEvent e) {
                                solverOrder.showSelectBrowserDialog(browserSolver);
                            }
                        });
                        configWrapper.add(chooseBrowser, "newline, gaptop 5, growx 0, alignx left");
                    }
                    configScrollPane.setViewportView(configWrapper);
                    configScrollPane.setVisible(true);
                    updateCustomLimits(solver);
                }
                resetButton.setVisible(show);
                observeConfig(solver);
                refreshLayout();
                /* Second pass: texts which got wrapped by the first layout pass have a different height now. */
                SwingUtilities.invokeLater(new Runnable() {
                    @Override
                    public void run() {
                        refreshLayout();
                    }
                });
            }
        };
        urlOrder.setSelectionListener(selectionListener);
        /* Weak listeners: the listeners are fields, so they live as long as this container. */
        AccountController.getInstance().getEventSender().addListener(accountListener, true);
        MyJDownloaderController.getInstance().getEventSender().addListener(myJDListener, true);
        CFG_GENERAL.USE_AVAILABLE_CAPTCHA_SOLVER_ACCOUNTS.getEventSender().addListener(accountsSettingListener, true);
    }

    /**
     * Called when a setting of the selected solver or something its ready state depends on (accounts, MyJDownloader connection) changed:
     * if the solver became usable or unusable, its details and settings are shown or hidden accordingly.
     */
    private void onSelectedSolverConfigChanged() {
        new EDTRunner() {
            @Override
            protected void runInEDT() {
                final SolverService solver = selectedSolver;
                if (solver != null && solver.isUsable() != detailsShown) {
                    selectionListener.onSolverSelected(solver);
                }
            }
        };
    }

    /**
     * Makes the reset button follow the state of the given solver's config: it is only enabled while at least one setting differs from its
     * default. Listens to all keys of the solver's config (and stops listening to the ones of the previously selected solver).
     */
    @SuppressWarnings({ "rawtypes", "unchecked" })
    private void observeConfig(final SolverService solver) {
        for (final KeyHandler key : observedKeys) {
            key.getEventSender().removeListener(defaultStateListener);
        }
        observedKeys.clear();
        if (solver != null) {
            for (final KeyHandler key : solver.getConfigV3()._getStorageHandler().getKeyHandler()) {
                /* Weak listener: defaultStateListener is a field, so it stays alive as long as this container. */
                key.getEventSender().addListener(defaultStateListener, true);
                observedKeys.add(key);
            }
        }
        updateResetButtonState();
    }

    /** Enables the reset button only if the selected solver has at least one setting which differs from its default. */
    private void updateResetButtonState() {
        new EDTRunner() {
            @Override
            protected void runInEDT() {
                final SolverService solver = selectedSolver;
                resetButton.setEnabled(solver != null && !isAllDefault(solver.getConfigV3()));
            }
        };
    }

    /** True if every key of the given config has its default value. An empty collection/map counts as the same as no value. */
    @SuppressWarnings({ "rawtypes" })
    private static boolean isAllDefault(final ConfigInterface cfg) {
        for (final KeyHandler key : cfg._getStorageHandler().getKeyHandler()) {
            final Object value = emptyToNull(key.getValue());
            final Object defaultValue = emptyToNull(key.getDefaultValue());
            if (value == null ? defaultValue != null : !value.equals(defaultValue)) {
                return false;
            }
        }
        return true;
    }

    private static Object emptyToNull(final Object value) {
        if (value instanceof Collection && ((Collection<?>) value).isEmpty()) {
            return null;
        } else if (value instanceof Map && ((Map<?, ?>) value).isEmpty()) {
            return null;
        }
        return value;
    }

    /**
     * Resets all settings of the selected solver to their defaults (all keys of its config, e.g. enabled state, disabled captcha types,
     * wait times and custom limits) after the user confirmed it, and rebuilds the solver's section so it shows the defaults.
     */
    private void resetSelectedSolver() {
        final SolverService solver = selectedSolver;
        if (solver == null || configPanel == null) {
            return;
        }
        if (!UIOManager.I().showConfirmDialog(0, _GUI.T.lit_are_you_sure(), _GUI.T.SolverOrderContainer_reset_are_you_sure(solver.getName()), new AbstractIcon(IconKey.ICON_QUESTION, 32), _GUI.T.lit_yes(), null)) {
            return;
        }
        configPanel.reset();
        /* Rebuild everything which depends on the config (captcha types table, config panel, custom limits). */
        selectionListener.onSolverSelected(solver);
    }

    /**
     * Builds the captcha types table of the given solver for the current display mode (see {@link #showOnlySupportedCaptchaTypes}) and
     * shows it, sized to fit.
     */
    private void buildDetailTable(final SolverService solver) {
        // Build detail table from a no-account builder
        final CaptchaSolverCaptchaTypesSettingsPanelBuilder builder = new CaptchaSolverCaptchaTypesSettingsPanelBuilder(new SolverServiceCaptchaTypeAccessor(solver), showOnlySupportedCaptchaTypes);
        detailTable = builder.getCaptchaTypesTable();
        /* Size the scroll pane to fit header plus all rows so every row is shown without a scrollbar. */
        final int fullHeight = detailTableFullHeight();
        final Dimension fullSize = new Dimension(detailTable.getPreferredSize().width, fullHeight);
        detailTable.setPreferredScrollableViewportSize(new Dimension(detailTable.getPreferredSize().width, detailTable.getPreferredSize().height));
        detailScrollPane.setViewportView(detailTable);
        detailScrollPane.setPreferredSize(fullSize);
        detailScrollPane.setMinimumSize(fullSize);
        detailScrollPane.setVisible(true);
    }

    /**
     * Switches the display mode of the captcha types table. The mode is global: it stays the same when another solver gets selected. The
     * table of the currently selected solver (if any) is rebuilt, since its row count and with it the height reserved in
     * {@link #getConstraints()} change.
     */
    private void setShowOnlySupportedCaptchaTypes(final boolean showOnlySupported) {
        if (this.showOnlySupportedCaptchaTypes == showOnlySupported) {
            return;
        }
        this.showOnlySupportedCaptchaTypes = showOnlySupported;
        if (selectedSolver != null) {
            buildDetailTable(selectedSolver);
            refreshLayout();
        }
    }

    /**
     * The timing button is only usable for usable solvers (see {@link SolverService#isUsable()}): If a solver is selected, it has to be
     * usable, without a selection at least one solver has to be.
     */
    private void updateTimingButton() {
        updateStatisticsButton();
        final SolverService selected = selectedSolver;
        if (selected != null) {
            timingButton.setEnabled(selected.isUsable());
            return;
        }
        boolean usable = false;
        for (final SolverService service : ChallengeResponseController.getInstance().getOrderedServices()) {
            if (service.isUsable()) {
                usable = true;
                break;
            }
        }
        timingButton.setEnabled(usable);
    }

    /**
     * The statistics button needs a selected solver which was used in this session (see {@link CaptchaSolverStatistics#hasStatistics(String)}),
     * otherwise it is greyed out. The state is read when the selection or the solver table changes and when the panel is shown.
     */
    private void updateStatisticsButton() {
        final SolverService selected = selectedSolver;
        statisticsButton.setEnabled(selected != null && CaptchaSolverStatistics.getInstance().hasStatistics(selected.getID()));
    }

    @Override
    public void addNotify() {
        super.addNotify();
        updateStatisticsButton();
    }

    private void refreshLayout() {
        revalidate();
        repaint();
        if (getParent() != null) {
            getParent().revalidate();
            getParent().repaint();
        }
    }

    /**
     * Shows the "Enable custom limits" switch for the given solver (reflecting its stored state) and, if the switch is on, the table with
     * its limits. External (plugin based) solvers are the only ones with custom limits, for every other solver (or none) both are hidden.
     */
    private void updateCustomLimits(final SolverService solver) {
        if (!(solver instanceof PluginForCaptchaSolverSolverService)) {
            customLimitsCheckBox.setVisible(false);
            showCustomLimitsTable(null);
            return;
        }
        final CaptchaSolverPluginConfig cfg = ((PluginForCaptchaSolverSolverService) solver).getPluginConfig();
        customLimitsCheckBox.setSelected(cfg.isCustomLimitsEnabled());
        customLimitsCheckBox.setVisible(true);
        showCustomLimitsTable(cfg.isCustomLimitsEnabled() ? cfg : null);
    }

    /** Fills the limits container with the limits table of the given config, or hides it if the config is null. */
    private void showCustomLimitsTable(final CaptchaSolverPluginConfig cfg) {
        customLimitsContainer.removeAll();
        if (cfg != null) {
            customLimitsContainer.add(new CaptchaSolverLimitsPanel(cfg, new Runnable() {
                @Override
                public void run() {
                    refreshLayout();
                }
            }), "growx");
        }
        customLimitsContainer.setVisible(cfg != null);
    }

    /** The user toggled "Enable custom limits" for the selected solver. */
    private void onCustomLimitsToggled() {
        if (!(selectedSolver instanceof PluginForCaptchaSolverSolverService)) {
            return;
        }
        final CaptchaSolverPluginConfig cfg = ((PluginForCaptchaSolverSolverService) selectedSolver).getPluginConfig();
        final boolean enabled = customLimitsCheckBox.isSelected();
        if (enabled && cfg.getLimitRules() == null) {
            /* First time the limits get enabled: offer the (disabled) example rules. An existing empty list means "deliberately cleared". */
            cfg.setLimitRules(CaptchaSolverLimitRule.createExampleRules());
        }
        cfg.setCustomLimitsEnabled(enabled);
        showCustomLimitsTable(enabled ? cfg : null);
        refreshLayout();
    }

    /** See {@link BasicJDTable#passMouseWheelToParent(JScrollPane)}. */
    static void passMouseWheelToParent(final JScrollPane scrollPane) {
        BasicJDTable.passMouseWheelToParent(scrollPane);
    }

    /** See {@link BasicJDTable#getFullDisplayHeight()}. */
    static int tableFullHeight(final BasicJDTable<?> table) {
        if (table == null) {
            return 0;
        }
        return table.getFullDisplayHeight();
    }

    private int detailTableFullHeight() {
        return tableFullHeight(detailTable);
    }

    /*
     * The total height is summed from the exact preferred heights of the visible components plus the explicit gaptop gaps used in the
     * layout (the layout sets gapy 0, so there are no implicit inter-row gaps to account for). This keeps the reserved height exact: the
     * tables are shown in full (no clipping) and there is no leftover space that would make the surrounding panel scrollable.
     */
    @Override
    public String getConstraints() {
        /* The timing button below the table has a gaptop of 6. */
        int height = tableFullHeight(solverOrder) + 6 + timingButton.getPreferredSize().height;
        if (detailScrollPane.isVisible() && detailTable != null) {
            /* gaptop 15 above the header label. */
            height += 15 + detailLabel.getPreferredSize().height;
            if (descriptionLabel.isVisible()) {
                height += descriptionLabel.getPreferredSize().height;
            }
            if (displayModePanel.isVisible()) {
                /* gaptop 6 above the "Captcha types to display" switch. */
                height += 6 + displayModePanel.getPreferredSize().height;
            }
            /* gaptop 6 above the captcha-types table. */
            height += 6 + detailTableFullHeight();
            if (limitsPanel.isVisible()) {
                /* gaptop 6 above the limits info line. */
                height += 6 + limitsPanel.getPreferredSize().height;
            }
            if (settingsLabel.isVisible()) {
                /* gaptop 12 above the "Settings" header. */
                height += 12 + settingsLabel.getPreferredSize().height;
            }
        }
        if (configScrollPane.isVisible() && configScrollPane.getViewport() != null && configScrollPane.getViewport().getView() != null) {
            /* gaptop 6 above the config panel. */
            height += 6 + configScrollPane.getViewport().getView().getPreferredSize().height;
        }
        if (customLimitsCheckBox.isVisible()) {
            /* gaptop 6 above the "Enable custom limits" switch. */
            height += 6 + customLimitsCheckBox.getPreferredSize().height;
        }
        if (customLimitsContainer.isVisible()) {
            /* gaptop 6 above the custom limits table. */
            height += 6 + customLimitsContainer.getPreferredSize().height;
        }
        if (resetButton.isVisible()) {
            /* gaptop 12 above the reset button. */
            height += 12 + resetButton.getPreferredSize().height;
        }
        return "height " + height + "!, wmin 10";
    }

    @Override
    public boolean isMultiline() {
        return true;
    }
}