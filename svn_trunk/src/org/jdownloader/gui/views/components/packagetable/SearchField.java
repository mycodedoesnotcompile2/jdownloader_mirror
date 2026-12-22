package org.jdownloader.gui.views.components.packagetable;

import java.awt.AlphaComposite;
import java.awt.Color;
import java.awt.Composite;
import java.awt.Cursor;
import java.awt.Dimension;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.Image;
import java.awt.Insets;
import java.awt.event.ActionEvent;
import java.awt.event.FocusEvent;
import java.awt.event.MouseEvent;
import java.awt.event.MouseListener;
import java.awt.event.MouseMotionListener;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;
import java.util.regex.Pattern;
import java.util.regex.PatternSyntaxException;

import javax.swing.BorderFactory;
import javax.swing.JButton;
import javax.swing.JLabel;
import javax.swing.JPopupMenu;
import javax.swing.JRootPane;
import javax.swing.SwingUtilities;
import javax.swing.border.Border;
import javax.swing.plaf.ButtonUI;
import javax.swing.plaf.synth.SynthButtonUI;
import javax.swing.plaf.synth.SynthContext;
import javax.swing.plaf.synth.SynthLookAndFeel;
import javax.swing.plaf.synth.SynthPainter;

import org.appwork.scheduler.DelayedRunnable;
import org.appwork.storage.config.JsonConfig;
import org.appwork.utils.Application;
import org.appwork.utils.DebugMode;
import org.appwork.utils.NullsafeAtomicReference;
import org.appwork.utils.StringUtils;
import org.jdownloader.actions.AppAction;
import org.jdownloader.controlling.filter.LinkgrabberFilterRuleWrapper;
import org.jdownloader.controlling.filter.RuleWrapper;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.packagehistorycontroller.AbstractSearchHistoryManager;
import org.jdownloader.gui.packagehistorycontroller.SearchHistoryManager;
import org.jdownloader.gui.views.components.HistorySearchField;
import org.jdownloader.gui.views.components.SearchCatInterface;
import org.jdownloader.images.AbstractIcon;
import org.jdownloader.images.NewTheme;
import org.jdownloader.settings.GeneralSettings;
import org.jdownloader.updatev2.gui.LAFOptions;

import jd.controlling.packagecontroller.AbstractPackageChildrenNode;
import jd.controlling.packagecontroller.AbstractPackageNode;

public class SearchField<SearchCat extends SearchCatInterface, PackageType extends AbstractPackageNode<ChildType, PackageType>, ChildType extends AbstractPackageChildrenNode<PackageType>> extends HistorySearchField implements MouseMotionListener, MouseListener {
    /**
     *
     */
    private static final long                                                                  serialVersionUID        = -8079363840549073686L;
    private static final int                                                                   SIZE                    = 20;
    private Image                                                                              img;
    /* Small search icon at the left of the text area (next to the category button), like in the search field of the advanced settings */
    private final AbstractIcon                                                                 searchIcon              = new AbstractIcon(IconKey.ICON_SEARCH, 16);
    /* Horizontal space reserved in front of the text for searchIcon */
    private static final int                                                                   SEARCH_ICON_SPACE       = 20;
    private DelayedRunnable                                                                    delayedFilter;
    private PackageControllerTable<PackageType, ChildType>                                     table2Filter;
    private volatile JLabel                                                                    label;
    private int                                                                                labelWidth;
    private Color                                                                              bgColor;
    private volatile SearchCat[]                                                               searchCategories;
    private Image                                                                              popIcon;
    private int                                                                                iconGap                 = 38;
    private Border                                                                             orgBorder;
    private NullsafeAtomicReference<PackageControllerTableModelFilter<PackageType, ChildType>> appliedFilter           = new NullsafeAtomicReference<PackageControllerTableModelFilter<PackageType, ChildType>>(null);
    private AppAction                                                                          focusAction;
    private JButton                                                                            button;
    private boolean                                                                            synthButtonUIAccessable = Application.getJavaVersion() >= Application.JAVA17;

    public boolean isEmpty() {
        return appliedFilter.get() == null;
    }

    public SearchField(final PackageControllerTable<PackageType, ChildType> table2Filter, SearchCat defCategory) {
        super();
        button = new JButton();
        this.table2Filter = table2Filter;
        img = NewTheme.I().getImage(IconKey.ICON_SEARCH, SIZE);
        LAFOptions lafo = LAFOptions.getInstance();
        bgColor = (lafo.getColorForPanelHeaderBackground());
        setCursor(Cursor.getPredefinedCursor(Cursor.DEFAULT_CURSOR));
        popIcon = NewTheme.I().getImage(IconKey.ICON_POPUPSMALL, -1);
        delayedFilter = new DelayedRunnable(150l, 2000l) {
            @Override
            public String getID() {
                return "SearchField" + table2Filter.getModel().getModelID();
            }

            @Override
            public void delayedrun() {
                updateFilter();
            }
        };
        orgBorder = getBorder();
        /* No space at the right end: HistorySearchField reserves the space for the clear button via getInsets */
        setBorder(BorderFactory.createCompoundBorder(orgBorder, BorderFactory.createEmptyBorder(0, 28, 0, 0)));
        addMouseMotionListener(this);
        addMouseListener(this);
        // setSelectedCategory(defCategory);,
        focusAction = new AppAction() {
            @Override
            public void actionPerformed(ActionEvent e) {
                requestFocus();
                selectAll();
            }
        };
    }

    public AppAction getFocusAction() {
        return focusAction;
    }

    public Image getPopIcon() {
        return popIcon;
    }

    public void setPopIcon(Image popIcon) {
        this.popIcon = popIcon;
    }

    @Override
    protected void onSearchTextChanged() {
        delayedFilter.run();
    }

    @Override
    protected AbstractSearchHistoryManager getSearchHistoryManager() {
        return SearchHistoryManager.getInstance();
    }

    /* The search fields of the download and linkgrabber tab are always at the very bottom of the JD window -> popup opens upwards */
    @Override
    protected boolean isHistoryPopupUpwards() {
        return true;
    }

    protected final boolean isSynthButtonUIAvailable(ButtonUI buttonUI) {
        if (synthButtonUIAccessable) {
            return buttonUI instanceof SynthButtonUI;
        } else {
            return false;
        }
    }

    private Method synthLookAndFeelUpdateMethod = null;

    protected void paintComponent(Graphics g) {
        Graphics2D g2 = (Graphics2D) g;
        Composite comp = g2.getComposite();
        super.paintComponent(g);
        if (label != null) {
            if (isSynthButtonUIAvailable(button.getUI())) {
                try {
                    g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, 0.3f));
                    button.setOpaque(false);
                    button.setBackground(null);
                    button.setSize(labelWidth + 5 + iconGap + 8 - 1, getHeight());
                    SynthContext context = ((SynthButtonUI) button.getUI()).getContext(button);
                    if (synthLookAndFeelUpdateMethod == null) {
                        synthLookAndFeelUpdateMethod = SynthLookAndFeel.class.getDeclaredMethod("update", new Class[] { SynthContext.class, Graphics.class });
                        synthLookAndFeelUpdateMethod.setAccessible(true);
                    }
                    synthLookAndFeelUpdateMethod.invoke(null, new Object[] { context, g2 });
                    SynthPainter painter = context.getStyle().getPainter(context);
                    g2.setClip(0, 0, labelWidth + 5 + iconGap + 8 + 1, getHeight());
                    painter.paintButtonBackground(context, g2, 0, 0, labelWidth + 5 + iconGap + 8 - 1 + 4, getHeight());
                    g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, 0.4f));
                    g2.setClip(null);
                    g2.setColor(getBackground().darker().darker());
                    g2.drawLine(labelWidth + 5 + iconGap + 8, 1, labelWidth + iconGap + 5 + 8, getHeight() - 2);
                } catch (Throwable e) {
                    e.printStackTrace();
                    synthButtonUIAccessable = false;
                } finally {
                    g2.setComposite(comp);
                }
            } else {
                g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, 0.5f));
                g2.setColor(bgColor);
                g2.fillRect(1, 1, labelWidth + 5 + iconGap + 8 - 1, getHeight() - 1);
                g2.setColor(getBackground().darker());
                g2.drawLine(labelWidth + 5 + iconGap + 8, 1, labelWidth + iconGap + 5 + 8, getHeight() - 1);
                g2.setComposite(comp);
            }
            final SearchCat cat = getSelectedCategory();
            if (cat != null) {
                cat.getIcon().paintIcon(this, g2, iconGap - 24, 3);
            }
            g2.translate(iconGap + 1, 0);
            label.getUI().paint(g2, label);
            g2.drawImage(popIcon, labelWidth + 3, (getHeight() - popIcon.getHeight(null)) / 2, null);
            // label.paintComponents(g2);
            g2.translate(-iconGap - 1, 0);
            /* Search icon right of the separator line of the category button, slightly transparent like in the advanced settings */
            g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, 0.6f));
            searchIcon.paintIcon(this, g2, labelWidth + 5 + iconGap + 8 + 3, (getHeight() - searchIcon.getIconHeight()) / 2);
            g2.setComposite(comp);
        } else {
            if (isSynthButtonUIAvailable(button.getUI())) {
                try {
                    g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, 0.3f));
                    button.setOpaque(false);
                    button.setBackground(null);
                    button.setSize(labelWidth + 5 + iconGap + 8 - 1, getHeight());
                    SynthContext context = ((SynthButtonUI) button.getUI()).getContext(button);
                    if (synthLookAndFeelUpdateMethod == null) {
                        synthLookAndFeelUpdateMethod = SynthLookAndFeel.class.getDeclaredMethod("update", new Class[] { SynthContext.class, Graphics.class });
                        synthLookAndFeelUpdateMethod.setAccessible(true);
                    }
                    synthLookAndFeelUpdateMethod.invoke(null, new Object[] { context, g2 });
                    SynthPainter painter = context.getStyle().getPainter(context);
                    g2.setClip(0, 0, 26, getHeight());
                    painter.paintButtonBackground(context, g2, 0, 0, 26 + 3, getHeight());
                    g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, 0.4f));
                    g2.setClip(null);
                    g2.setColor(getBackground().darker().darker());
                    g2.drawLine(26, 1, 26, getHeight() - 1);
                } catch (Throwable e) {
                    e.printStackTrace();
                    synthButtonUIAccessable = false;
                } finally {
                    g2.setComposite(comp);
                }
            } else {
                g2.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, 0.5f));
                g2.setColor(bgColor);
                g2.fillRect(0, 0, 26, getHeight());
                g2.setColor(getBackground().darker());
                g2.drawLine(26, 1, 26, getHeight() - 1);
                g2.setComposite(comp);
            }
            g2.drawImage(img, 3, 3, 3 + SIZE, 3 + SIZE, 0, 0, SIZE, SIZE, null);
        }
        /* The clear button (X) at the right end is drawn by HistorySearchField */
        // g2.dispose();
    }

    protected final boolean isMatching(List<Pattern> pattern, String string) {
        if (string != null) {
            for (final Pattern filterPattern : pattern) {
                if (filterPattern.matcher(string).find()) {
                    return true;
                }
            }
        }
        return false;
    }

    private final static String REGEX_FILTER = "regex:";
    /* True if the entered filter text is not a valid regular expression. The text is then shown in red. */
    private volatile boolean    invalidFilterPattern = false;

    private void setInvalidFilterPattern(final boolean invalid) {
        if (invalidFilterPattern != invalid) {
            invalidFilterPattern = invalid;
            repaint();
        }
    }

    /*
     * ExtTextField resets the foreground color on focus changes, therefore the color is overridden here instead of being set.
     */
    @Override
    public Color getForeground() {
        if (invalidFilterPattern) {
            return Color.RED;
        }
        return super.getForeground();
    }

    private void updateFilter() {
        String filterRegex = getFilterText();
        final boolean enabled = filterRegex != null && filterRegex.length() > 0;
        PackageControllerTableModelFilter<PackageType, ChildType> newFilter = null;
        if (enabled) {
            final List<Pattern> list = new ArrayList<Pattern>();
            try {
                setInvalidFilterPattern(false);
                if (JsonConfig.create(GeneralSettings.class).isFilterRegex() || filterRegex.startsWith(REGEX_FILTER)) {
                    if (filterRegex.startsWith(REGEX_FILTER)) {
                        filterRegex = filterRegex.substring(REGEX_FILTER.length());
                    }
                    list.add(LinkgrabberFilterRuleWrapper.createPattern(filterRegex, true, null));
                } else {
                    final String[] filters = filterRegex.split("\\|");
                    for (String filter : filters) {
                        list.add(LinkgrabberFilterRuleWrapper.createPattern(filter, false, RuleWrapper.AUTO_PATTERN_MODE.WILDCARD));
                    }
                }
                newFilter = getFilter(list, getSelectedCategory());
            } catch (final PatternSyntaxException e) {
                /* Invalid regular expression: no filter is applied, show the text in red */
                setInvalidFilterPattern(true);
            } catch (final Throwable e) {
                if (DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
                    e.printStackTrace();
                }
            }
        } else {
            setInvalidFilterPattern(false);
        }
        final PackageControllerTableModelFilter<PackageType, ChildType> oldFilter = appliedFilter.getAndSet(newFilter);
        if (oldFilter != null) {
            table2Filter.getModel().removeFilter(oldFilter);
        }
        if (newFilter != null) {
            table2Filter.getModel().addFilter(newFilter);
        }
        /*
         * Selection and scroll position from before the search are restored when the search ends, unless the user changed the selection
         * while searching (see UnfilteredTableState). Has to be reported before recreateModel: the table still shows the old rows until
         * then. Changing the search text while searching, or switching the category, is no start or end.
         */
        table2Filter.getUnfilteredState().setFilterActive(this, enabled);
        table2Filter.getModel().recreateModel(true);
    }

    protected PackageControllerTableModelFilter<PackageType, ChildType> getFilter(List<Pattern> pattern, SearchCat searchCat) {
        return null;
    }

    public void mouseDragged(MouseEvent e) {
    }

    public void mouseMoved(MouseEvent e) {
        updateCursor(e);
    }

    private void updateCursor(MouseEvent e) {
        if (!hasFocus()) {
            return;
        }
        if (label != null && e.getX() < labelWidth + 5 + iconGap + 8) {
            setCursor(Cursor.getPredefinedCursor(Cursor.DEFAULT_CURSOR));
            setCaretColor(getBackground());
            focusLost(null);
        } else if (isOverClearButton(e)) {
            /* Clear button of HistorySearchField: Keep its hand cursor, hide the caret like over the category label */
            setCursor(Cursor.getPredefinedCursor(Cursor.HAND_CURSOR));
            setCaretColor(getBackground());
            focusLost(null);
        } else {
            setCursor(Cursor.getPredefinedCursor(Cursor.TEXT_CURSOR));
            setCaretColor(null);
            focusGained(null);
        }
    }

    public void focusGained(final FocusEvent arg0) {
        if (arg0 != null && arg0.getOppositeComponent() instanceof JRootPane) {
            return;
        }
        super.focusGained(arg0);
    }

    public void mouseClicked(MouseEvent e) {
        if (e.isConsumed()) {
            /* Click on the clear button, already handled by HistorySearchField. The field is empty now, so it must not open the history. */
            return;
        } else if (label != null && e.getX() < labelWidth + 5 + iconGap + 8) {
            onCategoryPopup();
        } else if (StringUtils.isEmpty(getText()) && SwingUtilities.isLeftMouseButton(e)) {
            updateHistoryPopup(true);
        }
    }

    private void onCategoryPopup() {
        JPopupMenu popup = new JPopupMenu();
        final SearchCat selectedCat = getSelectedCategory();
        for (final SearchCat sc : searchCategories) {
            popup.add(new AppAction() {
                private final SearchCat category = sc;
                {
                    setName(sc.getLabel());
                    setSmallIcon(sc.getIcon());
                }

                public void actionPerformed(ActionEvent e) {
                    if (category != selectedCat) {
                        setSelectedCategory(category);
                        focusLost(null);
                        if (StringUtils.isNotEmpty(getText())) {
                            /* Select the existing text so the user can simply type a new search term over it */
                            requestFocusInWindow();
                            selectAll();
                        }
                    }
                }
            });
        }
        Insets insets = LAFOptions.getInstance().getExtension().customizePopupBorderInsets();
        Dimension pref = popup.getPreferredSize();
        // pref.width = positionComp.getWidth() + ((Component)
        // e.getSource()).getWidth() + insets[1] + insets[3];
        popup.setPreferredSize(new Dimension(labelWidth + 5 + iconGap + 8 + insets.left + insets.left + insets.right, (int) pref.getHeight()));
        popup.show(this, -insets.left, -popup.getPreferredSize().height + insets.bottom);
    }

    public void mousePressed(MouseEvent e) {
    }

    public void mouseReleased(MouseEvent e) {
    }

    public void mouseEntered(MouseEvent e) {
        updateCursor(e);
    }

    public void mouseExited(MouseEvent e) {
    }

    protected final AtomicReference<SearchCat> selectedCategory = new AtomicReference<SearchCat>(null);

    public SearchCat getSelectedCategory() {
        return selectedCategory.get();
    }

    public void setSelectedCategory(SearchCat selectedCategory) {
        if (selectedCategory == null) {
            org.appwork.utils.logging2.extmanager.LoggerFactory.getDefaultLogger().log(new NullPointerException("selectedCategory null"));
        }
        final SearchCat old = this.selectedCategory.getAndSet(selectedCategory);
        if (old != selectedCategory) {
            onChanged();
        }
        if (label != null) {
            label.setText(selectedCategory.getLabel());
            setHelpText(selectedCategory.getHelpText());
        }
    }

    public void setCategories(SearchCat[] searchCategories) {
        this.searchCategories = searchCategories;
        label = new JLabel() {
            public boolean isShowing() {
                return true;
            }

            public boolean isVisible() {
                return true;
            }
        };
        final SearchCat preSel = getSelectedCategory();
        boolean found = false;
        for (SearchCat sc : searchCategories) {
            if (sc == preSel) {
                found = true;
            }
            label.setText(sc.getLabel());
            labelWidth = Math.max(label.getPreferredSize().width, labelWidth);
        }
        if (!found) {
            final SearchCat old = this.selectedCategory.getAndSet(searchCategories[0]);
            if (old != searchCategories[0]) {
                onChanged();
            }
        }
        label.setSize(labelWidth, 24);
        // label.setEnabled(false);
        /* Left: category button plus the space for the search icon in front of the text */
        setBorder(BorderFactory.createCompoundBorder(orgBorder, BorderFactory.createEmptyBorder(0, labelWidth + 14 + iconGap + SEARCH_ICON_SPACE, 0, 0)));
        final SearchCat sel = getSelectedCategory();
        label.setText(sel.getLabel());
        setHelpText(sel.getHelpText());
    }
}
