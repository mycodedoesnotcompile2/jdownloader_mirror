package jd.gui.swing.jdgui.views.settings.panels.anticaptcha;

import java.awt.event.ActionEvent;
import java.awt.event.KeyEvent;
import java.awt.event.MouseEvent;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;

import javax.swing.DefaultComboBoxModel;
import javax.swing.SwingUtilities;

import java.awt.Component;

import javax.swing.Icon;
import javax.swing.JComponent;
import javax.swing.JMenuItem;
import javax.swing.JPopupMenu;
import javax.swing.JTable;
import javax.swing.table.JTableHeader;

import org.appwork.swing.exttable.ExtColumn;
import org.appwork.swing.exttable.ExtTableHeaderRenderer;
import org.appwork.swing.exttable.ExtTableModel;
import org.appwork.swing.exttable.columns.ExtCheckColumn;
import org.appwork.swing.exttable.columns.ExtComboColumn;
import org.appwork.swing.exttable.columns.ExtTextColumn;
import org.jdownloader.DomainInfo;
import org.jdownloader.actions.AppAction;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.images.NewTheme;

import jd.gui.swing.jdgui.BasicJDTable;
import jd.gui.swing.jdgui.views.settings.components.ToggleEnabledSelectionAction;
import jd.plugins.CaptchaType;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;

/**
 * Domain table of the {@link CaptchaWizardDialog}: one row per (domain, captcha type) with a check box to select it. The rows are sorted by
 * captcha type (then by domain), unless the user chooses another sort column. The table scrolls itself, as the captcha history can contain
 * many domains.
 */
public class CaptchaWizardDomainTable extends BasicJDTable<CaptchaWizardEntry> {
    private static final long serialVersionUID = 1L;

    public CaptchaWizardDomainTable(final Runnable onSelectionChanged) {
        super(new Model(onSelectionChanged));
        setSearchEnabled(true);
        /* Focusable: Without focus the table never receives keyboard shortcuts like Ctrl+A (select all) or Delete. */
        setFocusable(true);
    }

    private Model getWizardModel() {
        return (Model) getModel();
    }

    /** Replaces all rows. */
    public void setEntries(final Collection<CaptchaWizardEntry> entries) {
        getWizardModel().setEntries(entries);
    }

    /** Adds rows (already existing ones are ignored), sorts them in and selects the new rows. */
    public void addEntries(final Collection<CaptchaWizardEntry> entries) {
        final List<CaptchaWizardEntry> added = getWizardModel().addEntries(entries);
        getModel().setSelectedObjects(added);
        if (!added.isEmpty()) {
            final int row = getModel().getRowforObject(added.get(0));
            if (row >= 0) {
                scrollRectToVisible(getCellRect(row, 0, true));
            }
        }
        /* An added entry without captcha type opens its dropdown right away, the user has to choose a type. */
        entryLoop: for (final CaptchaWizardEntry entry : added) {
            if (!entry.hasCaptchaType()) {
                final CaptchaWizardEntry typeless = entry;
                SwingUtilities.invokeLater(new Runnable() {
                    @Override
                    public void run() {
                        getWizardModel().openTypeDropdown(typeless);
                    }
                });
                break entryLoop;
            }
        }
    }

    /** Adds rows (already existing ones are ignored) and sorts them in. The selection and the scroll position stay as they are. */
    public void addSuggestions(final Collection<CaptchaWizardEntry> entries) {
        if (!entries.isEmpty()) {
            getWizardModel().addEntries(entries);
        }
    }

    /** Enables the given rows (which are already in the table), selects them and scrolls to the first one. */
    public void enableAndSelect(final List<CaptchaWizardEntry> entries) {
        for (final CaptchaWizardEntry entry : entries) {
            entry.setEnabled(true);
        }
        getWizardModel().fireChanged();
        getModel().setSelectedObjects(entries);
        final int row = getModel().getRowforObject(entries.get(0));
        if (row >= 0) {
            scrollRectToVisible(getCellRect(row, 0, true));
        }
        repaint();
    }

    public boolean contains(final CaptchaWizardEntry entry) {
        return getModel().getTableData().contains(entry);
    }

    public List<CaptchaWizardEntry> getAllEntries() {
        return new ArrayList<CaptchaWizardEntry>(getModel().getTableData());
    }

    /** The entries with a captcha type whose check box is ticked. Entries without captcha type are never returned. */
    public List<CaptchaWizardEntry> getEnabledEntries() {
        final List<CaptchaWizardEntry> ret = new ArrayList<CaptchaWizardEntry>();
        for (final CaptchaWizardEntry entry : getModel().getTableData()) {
            if (entry.isEnabled() && entry.hasCaptchaType()) {
                ret.add(entry);
            }
        }
        return ret;
    }

    /** True if a ticked entry has no captcha type yet. */
    public boolean hasEnabledEntriesWithoutType() {
        for (final CaptchaWizardEntry entry : getModel().getTableData()) {
            if (entry.isEnabled() && !entry.hasCaptchaType()) {
                return true;
            }
        }
        return false;
    }

    /** Removes all entries without captcha type, they are not relevant for the next steps. */
    public void removeEntriesWithoutType() {
        getWizardModel().removeEntriesWithoutType();
    }

    @Override
    protected JPopupMenu onContextMenu(final JPopupMenu popup, final CaptchaWizardEntry contextObject, final List<CaptchaWizardEntry> selection, final ExtColumn<CaptchaWizardEntry> column, final MouseEvent mouseEvent) {
        if (selection == null || selection.isEmpty()) {
            return null;
        }
        popup.add(new ToggleEnabledSelectionAction<CaptchaWizardEntry>(contextObject, selection) {
            private static final long serialVersionUID = 1L;

            @Override
            protected boolean isEntryEnabled(final CaptchaWizardEntry entry) {
                return entry.isEnabled();
            }

            @Override
            protected void setEntryEnabled(final CaptchaWizardEntry entry, final boolean enabled) {
                entry.setEnabled(enabled);
            }

            @Override
            protected void onFinished() {
                getWizardModel().fireChanged();
                CaptchaWizardDomainTable.this.repaint();
            }
        });
        popup.add(new JMenuItem(new RemoveAction(selection)));
        return popup;
    }

    /* Delete removes the selected entries right away, there is no confirmation (also not without Shift): they are easily added again. */
    @Override
    protected boolean onShortcutDelete(final List<CaptchaWizardEntry> selectedObjects, final KeyEvent evt, final boolean direct) {
        new RemoveAction(selectedObjects).actionPerformed(null);
        return true;
    }

    /** Removes entries from the table (context menu and Delete key). */
    private class RemoveAction extends AppAction {
        private static final long                serialVersionUID = 1L;
        private final List<CaptchaWizardEntry> entries;

        private RemoveAction(final List<CaptchaWizardEntry> entries) {
            this.entries = new ArrayList<CaptchaWizardEntry>(entries);
            setName(_GUI.T.literally_remove());
            setIconKey(IconKey.ICON_REMOVE);
        }

        @Override
        public void actionPerformed(final ActionEvent e) {
            if (entries.isEmpty()) {
                return;
            }
            getWizardModel().removeEntries(entries);
        }
    }

    private static class Model extends ExtTableModel<CaptchaWizardEntry> {
        private static final long serialVersionUID = 1L;
        private final Runnable    onChange;
        private TypeColumn        typeColumn;

        private Model(final Runnable onChange) {
            super("CaptchaWizardDomainTable");
            this.onChange = onChange;
        }

        private void fireChanged() {
            if (onChange != null) {
                onChange.run();
            }
        }

        /** Sorted by captcha type (entries without captcha type are grouped at the end), then by domain. */
        private static List<CaptchaWizardEntry> sorted(final Collection<CaptchaWizardEntry> entries) {
            final List<CaptchaWizardEntry> ret = new ArrayList<CaptchaWizardEntry>(entries);
            Collections.sort(ret, new Comparator<CaptchaWizardEntry>() {
                @Override
                public int compare(final CaptchaWizardEntry a, final CaptchaWizardEntry b) {
                    final int diff = getGroup(a) - getGroup(b);
                    if (diff != 0) {
                        return diff;
                    }
                    return a.getDomain().compareToIgnoreCase(b.getDomain());
                }
            });
            return ret;
        }

        private static int getGroup(final CaptchaWizardEntry entry) {
            return entry.hasCaptchaType() ? entry.getCaptchaType().ordinal() : Integer.MAX_VALUE;
        }

        /** Opens the captcha type dropdown of the row of the entry (after the row is scrolled into view). */
        private void openTypeDropdown(final CaptchaWizardEntry entry) {
            final int row = getRowforObject(entry);
            if (row >= 0 && typeColumn != null && getTable() != null) {
                typeColumn.open(entry, row);
            }
        }

        /** Replaces an entry without captcha type by one with the captcha type the user chose (a duplicate is not added twice). */
        private void replaceEntry(final CaptchaWizardEntry old, final CaptchaWizardEntry replacement) {
            final Set<CaptchaWizardEntry> all = new LinkedHashSet<CaptchaWizardEntry>();
            for (final CaptchaWizardEntry entry : getTableData()) {
                if (entry != old) {
                    all.add(entry);
                }
            }
            all.add(replacement);
            _fireTableStructureChanged(sorted(all), true);
            fireChanged();
            setSelectedObjects(Collections.singletonList(replacement));
        }

        private void removeEntries(final Collection<CaptchaWizardEntry> remove) {
            final List<CaptchaWizardEntry> keep = new ArrayList<CaptchaWizardEntry>(getTableData());
            keep.removeAll(remove);
            _fireTableStructureChanged(sorted(keep), true);
            fireChanged();
        }

        private void removeEntriesWithoutType() {
            final List<CaptchaWizardEntry> keep = new ArrayList<CaptchaWizardEntry>();
            for (final CaptchaWizardEntry entry : getTableData()) {
                if (entry.hasCaptchaType()) {
                    keep.add(entry);
                }
            }
            _fireTableStructureChanged(sorted(keep), true);
            fireChanged();
        }

        private void setEntries(final Collection<CaptchaWizardEntry> entries) {
            _fireTableStructureChanged(sorted(new LinkedHashSet<CaptchaWizardEntry>(entries)), true);
            fireChanged();
        }

        /** @return the entries which were really added, i.e. which were not in the table yet */
        private List<CaptchaWizardEntry> addEntries(final Collection<CaptchaWizardEntry> entries) {
            final Set<CaptchaWizardEntry> all = new LinkedHashSet<CaptchaWizardEntry>(getTableData());
            final List<CaptchaWizardEntry> added = new ArrayList<CaptchaWizardEntry>();
            for (final CaptchaWizardEntry entry : entries) {
                if (all.add(entry)) {
                    added.add(entry);
                }
            }
            _fireTableStructureChanged(sorted(all), true);
            fireChanged();
            return added;
        }

        @Override
        protected void initColumns() {
            addColumn(new ExtCheckColumn<CaptchaWizardEntry>(_GUI.T.CaptchaWizard_column_enabled()) {
                private static final long serialVersionUID = 1L;

                /* Same green check mark in the header as the "Enabled" columns of the other tables. */
                @Override
                public ExtTableHeaderRenderer getHeaderRenderer(final JTableHeader jTableHeader) {
                    return new ExtTableHeaderRenderer(this, jTableHeader) {
                        private static final long serialVersionUID = 1L;
                        private final Icon        ok               = NewTheme.I().getIcon(IconKey.ICON_OK, 14);

                        @Override
                        public Component getTableCellRendererComponent(final JTable table, final Object value, final boolean isSelected, final boolean hasFocus, final int row, final int column) {
                            super.getTableCellRendererComponent(table, value, isSelected, hasFocus, row, column);
                            setIcon(ok);
                            setHorizontalAlignment(CENTER);
                            setText(null);
                            return this;
                        }
                    };
                }

                /* Without this the check boxes cannot be clicked. */
                @Override
                public boolean isEditable(final CaptchaWizardEntry obj) {
                    return true;
                }

                @Override
                public int getMaxWidth() {
                    return 30;
                }

                @Override
                protected boolean getBooleanValue(final CaptchaWizardEntry value) {
                    return value.isEnabled();
                }

                @Override
                protected void setBooleanValue(final boolean value, final CaptchaWizardEntry object) {
                    object.setEnabled(value);
                    fireChanged();
                    /*
                     * The other cells of the row depend on the state (greyed out text, dropdown): The editor of the check box only repaints
                     * its own cell, so the whole table is repainted after the edit is finished.
                     */
                    SwingUtilities.invokeLater(new Runnable() {
                        @Override
                        public void run() {
                            if (getTable() != null) {
                                getTable().repaint();
                            }
                        }
                    });
                }
            });
            addColumn(new ExtTextColumn<CaptchaWizardEntry>(_GUI.T.CaptchaWizard_column_domain()) {
                private static final long serialVersionUID = 1L;

                /* Disabled rows are greyed out. */
                @Override
                public boolean isEnabled(final CaptchaWizardEntry obj) {
                    return obj.isEnabled();
                }

                @Override
                public String getStringValue(final CaptchaWizardEntry value) {
                    return value.getDomain();
                }

                @Override
                protected Icon getIcon(final CaptchaWizardEntry value) {
                    return DomainInfo.getInstance(value.getDomain()).getFavIcon();
                }
            });
            /* Entries without captcha type show a dropdown, the user chooses the captcha type there. */
            typeColumn = new TypeColumn();
            addColumn(typeColumn);
            /* Information only, hidden by default. */
            addColumn(new ExtTextColumn<CaptchaWizardEntry>(_GUI.T.CaptchaWizard_column_requestType()) {
                private static final long serialVersionUID = 1L;

                @Override
                public boolean isEnabled(final CaptchaWizardEntry obj) {
                    return obj.isEnabled();
                }

                @Override
                public String getStringValue(final CaptchaWizardEntry value) {
                    return value.getRequestType() == null ? "" : value.getRequestType().getLabel();
                }

                @Override
                public boolean isDefaultVisible() {
                    return false;
                }
            });
        }

        private class TypeColumn extends ExtComboColumn<CaptchaWizardEntry, CAPTCHA_TYPE> {
                private static final long serialVersionUID = 1L;

                private TypeColumn() {
                    super(_GUI.T.CaptchaWizard_column_captchaType(), new DefaultComboBoxModel<CAPTCHA_TYPE>(CaptchaType.getProcessableCaptchaTypes().toArray(new CAPTCHA_TYPE[0])));
                }

                /** Opens the dropdown popup of the row. */
                private void open(final CaptchaWizardEntry entry, final int row) {
                    startEdit(entry, row);
                }

                /* The popup entries show the icon of their captcha type. */
                @Override
                protected JComponent getPopupElement(final CAPTCHA_TYPE type, final boolean selected, final CaptchaWizardEntry value) {
                    return new JMenuItem(type.getDisplayName(), type.getIcon());
                }

                @Override
                public boolean isEnabled(final CaptchaWizardEntry obj) {
                    return obj.isEnabled();
                }

                @Override
                public boolean isEditable(final CaptchaWizardEntry obj) {
                    return !obj.hasCaptchaType();
                }

                @Override
                protected CAPTCHA_TYPE getSelectedItem(final CaptchaWizardEntry object) {
                    return object.getCaptchaType();
                }

                @Override
                protected void setSelectedItem(final CaptchaWizardEntry object, final CAPTCHA_TYPE value) {
                    if (value == null || object.hasCaptchaType()) {
                        return;
                    }
                    SwingUtilities.invokeLater(new Runnable() {
                        @Override
                        public void run() {
                            replaceEntry(object, new CaptchaWizardEntry(object.getDomain(), value, object.getRequestType(), object.isEnabled()));
                        }
                    });
                }

                @Override
                protected Icon modelItemToIcon(final CAPTCHA_TYPE selected, final CaptchaWizardEntry value) {
                    return selected == null ? null : selected.getIcon();
                }

                @Override
                protected String modelItemToString(final CAPTCHA_TYPE selected, final CaptchaWizardEntry value) {
                    return selected == null ? _GUI.T.CaptchaWizard_column_captchaType_choose() : selected.getDisplayName();
                }
        }
    }
}
