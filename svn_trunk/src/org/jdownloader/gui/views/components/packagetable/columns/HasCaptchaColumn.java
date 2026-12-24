package org.jdownloader.gui.views.components.packagetable.columns;

import java.awt.Component;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Set;

import javax.swing.Icon;
import javax.swing.JPopupMenu;
import javax.swing.JTable;
import javax.swing.table.JTableHeader;

import org.appwork.swing.components.CheckBoxIcon;
import org.appwork.swing.exttable.ExtTableHeaderRenderer;
import org.appwork.swing.exttable.columns.ExtIconColumn;
import org.jdownloader.captcha.v2.CaptchaAttemptStats;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.gui.views.downloads.columns.FileColumn;
import org.jdownloader.images.NewTheme;

import jd.controlling.AccountController;
import jd.controlling.AccountFilter;
import jd.controlling.linkcrawler.CrawledLink;
import jd.controlling.packagecontroller.AbstractNode;
import jd.plugins.Account;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.DownloadLink;
import jd.plugins.PluginForHost;

public class HasCaptchaColumn extends ExtIconColumn<AbstractNode> {
    /**
     *
     */
    private static final long serialVersionUID = 1L;
    private final Icon        iconNo;
    private final Icon        iconYes;

    public HasCaptchaColumn() {
        super(_GUI.T.HasCaptchaColumn_HasCaptchaColumn_());
        iconYes = CheckBoxIcon.TRUE;
        iconNo = CheckBoxIcon.FALSE;
    }

    public ExtTableHeaderRenderer getHeaderRenderer(final JTableHeader jTableHeader) {
        final ExtTableHeaderRenderer ret = new ExtTableHeaderRenderer(this, jTableHeader) {
            private static final long serialVersionUID = 3938290423337000265L;
            final Icon                ocr              = NewTheme.I().getIcon(IconKey.ICON_OCR, 14);

            @Override
            public Component getTableCellRendererComponent(JTable table, Object value, boolean isSelected, boolean hasFocus, int row, int column) {
                super.getTableCellRendererComponent(table, value, isSelected, hasFocus, row, column);
                setIcon(ocr);
                // defaultProxy
                setHorizontalAlignment(CENTER);
                setText(null);
                setToolTipText(_GUI.T.HasCaptchaColumn_HasCaptchaColumn_());
                return this;
            }
        };
        return ret;
    }

    public JPopupMenu createHeaderPopup() {
        return FileColumn.createColumnPopup(this, getMinWidth() == getMaxWidth() && getMaxWidth() > 0);
    }

    @Override
    public boolean isDefaultVisible() {
        return false;
    }

    @Override
    protected boolean isEditable(final AbstractNode obj, final boolean enabled) {
        return false;
    }

    @Override
    public int getMaxWidth() {
        return 100;
    }

    @Override
    public int getMinWidth() {
        return 12;
    }

    @Override
    public int getDefaultWidth() {
        return 22;
    }

    @Override
    public boolean isEditable(AbstractNode obj) {
        return false;
    }

    @Override
    public boolean isEnabled(final AbstractNode obj) {
        return true;
        // if (obj instanceof CrawledPackage) {
        // return ((CrawledPackage) obj).getView().isEnabled();
        // }
        // if (obj instanceof FilePackage) {
        // return ((FilePackage) obj).getView().isEnabled();
        // }
        // return obj.isEnabled();
    }

    private boolean hasCaptcha(DownloadLink dlink) {
        final PluginForHost plg = dlink.getDefaultPlugin();
        boolean hasCaptcha = true;
        if (plg != null) {
            hasCaptcha = Boolean.TRUE.equals(plg.expectCaptcha(dlink, null));
            if (hasCaptcha) {
                final AccountFilter filter = new AccountFilter().setMultiHostAccount(Boolean.TRUE).setValid(Boolean.TRUE).setTemporarilyDisabled(Boolean.FALSE).setEnabled(Boolean.TRUE).setMultiHostSupported(plg.getHost());
                final List<Account> accs = AccountController.getInstance().listAccounts(filter);
                if (accs != null) {
                    for (final Account acc : accs) {
                        if (acc.getPlugin() != null) {
                            hasCaptcha = Boolean.TRUE.equals(acc.getPlugin().expectCaptcha(dlink, acc));
                        }
                        if (!hasCaptcha) {
                            break;
                        }
                    }
                }
            }
            if (hasCaptcha) {
                final AccountFilter filter = new AccountFilter().setValid(Boolean.TRUE).setTemporarilyDisabled(Boolean.FALSE).setEnabled(Boolean.TRUE).setHosts(plg.getHost());
                final ArrayList<Account> accs = AccountController.getInstance().listAccounts(filter);
                if (accs != null) {
                    for (final Account acc : accs) {
                        if (acc.getPlugin() != null) {
                            hasCaptcha = Boolean.TRUE.equals(acc.getPlugin().expectCaptcha(dlink, acc));
                        }
                        if (!hasCaptcha) {
                            break;
                        }
                    }
                }
            }
        }
        return hasCaptcha;
    }

    /**
     * Returns the captcha types which can be expected for the link: The ones of the plugin without account. As long as there are some, they
     * are replaced by the ones of every usable multihost account and then by the ones of every usable account of the host (the last account
     * wins, an account without captcha ends the search). Source of every step is the auto cache, see
     * {@link PluginForHost#expectCaptchaTypes(DownloadLink, Account)}. Also used by {@link ExpectedCaptchaTypeColumn}.<br>
     * TODO: Check which account is really used for the download instead of letting the last usable account win.
     *
     * @return A Set which must not be modified, empty if no captcha is expected or the plugin is unknown.
     */
    public static Set<CAPTCHA_TYPE> getExpectedCaptchaTypes(final DownloadLink dlink) {
        final PluginForHost plg = dlink.getDefaultPlugin();
        if (plg == null) {
            return Collections.emptySet();
        }
        Set<CAPTCHA_TYPE> types = plg.expectCaptchaTypes(dlink, null);
        if (!types.isEmpty()) {
            final AccountFilter filter = new AccountFilter().setMultiHostAccount(Boolean.TRUE).setValid(Boolean.TRUE).setTemporarilyDisabled(Boolean.FALSE).setEnabled(Boolean.TRUE).setMultiHostSupported(plg.getHost());
            final List<Account> multiHostAccounts = AccountController.getInstance().listAccounts(filter);
            if (multiHostAccounts != null) {
                accountLoop: for (final Account acc : multiHostAccounts) {
                    if (acc.getPlugin() != null) {
                        types = acc.getPlugin().expectCaptchaTypes(dlink, acc);
                    }
                    if (types.isEmpty()) {
                        break accountLoop;
                    }
                }
            }
        }
        if (!types.isEmpty()) {
            final AccountFilter filter = new AccountFilter().setValid(Boolean.TRUE).setTemporarilyDisabled(Boolean.FALSE).setEnabled(Boolean.TRUE).setHosts(plg.getHost());
            final ArrayList<Account> hostAccounts = AccountController.getInstance().listAccounts(filter);
            if (hostAccounts != null) {
                accountLoop: for (final Account acc : hostAccounts) {
                    if (acc.getPlugin() != null) {
                        types = acc.getPlugin().expectCaptchaTypes(dlink, acc);
                    }
                    if (types.isEmpty()) {
                        break accountLoop;
                    }
                }
            }
        }
        return types;
    }

    @Override
    protected Icon getIcon(AbstractNode value) {
        if (value instanceof DownloadLink) {
            final DownloadLink dlink = ((DownloadLink) value);
            if (hasCaptcha(dlink)) {
                return iconYes;
            } else {
                return iconNo;
            }
        } else if (value instanceof CrawledLink) {
            final DownloadLink dlink = ((CrawledLink) value).getDownloadLink();
            if (hasCaptcha(dlink)) {
                return iconYes;
            } else {
                return iconNo;
            }
        } else {
            return null;
        }
    }

    @Override
    protected String getTooltipText(AbstractNode value) {
        if (value instanceof DownloadLink) {
            final DownloadLink dlink = ((DownloadLink) value);
            if (hasCaptcha(dlink)) {
                /* Tell which captcha type and solver were used last for the link, if a captcha was requested for it in this session. */
                return CaptchaAttemptStats.createTooltip(_GUI.T.HasCaptchaColumn_getTooltipText_yes(), CaptchaAttemptStats.get(dlink));
            } else {
                return _GUI.T.HasCaptchaColumn_getTooltipText_no();
            }
        } else if (value instanceof CrawledLink) {
            final DownloadLink dlink = ((CrawledLink) value).getDownloadLink();
            if (hasCaptcha(dlink)) {
                return _GUI.T.HasCaptchaColumn_getTooltipText_yes();
            } else {
                return _GUI.T.HasCaptchaColumn_getTooltipText_no();
            }
        }
        return null;
    }
}