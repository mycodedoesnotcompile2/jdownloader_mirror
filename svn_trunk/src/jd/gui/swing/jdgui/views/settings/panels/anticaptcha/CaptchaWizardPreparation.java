package jd.gui.swing.jdgui.views.settings.panels.anticaptcha;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.atomic.AtomicBoolean;

import org.appwork.utils.StringUtils;
import org.appwork.utils.Time;
import org.appwork.utils.swing.EDTRunner;
import org.jdownloader.logging.LogController;
import org.jdownloader.plugins.controller.host.LazyHostPlugin;

import jd.controlling.AccountController;
import jd.controlling.downloadcontroller.DownloadController;
import jd.controlling.linkcollector.LinkCollector;
import jd.controlling.linkcrawler.CrawledLink;
import jd.plugins.Account;
import jd.plugins.Account.AccountType;
import jd.plugins.AccountInfo;
import jd.plugins.DownloadLink;
import jd.plugins.MultiHostHost;
import jd.plugins.PluginForHost;

/**
 * The expensive calculations of the captcha wizard, which run in the background as soon as the wizard is shown, so the user does not notice
 * them:
 * <ol>
 * <li>The expected captcha types of all hosters, see {@link CaptchaWizardExpectedTypes}.</li>
 * <li>The domains of all hosters in the download list and the linkgrabber whose plugin expects at least one captcha type: They are
 * suggested in the domain table.</li>
 * <li>The domains of all active premium and lifetime accounts, see {@link #hasPremiumAccount(String)}.</li>
 * </ol>
 * The duration of every part is logged.
 */
public class CaptchaWizardPreparation {
    private final AtomicBoolean                started      = new AtomicBoolean(false);
    private volatile Map<String, PremiumInfo>  premiumDomains;
    private volatile List<LazyHostPlugin>      suggestions  = Collections.emptyList();
    private volatile List<LazyHostPlugin>      downloadListHosters = Collections.emptyList();
    private volatile List<LazyHostPlugin>      linkgrabberHosters  = Collections.emptyList();

    /**
     * Starts the calculation, only the first call does something.
     *
     * @param hosters
     *            all hosters the user can add
     * @param expectedTypes
     *            resolves the expected captcha types
     * @param onFinished
     *            called in the EDT when the suggestions are available
     */
    public void start(final Collection<LazyHostPlugin> hosters, final CaptchaWizardExpectedTypes expectedTypes, final Runnable onFinished) {
        if (!started.compareAndSet(false, true)) {
            return;
        }
        final List<LazyHostPlugin> hosterList = new ArrayList<LazyHostPlugin>(hosters);
        final Thread thread = new Thread("CaptchaWizardPreparation") {
            @Override
            public void run() {
                final long threadStart = Time.systemIndependentCurrentJVMTimeMillis();
                LogController.CL().info("Captcha wizard: Preparation started, " + hosterList.size() + " hosters");
                try {
                    long start = threadStart;
                    getPremiumDomains();
                    LogController.CL().info("Captcha wizard: Collected the domains of the premium accounts in " + (Time.systemIndependentCurrentJVMTimeMillis() - start) + "ms");
                    start = Time.systemIndependentCurrentJVMTimeMillis();
                    for (final LazyHostPlugin lazy : hosterList) {
                        expectedTypes.get(lazy);
                    }
                    LogController.CL().info("Captcha wizard: Loaded the expected captcha types of " + hosterList.size() + " hosters in " + (Time.systemIndependentCurrentJVMTimeMillis() - start) + "ms");
                    start = Time.systemIndependentCurrentJVMTimeMillis();
                    final Map<String, LazyHostPlugin> addable = new HashMap<String, LazyHostPlugin>();
                    for (final LazyHostPlugin lazy : hosterList) {
                        addable.put(lazy.getHost().toLowerCase(Locale.ENGLISH), lazy);
                    }
                    final List<DownloadLink> listLinks = new ArrayList<DownloadLink>(DownloadController.getInstance().getAllChildren());
                    final List<DownloadLink> grabberLinks = new ArrayList<DownloadLink>();
                    for (final CrawledLink crawledLink : LinkCollector.getInstance().getAllChildren()) {
                        final DownloadLink link = crawledLink.getDownloadLink();
                        if (link != null) {
                            grabberLinks.add(link);
                        }
                    }
                    downloadListHosters = collectHosters(listLinks, addable, expectedTypes);
                    linkgrabberHosters = collectHosters(grabberLinks, addable, expectedTypes);
                    final Set<LazyHostPlugin> all = new java.util.LinkedHashSet<LazyHostPlugin>(downloadListHosters);
                    all.addAll(linkgrabberHosters);
                    suggestions = new ArrayList<LazyHostPlugin>(all);
                    LogController.CL().info("Captcha wizard: Found " + downloadListHosters.size() + " hosters with expected captcha types in the download list (" + listLinks.size() + " links) and " + linkgrabberHosters.size() + " in the linkgrabber (" + grabberLinks.size() + " links) in " + (Time.systemIndependentCurrentJVMTimeMillis() - start) + "ms");
                } catch (final Throwable e) {
                    LogController.CL().log(e);
                }
                LogController.CL().info("Captcha wizard: Preparation finished after " + (Time.systemIndependentCurrentJVMTimeMillis() - threadStart) + "ms in total");
                if (onFinished != null) {
                    new EDTRunner() {
                        @Override
                        protected void runInEDT() {
                            onFinished.run();
                        }
                    };
                }
            }
        };
        thread.setDaemon(true);
        thread.start();
    }

    /** @return the hosters of the download list and the linkgrabber which expect at least one captcha type, empty until they are found */
    public List<LazyHostPlugin> getSuggestions() {
        return suggestions;
    }

    /** @return the hosters of the download list which expect at least one captcha type, empty until they are found */
    public List<LazyHostPlugin> getDownloadListHosters() {
        return downloadListHosters;
    }

    /** @return the hosters of the linkgrabber which expect at least one captcha type, empty until they are found */
    public List<LazyHostPlugin> getLinkgrabberHosters() {
        return linkgrabberHosters;
    }

    /** The premium and lifetime accounts which cover a domain. */
    public static class PremiumInfo {
        private String          ownType;
        private final Set<String> multiHosters = new TreeSet<String>();

        /** @return the type (e.g. Premium or Lifetime) of the account of the hoster itself, null if there is none */
        public String getOwnType() {
            return ownType;
        }

        /** @return the hosts of the multihoster accounts which support the domain, empty if there are none */
        public Set<String> getMultiHosters() {
            return multiHosters;
        }
    }

    /**
     * @return the enabled, valid and not temporarily disabled premium or lifetime accounts which cover the domain (an account of the hoster
     *         itself and/or multihoster accounts which support it), null if there is none
     */
    public PremiumInfo getPremiumInfo(final String domain) {
        return domain == null ? null : getPremiumDomains().get(domain.toLowerCase(Locale.ENGLISH));
    }

    private Map<String, PremiumInfo> getPremiumDomains() {
        Map<String, PremiumInfo> ret = premiumDomains;
        if (ret == null) {
            ret = new HashMap<String, PremiumInfo>();
            for (final Account account : AccountController.getInstance().list()) {
                if (!account.isEnabled() || !account.isValid() || account.isTempDisabled() || !AccountType.PREMIUM.is(account)) {
                    continue;
                }
                final String host = account.getHosterByPlugin();
                if (StringUtils.isEmpty(host)) {
                    continue;
                }
                if (account.isMultiHost()) {
                    final AccountInfo info = account.getAccountInfo();
                    final List<MultiHostHost> supported = info == null ? null : info.getMultiHostSupportV2();
                    if (supported != null) {
                        for (final MultiHostHost multiHost : supported) {
                            for (final String domain : multiHost.getDomains()) {
                                getOrCreate(ret, domain).multiHosters.add(host);
                            }
                        }
                    }
                } else {
                    final PremiumInfo premium = getOrCreate(ret, host);
                    if (premium.ownType == null) {
                        premium.ownType = account.getType().getLabel();
                    }
                }
            }
            premiumDomains = ret;
        }
        return ret;
    }

    private static PremiumInfo getOrCreate(final Map<String, PremiumInfo> map, final String domain) {
        final String key = domain.toLowerCase(Locale.ENGLISH);
        PremiumInfo ret = map.get(key);
        if (ret == null) {
            ret = new PremiumInfo();
            map.put(key, ret);
        }
        return ret;
    }

    /** The hosters of the given links which expect at least one captcha type, one link per host is enough. */
    private static List<LazyHostPlugin> collectHosters(final List<DownloadLink> links, final Map<String, LazyHostPlugin> addable, final CaptchaWizardExpectedTypes expectedTypes) {
        final Set<String> checkedHosts = new HashSet<String>();
        final Set<LazyHostPlugin> found = new java.util.LinkedHashSet<LazyHostPlugin>();
        for (final DownloadLink link : links) {
            final String host = link.getHost();
            if (StringUtils.isEmpty(host) || !checkedHosts.add(host.toLowerCase(Locale.ENGLISH))) {
                continue;
            }
            final PluginForHost plugin = link.getDefaultPlugin();
            if (plugin == null) {
                continue;
            }
            /* The plugin decides, a domain of the plugin is not necessarily its main host. */
            final LazyHostPlugin lazy = addable.get(plugin.getHost().toLowerCase(Locale.ENGLISH));
            if (lazy != null && !found.contains(lazy) && !expectedTypes.get(lazy).isEmpty()) {
                found.add(lazy);
            }
        }
        return new ArrayList<LazyHostPlugin>(found);
    }
}
