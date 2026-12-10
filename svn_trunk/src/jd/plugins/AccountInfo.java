//    jDownloader - Downloadmanager
//    Copyright (C) 2008  JD-Team support@jdownloader.org
//
//    This program is free software: you can redistribute it and/or modify
//    it under the terms of the GNU General Public License as published by
//    the Free Software Foundation, either version 3 of the License, or
//    (at your option) any later version.
//
//    This program is distributed in the hope that it will be useful,
//    but WITHOUT ANY WARRANTY; without even the implied warranty of
//    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
//    GNU General Public License for more details.
//
//    You should have received a copy of the GNU General Public License
//    along with this program.  If not, see <http://www.gnu.org/licenses/>.
package jd.plugins;

import java.text.NumberFormat;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.Currency;
import java.util.Date;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Iterator;
import java.util.List;
import java.util.Locale;
import java.util.Map.Entry;
import java.util.Set;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.regex.Pattern;

import org.appwork.utils.DebugMode;
import org.appwork.utils.StringUtils;
import org.appwork.utils.logging2.LogInterface;
import org.appwork.utils.logging2.LogSource;
import org.jdownloader.logging.LogController;
import org.jdownloader.plugins.controller.host.HostPluginController;
import org.jdownloader.plugins.controller.host.LazyHostPlugin;
import org.jdownloader.plugins.controller.host.PluginFinder;

import jd.config.Property;
import jd.http.Browser;
import jd.nutils.NaturalOrderComparator;
import jd.parser.Regex;
import jd.plugins.MultiHostHost.MultihosterHostStatus;

public class AccountInfo extends Property implements AccountTrafficView {
    private static final long   serialVersionUID           = 1825140346023286206L;
    private volatile long       account_validUntil         = -1;
    private volatile long       account_LastValidUntil     = -1;
    private volatile Long       account_trafficLeft        = null;
    private volatile long       account_trafficMax         = -1;
    private volatile long       account_trafficResetTime   = -1;
    private long                account_filesNum           = -1;
    private long                account_premiumPoints      = -1;
    private double              account_balance            = -1;
    private long                account_usedSpace          = -1;
    private volatile String     account_status;
    private long                account_createTime         = 0;
    private static final String PROPERTY_MULTIHOST_SUPPORT = "multiHostSupport";
    private Account             account                    = null;
    private Currency            currency                   = null;

    protected void setAccount(Account account) {
        this.account = account;
    }

    public Account getAccount() {
        return account;
    }

    /**
     * indicator that host, account has special traffic handling, do not temp disable if traffic =0
     */
    private volatile boolean specialTraffic        = false;
    private volatile boolean account_trafficRefill = true;

    public boolean isTrafficRefill() {
        return account_trafficRefill;
    }

    /**
     * Set this to true if we expect this account to automatically get fresh traffic every X time (typically every day). </br>
     * Set this to false if no auto refill is expected e.g. account contains static amount of bought traffic so once used up, the account
     * stays empty.
     */
    public void setTrafficRefill(boolean account_trafficRefill) {
        this.account_trafficRefill = account_trafficRefill;
    }

    public long getCreateTime() {
        return account_createTime;
    }

    /**
     * True = Allow downloads without traffic --> You can set a trafficleft value and it will get displayed to the user but ignored for
     * downloading.
     */
    public void setSpecialTraffic(final boolean b) {
        specialTraffic = b;
    }

    public boolean isSpecialTraffic() {
        return specialTraffic;
    }

    public void setCreateTime(final long createTime) {
        this.account_createTime = createTime;
    }

    public double getAccountBalance() {
        return account_balance;
    }

    public String getAccountBalanceFormatted() {
        return formatCaptchaSolverBalance(this.getAccountBalance(), getCurrency());
    }

    /**
     * Central helper to format an account balance for display.
     *
     * The value is always rendered with exactly two fraction digits so that balances are shown consistently across the whole GUI (captcha
     * solver status texts, account tables, ...). When a currency is given it is formatted as a localized currency amount, otherwise as a
     * plain localized number.
     *
     * @param balance
     *            the balance value to format
     * @param currency
     *            the currency of the balance, or {@code null} if unknown
     * @return the balance formatted with exactly two fraction digits for currency and 0-2 fraction digits for no currency
     */
    public static String formatCaptchaSolverBalance(final double balance, final Currency currency) {
        if (currency != null) {
            final NumberFormat nf = NumberFormat.getCurrencyInstance();
            nf.setCurrency(currency);
            nf.setMinimumFractionDigits(2);
            nf.setMaximumFractionDigits(2);
            return nf.format(balance);
        } else {
            /* No currency known: format as a plain number. */
            final NumberFormat nf = NumberFormat.getNumberInstance();
            nf.setMinimumFractionDigits(0);// credits often don't have fraction digits
            nf.setMaximumFractionDigits(2);
            return nf.format(balance) + " Credits";
        }
    }

    public void setCurrency(Currency currency) {
        this.currency = currency;
    }

    /**
     * Gets the currency used for the account balance.
     *
     * @return The currency
     */
    public Currency getCurrency() {
        return this.currency;
    }

    /**
     * Returns the number of files uploaded to this account.
     *
     * @return
     */
    public long getFilesNum() {
        return account_filesNum;
    }

    /**
     * Returns the number of premium points this account has.
     *
     * @return
     */
    public long getPremiumPoints() {
        return account_premiumPoints;
    }

    public String getStatus() {
        return account_status;
    }

    /**
     * Returns the remaining traffic in bytes.
     *
     * The returned value can be negative if the account is out of traffic (e.g. overdrawn); callers should treat any value <= 0 as "no
     * traffic left". Returns 0 if traffic is unlimited (see {@link #isUnlimitedTraffic()}), so always check {@link #isUnlimitedTraffic()}
     * before interpreting the returned value.
     *
     * @return
     */
    public long getTrafficLeft() {
        final Long account_trafficLeft = this.account_trafficLeft;
        if (account_trafficLeft == null) {
            return 0;
        }
        return account_trafficLeft.longValue();
    }

    /**
     * Returns the maximum traffic in bytes, i.e. the larger of the remaining traffic ({@link #getTrafficLeft()}) and the explicitly set max
     * traffic ({@link #setTrafficMax(long)}).
     *
     * Can return -1: {@code account_trafficMax} defaults to -1 as long as no max traffic has been set. Since {@link #getTrafficLeft()} may
     * now be negative (overdrawn account), the returned value is -1 when no max traffic was set and the remaining traffic is <= -1.
     *
     * @return
     */
    public long getTrafficMax() {
        return Math.max(getTrafficLeft(), account_trafficMax);
    }

    /**
     * Returns how much space (bytes) the uploads on this account occupy.
     *
     * @return
     */
    public long getUsedSpace() {
        return account_usedSpace;
    }

    /**
     * Returns a timestamp at which the account will expire or has expired. (-1 means never)
     *
     * @return
     */
    public long getValidUntil() {
        return account_validUntil;
    }

    public long getLastValidUntil() {
        return account_LastValidUntil;
    }

    /**
     * Method to check if an account is expired.
     *
     * @return true if the account is expired, false otherwise
     */
    public boolean isExpired() {
        final long validUntil = getValidUntil();
        // Explicitly handle special cases
        if (validUntil == -1) {
            // -1 represents an unlimited/never-expiring account
            return false;
        }
        if (validUntil == 0) {
            // 0 explicitly means the account is expired
            return true;
        }
        // Handle potential invalid negative values
        if (validUntil < 0) {
            // Any negative value other than -1 is considered expired
            // This handles potential time-shift issues or accidental negative setting
            return true;
        }
        // Standard expiration check
        return validUntil < System.currentTimeMillis();
    }

    public void setAccountBalance(final Double num) {
        if (num == null) {
            this.account_balance = -1;
        } else {
            this.account_balance = Math.max(0, num);
        }
    }

    public void setAccountBalance(Double balance, Currency currency) {
        setAccountBalance(balance);
        this.currency = currency;
    }

    public void setExpired(final boolean b) {
        if (b) {
            setValidUntil(0);
        } else {
            // TODO: Maybe use Long.MAX_VALUE as "unlimited"
            setValidUntil(-1);
        }
    }

    public void setFilesNum(final long parseInt) {
        this.account_filesNum = Math.max(0, parseInt);
    }

    public void setPremiumPoints(final long parseInt) {
        this.account_premiumPoints = Math.max(0, parseInt);
    }

    public void setStatus(final String string) {
        this.account_status = string;
    }

    public void setTrafficLeft(long size) {
        this.account_trafficLeft = size;
    }

    public void setUnlimitedTraffic() {
        account_trafficLeft = null;
    }

    public boolean isUnlimitedTraffic() {
        return account_trafficLeft == null;
    }

    public void setTrafficMax(final long trafficMax) {
        this.account_trafficMax = Math.max(0, trafficMax);
    }

    public void setUsedSpace(final long size) {
        this.account_usedSpace = Math.max(0, size);
    }

    /**
     * Wrapper, will use standard httpd Date pattern.
     *
     * @author raztoki
     * @param validuntil
     * @param br
     * @return
     */
    public final boolean setValidUntil(final long validuntil, final Browser br) {
        return setValidUntil(validuntil, br, "EEE, dd MMM yyyy HH:mm:ss z");
    }

    /**
     * This method assumes that httpd server time represents hoster timer, and will offset validuntil against users system time and httpd
     * server time. <br />
     * This should also allow when computer clocks are wrong. <br />
     * *** WARNING *** This method wont work when httpd DATE response isn't of hoster time!
     *
     * @author raztoki
     * @since JD2
     * @param validuntil
     * @param br
     */
    public final boolean setValidUntil(final long validuntil, final Browser br, final String formatter) {
        if (validuntil == -1) {
            // TODO: Maybe use Long.MAX_VALUE as "unlimited"
            setValidUntil(-1);
            return true;
        }
        final long serverTime = br.getCurrentServerTime(-1);
        if (serverTime > 0) {
            final long a1 = validuntil + (System.currentTimeMillis() - serverTime);
            setValidUntil(a1);
            return true;
        } else {
            // failover
            setValidUntil(validuntil);
            return false;
        }
    }

    /**
     * -1 = Expires never
     *
     * @param validUntil
     */
    public void setValidUntil(final long validUntil) {
        this.account_validUntil = validUntil;
    }

    /**
     * Timestamp at which the traffic of this account gets refilled, -1 = unknown. It is a real date, so it is based on
     * System.currentTimeMillis(). </br>
     * If the account has no traffic left, it is temporarily disabled until this time.
     */
    public void setTrafficResetTime(final long timestamp) {
        if (timestamp != -1 && timestamp < System.currentTimeMillis()) {
            /* Allowed but unexpected: The website/API is expected to return the next reset. */
            final Plugin plugin = Plugin.getCurrentActivePlugin();
            final LogInterface logger = (plugin != null && plugin.getLogger() != null) ? plugin.getLogger() : LogController.CL();
            logger.info("Traffic reset time is in the past: " + new Date(timestamp));
        }
        this.account_trafficResetTime = timestamp;
    }

    /**
     * Same as {@link #setTrafficResetTime(long)} for a timestamp given in server time: it gets corrected by the difference between the
     * users clock and the server time of the last response of the given browser.
     */
    public void setTrafficResetTime(final long timestamp, final Browser br) {
        final long serverTime = br.getCurrentServerTime(-1);
        if (timestamp == -1 || serverTime <= 0) {
            setTrafficResetTime(timestamp);
        } else {
            setTrafficResetTime(timestamp + (System.currentTimeMillis() - serverTime));
        }
    }

    /** See {@link #setTrafficResetTime(long)}. */
    public long getTrafficResetTime() {
        return account_trafficResetTime;
    }

    public void setLastValidUntil(final long validUntil) {
        this.account_LastValidUntil = validUntil;
    }

    /**
     * Removes forbidden hosts, adds host corrections, de-dupes, and then sets AccountInfo property 'multiHostSupport'
     *
     * @author raztoki
     * @param multiHostPlugin
     * @since JD2
     */
    @Deprecated
    public List<String> setMultiHostSupport(final PluginForHost multiHostPlugin, final List<String> multiHostSupportListStr) {
        /* Last revision with old handling: 49800 */
        final List<MultiHostHost> mhosts = new ArrayList<MultiHostHost>();
        if (multiHostSupportListStr != null) {
            for (final String domain : multiHostSupportListStr) {
                if (domain == null) {
                    continue;
                }
                mhosts.add(new MultiHostHost(domain));
            }
        }
        final List<MultiHostHost> results = setMultiHostSupportV2(multiHostPlugin, mhosts);
        if (results == null) {
            return null;
        }
        final List<String> resultsStr = new ArrayList<String>();
        for (final MultiHostHost mhost : results) {
            // only return main domain as method returns x->y mapping
            resultsStr.add(mhost.getDomain());
        }
        return resultsStr;
    }

    public List<MultiHostHost> setMultiHostSupportV2(final PluginForHost multiHostPlugin, final List<MultiHostHost> multiHostSupportList) {
        if (multiHostPlugin != null && multiHostPlugin.getLogger() != null) {
            return setMultiHostSupportV2(multiHostPlugin, multiHostSupportList, new PluginFinder(multiHostPlugin.getLogger()));
        } else {
            final LogSource logSource = LogController.getFastPluginLogger(Thread.currentThread().getName());
            try {
                return setMultiHostSupportV2(multiHostPlugin, multiHostSupportList, new PluginFinder(logSource));
            } finally {
                logSource.close();
            }
        }
    }

    public List<MultiHostHost> setMultiHostSupportV2(final PluginForHost multiHostPlugin, final List<MultiHostHost> multiHostSupportList, final PluginFinder pluginFinder) {
        if (multiHostSupportList == null || multiHostSupportList.size() == 0) {
            this.removeProperty(PROPERTY_MULTIHOST_SUPPORT);
            return null;
        }
        final LogInterface logger = (multiHostPlugin != null && multiHostPlugin.getLogger() != null) ? multiHostPlugin.getLogger() : LogController.CL();
        final boolean debugLogging = logger != null && (LogController.getInstance().isDebugMode() || DebugMode.TRUE_IN_IDE_ELSE_FALSE);
        final HostPluginController hpc = HostPluginController.getInstance();
        final HashMap<String, MultiHostHost> cleanList = new HashMap<String, MultiHostHost>();
        final HashMap<String, Set<LazyHostPlugin>> mapping = new HashMap<String, Set<LazyHostPlugin>>();
        final HashSet<String> skippedOfflineEntries = new HashSet<String>();
        final HashSet<String> skippedInvalidEntries = new HashSet<String>();
        final HashSet<String> skippedByPluginAllowHandleEntries = new HashSet<String>();
        final HashSet<String> alternativeDomainsOfFoundHits = new HashSet<String>();
        final HashSet<String> otherIgnoreEntries = new HashSet<String>();
        // lets do some preConfiguring, and match hosts which do not contain tld
        final Pattern patternInvalid = Pattern.compile("http|directhttp|https|file|up|upload|video|torrent|ftp", Pattern.CASE_INSENSITIVE);
        mhostLoop: for (final MultiHostHost mhost : multiHostSupportList) {
            final List<String> domains = mhost.getDomains();
            final List<String> cleanedDomains = new ArrayList<String>();
            String maindomainCleaned = null;
            /* Clean domain entries and collect non tld items */
            cleanDomains: for (final String domain : domains) {
                if (domain == null) {
                    continue cleanDomains;
                }
                final String domainCleaned = domain.toLowerCase(Locale.ENGLISH).replaceAll("\\s+", "");
                if (StringUtils.isEmpty(domainCleaned)) {
                    /* Skip (silently ignore) null/empty values */
                    continue cleanDomains;
                } else if (new Regex(domainCleaned, patternInvalid).patternMatches()) {
                    /* ignore/blacklist/skip common phrases, else we get too many false positives */
                    skippedInvalidEntries.add(domainCleaned);
                    continue cleanDomains;
                }
                if (maindomainCleaned == null) {
                    maindomainCleaned = domainCleaned;
                }
                if (!cleanedDomains.contains(domainCleaned)) {
                    cleanedDomains.add(domainCleaned);
                }
            }
            if (maindomainCleaned == null) {
                /* List of domain contained only useless stuff or an empty array of domains -> Skip */
                continue mhostLoop;
            }
            for (final String domain : cleanedDomains) {
                if (alternativeDomainsOfFoundHits.contains(domain)) {
                    /*
                     * This can happen if a multi host has separate entries for multiple different domains of the same host e.g.
                     * 1fichier.com and megadl.fr.
                     */
                    logger.info("Skipping same domain duplicated in multiple MultiHostHost entries: " + mhost.getDomain());
                    continue mhostLoop;
                }
            }
            /* Set list of cleaned domains on source item. */
            mhost.setDomains(cleanedDomains);
            cleanList.put(maindomainCleaned, mhost);
            LazyHostPlugin safeHit = null;
            final List<LazyHostPlugin> hits = new ArrayList<LazyHostPlugin>();
            pluginloop: for (final LazyHostPlugin lazyHostPlugin : hpc.list()) {
                for (final String domain : cleanedDomains) {
                    if (domain.equals(lazyHostPlugin.getHost())) {
                        /* Exact match -> Safe hit -> Quit loop. */
                        safeHit = lazyHostPlugin;
                        break pluginloop;
                    }
                }
                final String[] siteSupportedNames = lazyHostPlugin.getSitesSupported();
                if (siteSupportedNames != null) {
                    for (final String siteSupportedName : siteSupportedNames) {
                        if (cleanedDomains.contains(siteSupportedName)) {
                            /* Clear previous possible */
                            safeHit = lazyHostPlugin;
                            /* Safe hit -> Quit loop. */
                            break pluginloop;
                        }
                    }
                    /* Look for unsafe hits */
                    for (final String domain : cleanedDomains) {
                        for (final String siteSupportedName : siteSupportedNames) {
                            /* E.g. domain "uptobox" and full domain is "uptobox.com" */
                            if (siteSupportedName.startsWith(domain)) {
                                // hit = lazyHostPlugin;
                                hits.add(lazyHostPlugin);
                                continue pluginloop;
                            }
                        }
                    }
                }
            }
            if (safeHit != null) {
                /* Safe result -> Ignore other results */
                hits.clear();
                hits.add(safeHit);
            }
            if (hits.isEmpty()) {
                /* Items without hits will be logged later */
                continue mhostLoop;
            }
            for (final LazyHostPlugin hit : hits) {
                final String[] siteSupportedNames = hit.getSitesSupported();
                if (siteSupportedNames != null) {
                    for (final String siteSupportedName : siteSupportedNames) {
                        alternativeDomainsOfFoundHits.add(siteSupportedName);
                    }
                }
                Set<LazyHostPlugin> plugins = mapping.get(maindomainCleaned);
                if (plugins == null) {
                    plugins = new HashSet<LazyHostPlugin>();
                    mapping.put(maindomainCleaned, plugins);
                }
                plugins.add(hit);
            }
        }
        final boolean skipOfflineEntries;
        if (DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
            skipOfflineEntries = false;
        } else {
            /* Stable: Do not add known offline entries as we do not want them to be displayed in GUI. */
            skipOfflineEntries = true;
        }
        final List<String> final_dupes = new ArrayList<String>();
        final List<MultiHostHost> final_results = new ArrayList<MultiHostHost>();
        final HashSet<String> unassignedMultiHostSupport = new HashSet<String>();
        cleanListLoop: for (final Entry<String, MultiHostHost> entry : cleanList.entrySet()) {
            final String maindomainCleaned = entry.getKey();
            final MultiHostHost mhost = entry.getValue();
            final Set<LazyHostPlugin> plugins = mapping.get(maindomainCleaned);
            if (plugins == null) {
                mhost.setStatus(MultihosterHostStatus.DEACTIVATED_JDOWNLOADER_UNSUPPORTED);
                unassignedMultiHostSupport.add(maindomainCleaned);
                final_results.add(mhost);
                continue cleanListLoop;
            } else if (mhost.getStatus() == MultihosterHostStatus.DEACTIVATED_JDOWNLOADER_UNSUPPORTED) {
                mhost.setStatus(MultihosterHostStatus.WORKING);
            }
            /* Remove dupes based on the results we already have */
            final Iterator<LazyHostPlugin> iterator = plugins.iterator();
            while (iterator.hasNext()) {
                final LazyHostPlugin plugin = iterator.next();
                if (final_dupes.contains(plugin.getHost())) {
                    iterator.remove();
                }
            }
            if (plugins.size() == 0) {
                /* All items were dupes -> Skip them */
                continue cleanListLoop;
            }
            /* Multiple possible results -> Evaluate what's the best */
            final List<LazyHostPlugin> best = new ArrayList<LazyHostPlugin>();
            final Set<LazyHostPlugin> thisSkippedByPluginAllowHandleEntries = new HashSet<LazyHostPlugin>();
            final Set<LazyHostPlugin> thisSkippedByOfflinePluginEntries = new HashSet<LazyHostPlugin>();
            for (final LazyHostPlugin plugin : plugins) {
                if (plugin.isOfflinePlugin()) {
                    thisSkippedByOfflinePluginEntries.add(plugin);
                    skippedOfflineEntries.add(maindomainCleaned);
                    continue;
                } else if (plugin.isFallbackPlugin()) {
                    otherIgnoreEntries.add(maindomainCleaned);
                    continue;
                }
                if (multiHostPlugin != null && plugin.isHasAllowHandle()) {
                    try {
                        final DownloadLink link = new DownloadLink(null, "", plugin.getHost(), "", false);
                        final PluginForHost plg = pluginFinder.getPlugin(plugin);
                        if (!plg.allowHandle(link, multiHostPlugin)) {
                            thisSkippedByPluginAllowHandleEntries.add(plugin);
                            skippedByPluginAllowHandleEntries.add(plugin.getHost());
                            continue;
                        }
                    } catch (final Throwable e) {
                        if (debugLogging) {
                            logger.log(e);
                        }
                        otherIgnoreEntries.add(maindomainCleaned);
                        continue;
                    }
                }
                best.add(plugin);
            }
            final LazyHostPlugin finalplugin;
            if (best.size() == 1) {
                /* Success -> We found a single matching result */
                finalplugin = best.get(0);
            } else if (thisSkippedByPluginAllowHandleEntries.size() == plugins.size()) {
                /* Success but hoster cannot be used because the original plugin does not allow multihosts. */
                finalplugin = plugins.iterator().next();
                mhost.setStatus(MultihosterHostStatus.DEACTIVATED_JDOWNLOADER_NOT_ALLOWED_BY_ORIGINAL_PLUGIN);
            } else if (thisSkippedByOfflinePluginEntries.size() == plugins.size()) {
                /* Success but our result is a host which we know is permanently offline. */
                finalplugin = plugins.iterator().next();
                mhost.setStatus(MultihosterHostStatus.DEACTIVATED_JDOWNLOADER);
                mhost.setStatusText("Permanently offline");
                if (skipOfflineEntries) {
                    /* Skip such items in stable version of JDownloader. */
                    continue cleanListLoop;
                }
            } else {
                /* Too many results and/or all results are for offline domains */
                unassignedMultiHostSupport.add(maindomainCleaned);
                if (debugLogging && best.size() > 1) {
                    logger.warning("Found more than one possible plugins for one domain: " + maindomainCleaned);
                    logger.log(new Exception("DEBUG: " + maindomainCleaned));
                }
                continue cleanListLoop;
            }
            final boolean hostIsWorkingAccordingToMultihost = mhost.getStatus() == MultihosterHostStatus.WORKING || mhost.getStatus() == MultihosterHostStatus.WORKING_UNSTABLE;
            final boolean printNonWorkingHosts = true;
            if (debugLogging && printNonWorkingHosts && !hostIsWorkingAccordingToMultihost) {
                logger.info("Non working host: " + mhost);
            }
            final String pluginHost = finalplugin.getHost();
            if (multiHostPlugin != null && pluginHost.equals(multiHostPlugin.getHost())) {
                /*
                 * Some multihosts put their own domain in the list of supported hosts. However, this is nowhere needed so let's not add it
                 * to the final list.
                 */
                continue cleanListLoop;
            } else if (final_dupes.contains(pluginHost)) {
                continue cleanListLoop;
            }
            final_dupes.add(pluginHost);
            final String[] siteSupportedNames = finalplugin.getSitesSupported();
            if (siteSupportedNames != null && siteSupportedNames.length > 0) {
                /* Add all domains we know to list of supported domains. */
                for (final String siteSupportedName : siteSupportedNames) {
                    alternativeDomainsOfFoundHits.add(siteSupportedName);
                }
                mhost.addDomains(Arrays.asList(siteSupportedNames));
            }
            /* Set plugin domain as first domain */
            mhost.getDomains().remove(pluginHost);
            mhost.getDomains().add(0, pluginHost);
            final_results.add(mhost);
        }
        /**
         * Remove all "double" entries from remaining list of unmatched entries to avoid wrong log output. </br>
         * If a multihost provides multiple domains of one host e.g. "rg.to" and "rapidgator.net", the main one may have been matched but
         * "rg.to" may remain on the list of unassigned hosts.
         */
        for (final String item : alternativeDomainsOfFoundHits) {
            unassignedMultiHostSupport.remove(item);
        }
        if (debugLogging) {
            // only log in dev/debug mode. avoid in normal usage
            if (skipOfflineEntries && skippedOfflineEntries.size() > 0) {
                logger.info("Found " + skippedOfflineEntries.size() + " offline entries");
                for (final String host : skippedOfflineEntries) {
                    logger.info("Skipped offline entry: " + host);
                }
            }
            if (skippedByPluginAllowHandleEntries.size() > 0) {
                logger.info("Found " + skippedByPluginAllowHandleEntries.size() + " skippedbyPluginAllowHandle entries");
                for (final String host : skippedByPluginAllowHandleEntries) {
                    logger.info("Skipped by allowHandle entry: " + host);
                }
            }
            if (skippedInvalidEntries.size() > 0) {
                logger.info("Found " + skippedInvalidEntries.size() + " skippedInvalid entries");
                for (final String host : skippedInvalidEntries) {
                    logger.info("Skipped invalid entry: " + host);
                }
            }
            /* Most importantly: Log items without result */
            if (unassignedMultiHostSupport.size() > 0) {
                logger.info("Found " + unassignedMultiHostSupport.size() + " unassigned entries");
                for (final String host : unassignedMultiHostSupport) {
                    logger.info("Could not assign any host for: " + host);
                }
            }
            if (otherIgnoreEntries.size() > 0) {
                /* This array should usually be empty. */
                logger.info("Found " + otherIgnoreEntries.size() + " other skipped entries");
                for (final String item : otherIgnoreEntries) {
                    if (logger != null) {
                        logger.info("Skipped _other_ entry: " + item);
                    }
                }
            }
        }
        if (final_results.isEmpty()) {
            if (logger != null) {
                logger.info("Failed to find ANY usable results");
            }
            this.removeProperty(PROPERTY_MULTIHOST_SUPPORT);
            return null;
        }
        if (debugLogging && false) {
            /* Log final results if wanted. */
            logger.info("Found real hosts: " + final_dupes.size());
            for (final String host : final_dupes) {
                logger.finest("Found host: " + host);
            }
        }
        /* sorting will now work properly since they are all pre-corrected to lowercase. */
        Collections.sort(final_dupes, new NaturalOrderComparator());
        this.setProperty(PROPERTY_MULTIHOST_SUPPORT, new CopyOnWriteArrayList<String>(final_dupes));
        setMultiHostSupportV2(final_results);
        return final_results;
    }

    protected List<MultiHostHost> multihostSupportV2 = null;

    @Deprecated
    // will be removed by Jiaz
    public List<String> getMultiHostSupport() {
        final Object ret = getProperty(PROPERTY_MULTIHOST_SUPPORT, null);
        if (ret == null) {
            return null;
        } else if (!(ret instanceof List)) {
            return null;
        }
        final List<String> list = (List<String>) ret;
        if (list.size() > 0) {
            return list;
        }
        return null;
    }

    @Override
    public boolean removeProperty(String key) {
        if (PROPERTY_MULTIHOST_SUPPORT.equals(key)) {
            setMultiHostSupportV2(null);
        }
        return super.removeProperty(key);
    }

    public List<MultiHostHost> getMultiHostSupportV2() {
        return this.multihostSupportV2;
    }

    public void setMultiHostSupportV2(final List<MultiHostHost> mhosts) {
        if (mhosts == null || mhosts.size() == 0) {
            this.multihostSupportV2 = null;
            return;
        }
        for (final MultiHostHost mhost : mhosts) {
            mhost.setAccountInfo(this);
        }
        try {
            Collections.sort(mhosts, new Comparator<MultiHostHost>() {
                @Override
                public int compare(MultiHostHost o1, MultiHostHost o2) {
                    return StringUtils.valueOrEmpty(o1.getDomain()).compareToIgnoreCase(StringUtils.valueOrEmpty(o2.getDomain()));
                }
            });
        } catch (UnsupportedOperationException ignore) {
            // eg mHosts instanceof CopyOnWriteArrayList
        }
        this.multihostSupportV2 = new CopyOnWriteArrayList<MultiHostHost>(mhosts);
    }

    /** Returns information about specific host if it is supported. */
    public MultiHostHost getMultihostSupportedHost(final String domain) {
        final List<MultiHostHost> mhosts = getMultiHostSupportV2();
        if (mhosts == null || mhosts.size() == 0) {
            return null;
        }
        for (final MultiHostHost mhost : mhosts) {
            if (mhost.supportsDomain(domain)) {
                return mhost;
            }
        }
        return null;
    }

    public void updateMultihostSupportedHost(final MultiHostHost mhost) {
        final List<MultiHostHost> mhosts = getMultiHostSupportV2();
        if (mhosts == null || mhosts.size() == 0) {
            return;
        }
        if (!mhosts.contains(mhost)) {
            mhosts.add(mhost);
        }
        // this.setProperty(PROPERTY_MULTIHOST_SUPPORT, Property.NULL);
    }

    public static long getTimestampInServerContext(final Browser br, final long timestamp) {
        final long serverTime = br.getCurrentServerTime(-1);
        if (serverTime > 0) {
            return timestamp + (System.currentTimeMillis() - serverTime);
        } else {
            return timestamp;
        }
    }
}
