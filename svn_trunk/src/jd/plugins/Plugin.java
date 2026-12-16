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

import java.awt.event.ActionEvent;
import java.awt.event.ActionListener;
import java.io.File;
import java.io.InputStream;
import java.lang.ref.WeakReference;
import java.net.MalformedURLException;
import java.net.URL;
import java.nio.charset.Charset;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Calendar;
import java.util.Collections;
import java.util.Comparator;
import java.util.EnumSet;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Random;
import java.util.Set;
import java.util.WeakHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import javax.swing.Icon;

import org.appwork.exceptions.WTFException;
import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.JSonMapperException;
import org.appwork.storage.JSonStorage;
import org.appwork.storage.TypeRef;
import org.appwork.storage.config.annotations.LabelInterface;
import org.appwork.storage.simplejson.ParserException;
import org.appwork.uio.CloseReason;
import org.appwork.uio.UIOManager;
import org.appwork.utils.DebugMode;
import org.appwork.utils.Exceptions;
import org.appwork.utils.Hash;
import org.appwork.utils.IO;
import org.appwork.utils.Regex;
import org.appwork.utils.StringUtils;
import org.appwork.utils.encoding.URLEncode;
import org.appwork.utils.logging2.LogInterface;
import org.appwork.utils.logging2.extmanager.LoggerFactory;
import org.appwork.utils.net.HTTPHeader;
import org.appwork.utils.net.httpconnection.HTTPConnectionUtils;
import org.appwork.utils.net.httpconnection.HTTPConnectionUtils.DispositionHeader;
import org.appwork.utils.net.httpconnection.HTTPProxy;
import org.jdownloader.auth.AuthenticationInfo.Type;
import org.jdownloader.auth.Login;
import org.jdownloader.captcha.v2.Challenge;
import org.jdownloader.captcha.v2.challenge.recaptcha.v2.RecaptchaV2Challenge;
import org.jdownloader.captcha.v2.challenge.stringcaptcha.ImageCaptchaChallenge;
import org.jdownloader.captcha.v2.solverjob.SolverJob;
import org.jdownloader.controlling.filter.CompiledFiletypeFilter;
import org.jdownloader.controlling.filter.CompiledFiletypeFilter.CompiledFiletypeExtension;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.dialog.AskForUserAndPasswordDialog;
import org.jdownloader.gui.dialog.AskUsernameAndPasswordDialogInterface;
import org.jdownloader.gui.notify.BasicNotify;
import org.jdownloader.gui.notify.BubbleNotify;
import org.jdownloader.gui.notify.BubbleNotify.AbstractNotifyWindowFactory;
import org.jdownloader.gui.notify.gui.AbstractNotifyWindow;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.images.AbstractIcon;
import org.jdownloader.logging.LogController;
import org.jdownloader.plugins.UserIOProgress;
import org.jdownloader.plugins.components.captchasolver.abstractPluginForCaptchaSolver;
import org.jdownloader.plugins.config.AccountConfigInterface;
import org.jdownloader.plugins.config.PluginConfigInterface;
import org.jdownloader.plugins.config.PluginHost;
import org.jdownloader.plugins.config.PluginJsonConfig;
import org.jdownloader.plugins.controller.LazyPlugin;
import org.jdownloader.plugins.controller.LazyPlugin.FEATURE;
import org.jdownloader.plugins.controller.PluginClassLoader;
import org.jdownloader.plugins.controller.PluginClassLoader.PluginClassLoaderChild;
import org.jdownloader.plugins.controller.UpdateRequiredClassNotFoundException;
import org.jdownloader.plugins.controller.crawler.CrawlerPluginController;
import org.jdownloader.plugins.controller.crawler.LazyCrawlerPlugin;
import org.jdownloader.plugins.controller.host.LazyHostPlugin;
import org.jdownloader.plugins.controller.host.PluginFinder;
import org.jdownloader.settings.staticreferences.CFG_CAPTCHA;
import org.jdownloader.translate._JDT;

import jd.PluginWrapper;
import jd.config.ConfigContainer;
import jd.config.SubConfiguration;
import jd.controlling.accountchecker.AccountChecker.AccountCheckJob;
import jd.controlling.accountchecker.AccountCheckerThread;
import jd.controlling.downloadcontroller.SingleDownloadController;
import jd.controlling.linkchecker.LinkCheckerThread;
import jd.controlling.linkcrawler.CrawledLink;
import jd.controlling.linkcrawler.LinkCrawler;
import jd.controlling.linkcrawler.LinkCrawler.LinkCrawlerGeneration;
import jd.controlling.linkcrawler.LinkCrawlerDeepInspector;
import jd.controlling.linkcrawler.LinkCrawlerThread;
import jd.controlling.reconnect.ipcheck.BalancedWebIPCheck;
import jd.controlling.reconnect.ipcheck.IPCheckException;
import jd.controlling.reconnect.ipcheck.OfflineException;
import jd.http.Browser;
import jd.http.Browser.BrowserException;
import jd.http.BrowserSettingsThread;
import jd.http.ProxySelectorInterface;
import jd.http.StaticProxySelector;
import jd.http.URLConnectionAdapter;
import jd.nutils.SimpleFTP.ENCODING;
import jd.nutils.encoding.Encoding;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.PluginForHost.FILENAME_SOURCE;
import jd.plugins.components.SiteType.SiteTemplate;
import jd.utils.JDUtilities;

/**
 * Diese abstrakte Klasse steuert den Zugriff auf weitere Plugins. Alle Plugins müssen von dieser Klasse abgeleitet werden.
 *
 * Alle Plugins verfügen über einen Event Mechanismus
 */
public abstract class Plugin implements ActionListener {
    public static final HTTPHeader            OPEN_RANGE_REQUEST = new HTTPHeader(HTTPConstants.HEADER_REQUEST_RANGE, "bytes=0-");
    public static final String                HTTP_LINKS_HOST    = "http links";
    public static final String                DIRECT_HTTP_HOST   = "DirectHTTP";
    public static final String                FTP_HOST           = "ftp";
    protected LogInterface                    logger             = LogController.TRASH;
    protected final Map<Challenge<?>, Object> challenges         = new LinkedHashMap<Challenge<?>, Object>();
    private CrawledLink                       currentLink        = null;

    public void setLogger(LogInterface logger) {
        if (logger == null) {
            logger = LogController.TRASH;
        }
        //
        this.logger = logger;
    }

    /** Returns '(?:domain1|domain2)' */
    public static String buildHostsPatternPart(String[] domains) {
        final StringBuilder pattern = new StringBuilder();
        pattern.append("(?:");
        for (int i = 0; i < domains.length; i++) {
            final String domain = domains[i];
            if (i > 0) {
                pattern.append("|");
            }
            pattern.append(Pattern.quote(domain));
        }
        pattern.append(")");
        return pattern.toString();
    }

    public final LazyPlugin<?> getLazy() {
        if (this instanceof PluginForHost) {
            return ((PluginForHost) this).getLazyP();
        } else if (this instanceof PluginForDecrypt) {
            return ((PluginForDecrypt) this).getLazyC();
        } else {
            return null;
        }
    }

    private static WeakHashMap<Plugin, Boolean> DEBUG_CONFIG         = new WeakHashMap<Plugin, Boolean>();
    private final static boolean                DEBUG_CONFIG_ENABLED = LogController.getInstance().isDebugMode();

    @Deprecated
    public SubConfiguration getPluginConfig() {
        final SubConfiguration ret = SubConfiguration.getConfig(getLazy().getDisplayName());
        if (!DEBUG_CONFIG_ENABLED) {
            return ret;
        }
        final boolean logConfigInterface;
        synchronized (DEBUG_CONFIG) {
            if (!DEBUG_CONFIG.containsKey(this)) {
                DEBUG_CONFIG.put(this, Boolean.TRUE);
                logConfigInterface = true;
            } else {
                logConfigInterface = false;
            }
        }
        if (logConfigInterface) {
            logger.info(JSonStorage.serializeToJson(ret.getProperties()));
        }
        return ret;
    }

    public <T extends PluginConfigInterface> T get(Class<T> configInterface) {
        final T ret = PluginJsonConfig.get(getLazy(), configInterface);
        if (!DEBUG_CONFIG_ENABLED) {
            return ret;
        }
        final boolean logConfigInterface;
        synchronized (DEBUG_CONFIG) {
            if (!DEBUG_CONFIG.containsKey(this)) {
                DEBUG_CONFIG.put(this, Boolean.TRUE);
                logConfigInterface = true;
            } else {
                logConfigInterface = false;
            }
        }
        if (logConfigInterface) {
            logger.info(JSonStorage.serializeToJson(ret));
        }
        return ret;
    }

    public Browser createNewBrowserInstance() {
        return new PluginBrowser<Plugin>(this);
    }

    protected String getMappedHost(List<String[]> pluginDomains, String host) {
        for (final String[] domains : pluginDomains) {
            for (final String domain : domains) {
                if (StringUtils.equalsIgnoreCase(host, domain)) {
                    return domains[0];// return first domain = plugin domain = getHost();
                }
            }
        }
        return null;
    }

    private WeakReference<Account> currentAccount = null;

    protected Account setCurrentAccount(final Account account) {
        final Account currentAccount = getCurrentAccount();
        this.currentAccount = (account != null && (currentAccount == null || currentAccount != account)) ? new WeakReference<Account>(account) : null;
        return currentAccount;
    }

    protected Account getCurrentAccount() {
        final Thread thread = Thread.currentThread();
        final WeakReference<Account> currentAccount = this.currentAccount;
        if (currentAccount != null) {
            final Account account = currentAccount.get();
            if (account != null) {
                return account;
            }
        } else if (thread instanceof SingleDownloadController) {
            final Account account = ((SingleDownloadController) thread).getAccount();
            if (account != null && StringUtils.equals(getHost(), account.getHosterByPlugin())) {
                return account;
            }
        } else if (thread instanceof AccountCheckerThread) {
            final AccountCheckJob job = ((AccountCheckerThread) thread).getJob();
            final Account account = job != null ? job.getAccount() : null;
            if (account != null && StringUtils.equals(getHost(), account.getHosterByPlugin())) {
                return account;
            }
        }
        return null;
    }

    public boolean isAccountLoginCaptchaChallenge(final Challenge<?> c) {
        final Boolean isAccountLogin = c.isAccountLogin();
        if (isAccountLogin != null) {
            return isAccountLogin.booleanValue();
        }
        final Account currentAccount = getCurrentAccount();
        if (currentAccount != null && Thread.holdsLock(currentAccount)) {
            // Captcha Challenge while holding lock on account heavily indicates that we're inside account login/check
            return true;
        }
        return false;
    }

    protected boolean looksLikeDownloadableContent(final URLConnectionAdapter urlConnection) {
        return new LinkCrawlerDeepInspector() {
            @Override
            public List<CrawledLink> deepInspect(LinkCrawler lc, LinkCrawlerGeneration generation, Browser br, URLConnectionAdapter urlConnection, CrawledLink link) throws Exception {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
        }.looksLikeDownloadableContent(urlConnection);
    }

    protected static String[] buildAnnotationNames(List<String[]> pluginDomains) {
        final List<String> ret = new ArrayList<String>(pluginDomains.size());
        for (final String[] domains : pluginDomains) {
            ret.add(domains[0]);
        }
        return ret.toArray(new String[0]);
    }

    public String getExtensionFromMimeType(final String contentType) {
        final List<CompiledFiletypeExtension> fileTypeExtensions = CompiledFiletypeFilter.getByMimeType(contentType);
        if (fileTypeExtensions != null && fileTypeExtensions.size() > 0) {
            return fileTypeExtensions.get(0).getExtensionFromMimeType(contentType);
        } else {
            return null;
        }
    }

    public String getExtensionFromMimeType(URLConnectionAdapter connection) {
        return getExtensionFromMimeType(connection.getContentType());
    }

    protected String[] buildSupportedNames(final List<String[]> pluginDomains) {
        for (final String[] domains : pluginDomains) {
            if (StringUtils.equalsIgnoreCase(getHost(), domains[0])) {
                return domains;
            }
        }
        throw new WTFException();
    }

    public abstract String getCrawlerLoggerID(CrawledLink link);

    protected String getBrowserReferrer() {
        final LinkCrawler crawler = getCrawler();
        if (crawler != null) {
            return crawler.getReferrerUrl(getCurrentLink());
        }
        return null;
    }

    public CrawledLink getCurrentLink() {
        return currentLink;
    }

    public void setCurrentLink(CrawledLink currentLink) {
        this.currentLink = currentLink;
    }

    public LogInterface getLogger() {
        return logger;
    }

    protected LinkCrawler getCrawler() {
        if (Thread.currentThread() instanceof LinkCrawlerThread) {
            /* not sure why we have this here? */
            final LinkCrawler ret = ((LinkCrawlerThread) Thread.currentThread()).getCurrentLinkCrawler();
            if (ret != null) {
                return ret;
            }
        }
        return null;
    }

    public boolean isHandlingMultipleHosts() {
        return false;
    }

    public boolean isProxyRotationEnabled(boolean premiumDownload) {
        return !premiumDownload;
    }

    /**
     * Gibt nur den Dateinamen aus der URL extrahiert zurück. Um auf den dateinamen zuzugreifen sollte bis auf Ausnamen immer
     * DownloadLink.getName() verwendet werden
     *
     * @return Datename des Downloads.
     */
    public static String extractFileNameFromURL(final String url) {
        String ret = url;
        if (StringUtils.isEmpty(ret)) {
            return null;
        }
        {
            final int queryIndex = ret.indexOf("?");
            /*
             * cut off get url parameters
             */
            if (queryIndex >= 0) {
                ret = ret.substring(0, queryIndex);
            }
        }
        {
            final int anchorIndex = ret.indexOf("#");
            /* cut off anchor */
            if (anchorIndex >= 0) {
                ret = ret.substring(0, anchorIndex);
            }
        }
        {
            final int fileIndex = Math.max(ret.lastIndexOf("/"), ret.lastIndexOf("\\"));
            /* cut off directory */
            if (fileIndex >= 0) {
                ret = ret.substring(fileIndex + 1);
            }
        }
        ret = URLEncode.decodeURIComponent(ret);
        ret = Encoding.htmlOnlyDecode(ret);
        if (StringUtils.isEmpty(ret)) {
            return null;
        }
        return ret;
    }

    @Deprecated
    public static String getFileNameFromDispositionHeader(final URLConnectionAdapter urlConnection) {
        final DispositionHeader dispositionHeader = parseDispositionHeader(urlConnection);
        if (dispositionHeader != null) {
            return dispositionHeader.getFilename();
        } else {
            return null;
        }
    }

    public static class AutoDispositionHeader extends DispositionHeader {
        private AutoDispositionHeader(String header, String raw, String filename, Charset encoding) {
            super(header, raw, filename, encoding);
        }
    }

    public static List<String[]> decodeURIComponentFindBestEncoding(final String urlCoded, final String... tryEncodings) {
        if (StringUtils.isEmpty(urlCoded)) {
            return null;
        }
        final List<String[]> results = new ArrayList<String[]>();
        final List<String> encodings = new ArrayList<String>(Arrays.asList(new String[] { "UTF-8", "cp1251", "ISO-8859-5", "KOI8-R" }));
        if (tryEncodings != null) {
            for (final String tryEncoding : tryEncodings) {
                if (!encodings.contains(tryEncoding)) {
                    encodings.add(0, tryEncoding);
                }
            }
        }
        for (final String encoding : encodings) {
            try {
                results.add(new String[] { encoding, URLEncode.decodeURIComponent(urlCoded, encoding, true) });
            } catch (final Throwable ignore) {
                ignore.printStackTrace();
            }
        }
        try {
            results.add(new String[] { "US_ASCII", new String(ENCODING.ASCII7BIT.toBytes(urlCoded), "US-ASCII") });
        } catch (final Throwable ignore) {
            ignore.printStackTrace();
        }
        Collections.sort(results, new Comparator<String[]>() {
            private final int compare(int x, int y) {
                return (x < y) ? -1 : ((x == y) ? 0 : 1);
            }

            private final int getWrongEncodingLevel(String string) {
                int ret = 0;
                final String value = string;
                for (int index = 0; index < value.length(); index++) {
                    final char ch = value.charAt(index);
                    final Character.UnicodeBlock block = Character.UnicodeBlock.of(ch);
                    if ('\uFFFD' == ch || '\u2BD1' == ch) {
                        // https://www.fileformat.info/info/unicode/char/fffd/index.htm
                        // https://www.fileformat.info/info/unicode/char/2bd1/index.htm
                        ret++;
                    } else if (Character.UnicodeBlock.LATIN_1_SUPPLEMENT.equals(block)) {
                        // https://www.fileformat.info/info/unicode/block/latin_supplement/index.htm
                        final int type = Character.getType(ch);
                        switch (type) {
                        case Character.UPPERCASE_LETTER:
                        case Character.LOWERCASE_LETTER:
                            // letters are fine, for example https://www.fileformat.info/info/unicode/char/00c2/index.htm
                            break;
                        default:
                            ret++;
                            break;
                        }
                    } else if (Character.UnicodeBlock.BOX_DRAWING.equals(block)) {
                        // https://www.fileformat.info/info/unicode/block/box_drawing/index.htm
                        ret++;
                    }
                }
                return ret;
            }

            @Override
            public final int compare(String o1[], String o2[]) {
                return compare(getWrongEncodingLevel(o1[1]), getWrongEncodingLevel(o2[1]));
            }
        });
        if (results.size() > 0) {
            return results;
        } else {
            return null;
        }
    }

    public DispositionHeader getDispositionHeader(final URLConnectionAdapter urlConnection) {
        return parseDispositionHeader(urlConnection);
    }

    public static DispositionHeader parseDispositionHeader(final URLConnectionAdapter urlConnection) {
        final String contentDisposition = urlConnection.getHeaderField(HTTPConstants.HEADER_RESPONSE_CONTENT_DISPOSITION);
        final DispositionHeader ret = HTTPConnectionUtils.parseDispositionHeader(contentDisposition);
        if (ret == null) {
            return null;
        } else if (ret.getEncoding() != null || StringUtils.isEmpty(ret.getFilename()) || ret.getFilename().indexOf('%') == -1) {
            return ret;
        } else {
            final List<String[]> results = decodeURIComponentFindBestEncoding(ret.getFilename());
            if (results != null && results.size() > 0) {
                final String[] best = results.get(0);
                return new AutoDispositionHeader(ret.getHeader(), ret.getRaw(), best[1], Charset.forName(best[0]));
            } else {
                return ret;
            }
        }
    }

    public static String getFileNameFromURL(final URL url) {
        return extractFileNameFromURL(url.getPath());
    }

    /**
     * Determines file extension, from provided String. <br />
     * Must be a valid URL otherwise failover will be returned <br />
     * This should be more fail proof than getFileNameExtensionFromString
     *
     * @since JD2
     * @author raztoki
     * @throws MalformedURLException
     */
    public static String getFileNameExtensionFromURL(final String url, final String failover) {
        try {
            return getFileNameExtensionFromString(new URL(url).getPath(), failover);
        } catch (final MalformedURLException e) {
            return failover;
        }
    }

    /**
     * Determines file extension, from a provided String. <br />
     * Can be used without a VALID URL, or part url or just filename. <br />
     * Will fix file.exe+junk etc.
     *
     * @since JD2
     * @author raztoki
     */
    public static String getFileNameExtensionFromString(final String filename, final String failover) {
        final String ret = filename != null ? extractFileNameFromURL(filename) : null;
        final int lastIndex = ret != null ? ret.lastIndexOf(".") : -1;
        if (lastIndex >= 0) {
            return ret.substring(lastIndex);
        } else {
            return failover;
        }
    }

    @Deprecated
    public static String getFileNameExtensionFromURL(final String url) {
        return getFileNameExtensionFromURL(url, null);
    }

    public static String getFileNameExtensionFromString(final String filename) {
        return getFileNameExtensionFromString(filename, null);
    }

    public String getPluginVersionHash() {
        final LinkedList<Class<?>> pluginChain = new LinkedList<Class<?>>();
        pluginChain.add(getClass());
        final HashSet<Class<?>> pluginDone = new HashSet<Class<?>>();
        final StringBuilder sb = new StringBuilder();
        sb.append(getHost());
        sb.append(getVersion());
        while (pluginChain.size() > 0) {
            final Class<?> clazz = pluginChain.removeFirst();
            if (clazz == null || !Plugin.class.isAssignableFrom(clazz) || !pluginDone.add(clazz)) {
                continue;
            }
            final HostPlugin hostPlugin;
            final DecrypterPlugin decryptPlugin;
            if ((hostPlugin = clazz.getAnnotation(HostPlugin.class)) != null) {
                sb.append("\r\n");
                sb.append(clazz.getName());
                sb.append(hostPlugin.revision());
            } else if ((decryptPlugin = clazz.getAnnotation(DecrypterPlugin.class)) != null) {
                sb.append("\r\n");
                sb.append(clazz.getName());
                sb.append(decryptPlugin.revision());
            }
            final PluginDependencies pluginDependencies = clazz.getAnnotation(PluginDependencies.class);
            if (pluginDependencies != null) {
                pluginChain.addAll(Arrays.asList(pluginDependencies.dependencies()));
            }
            pluginChain.add(clazz.getSuperclass());
        }
        if (sb.length() > 0) {
            return Hash.getSHA256(sb.toString());
        } else {
            return null;
        }
    }

    /**
     * Obtains filename from Content-Disposition header. If none is there, filename will be obtained from URL.
     *
     * @param urlConnection
     * @return Extracted filename.
     */
    public static String getFileNameFromConnection(final URLConnectionAdapter urlConnection) {
        return getFileNameFromSource(getCurrentActivePlugin(), FILENAME_SOURCE.CONNECTION, null, urlConnection);
    }

    protected static String getFileNameFromSource(Plugin plugin, FILENAME_SOURCE source, DownloadLink link, URLConnectionAdapter con, final String... customValues) {
        if (plugin != null) {
            return plugin.getFileNameFromSource(source, link, con, customValues);
        } else {
            return source.getFilename(null, link, con, customValues);
        }
    }

    protected String getFileNameFromSource(FILENAME_SOURCE source, DownloadLink link, URLConnectionAdapter con, final String... customValues) {
        return source.getFilename(this, link, con, customValues);
    }

    protected String getExtensionFromConnection(URLConnectionAdapter connection) {
        if (connection == null) {
            return null;
        }
        String ret = null;
        final String fileNameFromDispositionHeader = getFileNameFromDispositionHeader(connection);
        if (fileNameFromDispositionHeader != null) {
            ret = getFileNameExtensionFromString(fileNameFromDispositionHeader, null);
        }
        if (ret == null) {
            ret = getExtensionFromMimeType(connection);
        }
        if (ret == null) {
            ret = getFileNameExtensionFromString(connection.getURL().getPath(), null);
        }
        return ret;
    }

    protected String correctOrApplyFileNameExtension(FILENAME_SOURCE source, DownloadLink link, final String fileName, URLConnectionAdapter con, final String... customValues) {
        if (fileName == null) {
            return null;
        }
        switch (source) {
        case FORCED:
            // by default we do not correct forced names
            return fileName;
        case CONNECTION:
            // dummy FILENAME_SOURCE that uses HEADER and URL
            return fileName;
        case HEADER:
            // by default we trust the content-disposition header and do not correct it
            return fileName;
        default:
            return correctOrApplyFileNameExtension(fileName, FILENAME_SOURCE.getCustomExtension(customValues), con);
        }
    }

    protected boolean setFilename(FILENAME_SOURCE source, DownloadLink link, String fileName) {
        if (fileName == null) {
            return false;
        }
        switch (source) {
        case FORCED:
            CrawledLink.setForcedName(link, fileName);
            link.setFinalFileName(fileName);
            return true;
        default:
            link.setFinalFileName(fileName);
            return true;
        }
    }

    protected String fixUglyFilename(final String filenameArg, String newExtension) {
        return filenameArg.replaceFirst("(?i)" + Pattern.quote(newExtension.replace(".", "")) + "$", "").trim();
    }

    public String correctOrApplyFileNameExtension(final String filenameArg, String newExtension, URLConnectionAdapter connection) {
        final String newExtensionParam = newExtension;
        if (connection != null) {
            final String extensionFromConnection = getExtensionFromConnection(connection);
            if (extensionFromConnection != null) {
                newExtension = extensionFromConnection;
            }
        }
        if (filenameArg == null) {
            return null;
        } else if (StringUtils.isEmpty(newExtension)) {
            return filenameArg;
        } else if (!newExtension.startsWith(".")) {
            newExtension = "." + newExtension;
        }
        if (!StringUtils.equalsIgnoreCase(newExtensionParam, newExtension)) {
            // call again with newExtension set
            return correctOrApplyFileNameExtension(filenameArg, newExtension, connection);
        }
        if (StringUtils.endsWithCaseInsensitive(filenameArg, newExtension)) {
            /* Filename already ends with target-extension. */
            return filenameArg;
        }
        final CompiledFiletypeExtension filetypeNew = CompiledFiletypeFilter.getExtensionsFilterInterface(newExtension);
        /* Fix ugly filenames that e.-g. end with " mp4" */
        String filename = fixUglyFilename(filenameArg, newExtension);
        if (false && filename.equals(filenameArg) && filetypeNew != null) {
            // currently disabled to avoid any side effects
            for (int length = 4; length >= 1; length--) {
                final String maybeExtension = new Regex(filename, "[^\\.]([a-zA-Z0-9]{" + length + "})$").getMatch(0);
                final CompiledFiletypeExtension maybeExtensionFileType = CompiledFiletypeFilter.getExtensionsFilterInterface(maybeExtension);
                if (maybeExtensionFileType != null && filetypeNew.isSameExtensionGroup(maybeExtensionFileType)) {
                    // remove extension(without leading dot) of same ExtensionGroup as newExtension
                    filename = filenameArg.replaceFirst("(?i)" + Pattern.quote(maybeExtension) + "$", "").trim();
                    break;
                }
            }
        }
        if (!filename.contains(".")) {
            /* Filename doesn't contain an extension at all -> Add extension to filename. */
            if (allowFileNameExtension(filename, null, filetypeNew)) {
                return filename + newExtension;
            } else {
                logger.info("blocked new extension:" + newExtension + "|" + filetypeNew);
                return filename;
            }
        } else if (filetypeNew == null) {
            /* Unknown new filetype -> Do not touch given filename */
            logger.info("unknown new extension:" + newExtension);
            return filename;
        }
        final int lastIndex = filename.lastIndexOf(".");
        final String currentFileExtension = lastIndex < filename.length() ? filename.substring(lastIndex) : null;
        if (StringUtils.isEmpty(currentFileExtension)) {
            return filename;
        }
        final CompiledFiletypeExtension filetypeOld = CompiledFiletypeFilter.getExtensionsFilterInterface(currentFileExtension);
        if (filetypeOld == null) {
            if (allowFileNameExtension(filename, filetypeOld, filetypeNew)) {
                return filename + newExtension;
            } else {
                logger.info("blocked new extension:" + newExtension + "|" + filetypeNew);
                return filename;
            }
        } else if (filetypeNew.isValidExtension(currentFileExtension)) {
            /* Filename already contains valid/alternative target-extension e.g. webm/mp4 or jpg/jpeg */
            return filename;
        } else if (allowFileNameExtension(filename, filetypeOld, filetypeNew)) {
            final String filenameWithoutExtension = filename.substring(0, lastIndex);
            return filenameWithoutExtension + newExtension;
        } else {
            return filename;
        }
    }

    protected boolean allowFileNameExtension(String filenameOrg, CompiledFiletypeExtension filetypeOld, CompiledFiletypeExtension filetypeNew) {
        if (filetypeOld == null && filetypeNew != null) {
            if (!filenameOrg.contains(".")) {
                // no extension at all
                return !CompiledFiletypeFilter.ExecutableExtensions.EXE.isSameExtensionGroup(filetypeNew);
            } else {
                // unknown extension, only allow Audio/Video/Images
                return allowFileNameExtension(filenameOrg, filetypeNew, filetypeNew);
            }
        } else if (filetypeNew != null) {
            boolean ret = (CompiledFiletypeFilter.VideoExtensions.MP4.isSameExtensionGroup(filetypeOld) || CompiledFiletypeFilter.ImageExtensions.JPG.isSameExtensionGroup(filetypeOld) || CompiledFiletypeFilter.AudioExtensions.MP3.isSameExtensionGroup(filetypeOld)) && filetypeNew.isSameExtensionGroup(filetypeOld);
            ret |= CompiledFiletypeFilter.VideoExtensions.MP4.isSameExtensionGroup(filetypeNew) && hasFeature(FEATURE.VIDEO_STREAMING);
            ret |= CompiledFiletypeFilter.VideoExtensions.MP4.isSameExtensionGroup(filetypeNew) && (hasFeature(FEATURE.REQUIRES_HLS_DOWNLOADS) || hasFeature(FEATURE.REQUIRES_HLS_DOWNLOADS_ONLY));
            ret |= CompiledFiletypeFilter.ImageExtensions.BMP.isSameExtensionGroup(filetypeNew) && hasFeature(FEATURE.IMAGE_HOST);
            ret |= CompiledFiletypeFilter.AudioExtensions.AAC.isSameExtensionGroup(filetypeNew) && hasFeature(FEATURE.AUDIO_STREAMING);
            return ret;
        } else {
            return false;
        }
    }

    public boolean hasFeature(final LazyPlugin.FEATURE feature) {
        if (feature == null) {
            return false;
        }
        final LazyPlugin.FEATURE[] features = getFeatures();
        if (features == null) {
            return false;
        }
        for (int i = 0; i < features.length; i++) {
            if (features[i] == feature) {
                return true;
            }
        }
        return false;
    }

    /**
     * Adds extension to given filename if given filename does not already end with new extension. <br>
     * Do not use this to replace a file extension with another one if you clearly know what to replace with what because this will auto
     * decide whether to replace or append the new extension!
     */
    public String applyFilenameExtension(final String filenameArg, String newExtension) {
        if (filenameArg == null) {
            return null;
        } else if (StringUtils.isEmpty(newExtension)) {
            return filenameArg;
        }
        if (!newExtension.startsWith(".")) {
            newExtension = "." + newExtension;
        }
        if (StringUtils.endsWithCaseInsensitive(filenameArg, newExtension)) {
            /* Filename already contains target-extension. */
            return filenameArg;
        }
        final CompiledFiletypeExtension filetypeNew = CompiledFiletypeFilter.getExtensionsFilterInterface(newExtension);
        /* Fix ugly filenames that e.-g. end with " mp4" */
        String filename = fixUglyFilename(filenameArg, newExtension);
        if (false && filename.equals(filenameArg) && filetypeNew != null) {
            // currently disabled to avoid any side effects
            for (int length = 4; length >= 1; length--) {
                final String maybeExtension = new Regex(filename, "[^\\.]([a-zA-Z0-9]{" + length + "})$").getMatch(0);
                final CompiledFiletypeExtension maybeExtensionFileType = CompiledFiletypeFilter.getExtensionsFilterInterface(maybeExtension);
                if (maybeExtensionFileType != null && filetypeNew.isSameExtensionGroup(maybeExtensionFileType)) {
                    // remove extension(without leading dot) of same ExtensionGroup as newExtension
                    filename = filenameArg.replaceFirst("(?i)" + Pattern.quote(maybeExtension) + "$", "").trim();
                    break;
                }
            }
        }
        if (!filename.contains(".")) {
            /* Filename has no extension at all -> Apply extension */
            return filename + newExtension;
        }
        final int lastIndex = filename.lastIndexOf(".");
        final String currentFileExtension = lastIndex < filename.length() ? filename.substring(lastIndex) : null;
        final CompiledFiletypeExtension filetypeOld = CompiledFiletypeFilter.getExtensionsFilterInterface(currentFileExtension);
        if (filetypeOld == null) {
            /* We don't know the type of the current/old file extension -> No "smart handling" possible -> Apply new extension */
            return filename + newExtension;
        }
        if (filetypeNew != null) {
            if (filetypeNew.isValidExtension(currentFileExtension)) {
                /* Filename already contains valid/alternative target-extension e.g. webm/mp4 or jpg/jpeg */
                return filename;
            } else if (filetypeNew.isSameExtensionGroup(filetypeOld)) {
                /* Same filetype (e.g. old is image, new is image) -> Replace old extension with new extension e.g. .png to .jpg */
                final String filenameWithoutExtension = filename.substring(0, lastIndex);
                return filenameWithoutExtension + newExtension;
            }
        }
        /* Apply new extension */
        return filename + newExtension;
    }

    protected boolean isConnectionOffline(Throwable e) {
        HTTPProxy proxy = null;
        final BrowserException browserException = Exceptions.getInstanceof(e, BrowserException.class);
        if (browserException != null && browserException.getRequest() != null) {
            proxy = browserException.getRequest().getProxy();
        }
        if (proxy == null) {
            final Plugin plugin = getCurrentActivePlugin();
            if (plugin != null) {
                final Browser br;
                if (plugin instanceof PluginForHost) {
                    br = plugin.getBrowser();
                } else if (plugin instanceof PluginForDecrypt) {
                    br = plugin.getBrowser();
                } else {
                    br = null;
                }
                if (br != null && br.getRequest() != null) {
                    proxy = br.getRequest().getProxy();
                }
            }
        }
        final ProxySelectorInterface proxySelector;
        if (proxy != null) {
            proxySelector = new StaticProxySelector(proxy);
        } else {
            proxySelector = BrowserSettingsThread.getThreadProxySelector();
        }
        final BalancedWebIPCheck onlineCheck = new BalancedWebIPCheck(proxySelector);
        try {
            onlineCheck.getExternalIP();
        } catch (final OfflineException e2) {
            return true;
        } catch (final IPCheckException e2) {
        }
        return false;
    }

    public boolean isAbort() {
        final Thread currentThread = Thread.currentThread();
        if (currentThread instanceof SingleDownloadController) {
            final SingleDownloadController sdc = (SingleDownloadController) currentThread;
            return sdc.isAborting() || currentThread.isInterrupted();
        }
        return currentThread.isInterrupted();
    }

    /**
     * Show a USername + password dialog
     *
     * @param link
     * @return
     * @throws PluginException
     */
    protected Login requestLogins(String message, String realm, DownloadLink link) throws PluginException {
        if (message == null) {
            message = _JDT.T.Plugin_requestLogins_message();
        }
        final UserIOProgress prg = new UserIOProgress(message);
        prg.setProgressSource(this);
        prg.setDisplayInProgressColumnEnabled(false);
        try {
            link.addPluginProgress(prg);
            final AskUsernameAndPasswordDialogInterface handle = UIOManager.I().show(AskUsernameAndPasswordDialogInterface.class, new AskForUserAndPasswordDialog(message, link));
            if (handle.getCloseReason() == CloseReason.OK) {
                final String password = handle.getPassword();
                if (StringUtils.isEmpty(password)) {
                    throw new PluginException(LinkStatus.ERROR_RETRY, _JDT.T.plugins_errors_wrongpassword());
                }
                final String username = handle.getUsername();
                if (StringUtils.isEmpty(username)) {
                    throw new PluginException(LinkStatus.ERROR_RETRY, _JDT.T.plugins_errors_wrongusername());
                }
                final Type type;
                if (StringUtils.startsWithCaseInsensitive(link.getPluginPatternMatcher(), "ftp")) {
                    type = Type.FTP;
                } else {
                    type = Type.HTTP;
                }
                return new Login(type, realm, link.getHost(), username, password, false) {
                    @Override
                    public boolean isRememberSelected() {
                        return handle.isRememberSelected();
                    }
                };
            } else {
                throw new PluginException(LinkStatus.ERROR_FATAL, _JDT.T.plugins_errors_wrongpassword());
            }
        } finally {
            link.removePluginProgress(prg);
        }
    }

    private volatile ConfigContainer config;
    protected Browser                br = null;

    public Plugin() {
    }

    @Deprecated
    public Plugin(final PluginWrapper wrapper) {
    }

    public void actionPerformed(final ActionEvent e) {
        return;
    }

    /**
     * Hier wird geprüft, ob das Plugin diesen Text oder einen Teil davon handhaben kann. Dazu wird einfach geprüft, ob ein Treffer des
     * Patterns vorhanden ist.
     *
     * @param data
     *            der zu prüfende Text
     * @return wahr, falls ein Treffer gefunden wurde.
     */
    public boolean canHandle(final String data) {
        if (data != null) {
            final Matcher matcher = getMatcher();
            synchronized (matcher) {
                try {
                    if (matcher.reset(data).find()) {
                        final int matchLength = matcher.end() - matcher.start();
                        return matchLength > 0;
                    }
                } finally {
                    matcher.reset("");
                }
            }
        }
        return false;
    }

    public static enum PluginEnvironment {
        UNKNOWN,
        DOWNLOAD,
        CRAWLER,
        LINK_CHECK,
        /* TODO: Implement CAPTCHA_SOLVING */
        CAPTCHA_SOLVING,
        ACCOUNT_CHECK;

        public boolean isCurrentPluginEnvironment() {
            return this == getPluginEnvironment();
        }

        private static LazyPlugin<?> getLazyPlugin(Plugin plugin) {
            if (plugin == null) {
                return null;
            }
            return plugin.getLazy();
        }

        public static PluginEnvironment getPluginEnvironment() {
            final Thread thread = Thread.currentThread();
            if (thread instanceof SingleDownloadController) {
                final LazyPlugin<?> downloadPlugin = getLazyPlugin(((SingleDownloadController) thread).getDownloadLinkCandidate().getCachedAccount().getPlugin());
                final LazyPlugin<?> defaultPlugin = getLazyPlugin(((SingleDownloadController) thread).getDownloadLink().getDefaultPlugin());
                if (defaultPlugin != null && defaultPlugin.equals(downloadPlugin)) {
                    /* default/original download */
                    return PluginEnvironment.DOWNLOAD;
                }
                final LazyPlugin<?> processingPlugin = getLazyPlugin(((SingleDownloadController) thread).getProcessingPlugin());
                if (defaultPlugin != null && defaultPlugin.equals(processingPlugin)) {
                    /* multihoster link check (link check before multihoster download) */
                    return PluginEnvironment.LINK_CHECK;
                }
                /* multihoster download */
                return PluginEnvironment.DOWNLOAD;
            } else if (thread instanceof LinkCrawlerThread) {
                return PluginEnvironment.CRAWLER;
            } else if (thread instanceof LinkCheckerThread) {
                return PluginEnvironment.LINK_CHECK;
            } else if (thread instanceof AccountCheckerThread) {
                return PluginEnvironment.ACCOUNT_CHECK;
            } else {
                return PluginEnvironment.UNKNOWN;
            }
        }

        public Plugin getCurrentPlugin() {
            final Thread thread = Thread.currentThread();
            if (thread instanceof SingleDownloadController) {
                return ((SingleDownloadController) thread).getProcessingPlugin();
            } else if (thread instanceof LinkCrawlerThread) {
                return ((LinkCrawlerThread) thread).getCurrentPlugin();
            } else if (thread instanceof LinkCheckerThread) {
                return ((LinkCheckerThread) thread).getPlugin();
            } else if (thread instanceof AccountCheckerThread) {
                return ((AccountCheckerThread) thread).getPlugin();
            } else {
                return null;
            }
        }
    }

    protected final PluginEnvironment getPluginEnvironment() {
        return PluginEnvironment.getPluginEnvironment();
    }

    public abstract Matcher getMatcher();

    public void clean() {
        while (pluginInstances.size() > 0) {
            try {
                final Plugin plugin = pluginInstances.remove(0);
                if (plugin != null) {
                    plugin.clean();
                }
            } catch (final Throwable e) {
                logger.log(e);
            }
        }
        this.parent = null;
        currentAccount = null;
        try {
            cleanupChallenges();
        } finally {
            br = null;
        }
    }

    public <T> T restoreFromString(final String json, final TypeRef<T> typeRef) {
        if (TypeRef.HASHMAP == typeRef || TypeRef.LIST == typeRef || TypeRef.OBJECT == typeRef || TypeRef.MAP == typeRef) {
            try {
                if (json == null) {
                    return null;
                } else {
                    if (Class.forName("org.appwork.storage.simplejson.JSonParser", false, getClass().getClassLoader()) != null) {
                        return (T) new MinimalMemoryJSonParser(json).parse();
                    }
                }
            } catch (ParserException e) {
                throw new JSonMapperException(e);
            } catch (Throwable e) {
                logger.log(e);
            }
        }
        return JSonStorage.restoreFromString(json, typeRef);
    }

    public CrawledLink convert(final DownloadLink link) {
        return new CrawledLink(link);
    }

    /**
     * Gibt das Konfigurationsobjekt der Instanz zurück. Die Gui kann daraus Dialogelement zaubern
     *
     * @return gibt die aktuelle Configuration Instanz zurück
     */
    public ConfigContainer getConfig() {
        if (this.config != null) {
            return config;
        }
        synchronized (this) {
            if (this.config != null) {
                return config;
            }
            this.config = new ConfigContainer(null) {
                private static final long serialVersionUID = -30947319320765343L;

                /**
                 * we dont have to catch icon until it is really needed
                 */
                @Override
                public Icon getIcon() {
                    return new AbstractIcon(IconKey.ICON_WARNING, 16);
                }

                @Override
                public String getTitle() {
                    return getHost();
                }
            };
        }
        return config;
    }

    public boolean hasConfig() {
        final ConfigContainer lconfig = config;
        if (lconfig != null && lconfig.getEntries() != null && lconfig.getEntries().size() > 0) {
            return true;
        }
        return getConfigInterface() != null;
    }

    @Deprecated
    protected boolean hasOldConfigContainer() {
        final ConfigContainer lconfig = config;
        return lconfig != null && lconfig.getEntries() != null && lconfig.getEntries().size() > 0;
    }

    /**
     * Liefert den Anbieter zurück, für den dieses Plugin geschrieben wurde
     *
     * @return Der unterstützte Anbieter
     */
    public abstract String getHost();

    public File getLocalCaptchaFile() {
        return this.getLocalCaptchaFile(".jpg");
    }

    /**
     * Returns the time in ms until a captcha request times out. this can be different for every plugin.
     *
     *
     * @return
     */
    public int getChallengeTimeout(Challenge<?> challenge) {
        return CFG_CAPTCHA.CFG.getDefaultChallengeTimeout();
    }

    public boolean keepAlive(Challenge<?> challenge) {
        if (challenge != null && challenge instanceof RecaptchaV2Challenge) {
            return true;
        } else {
            return false;
        }
    }

    protected Browser getCaptchaBrowser(Browser br) {
        final Browser ret;
        if (br != null) {
            ret = br.cloneBrowser();
        } else {
            ret = createNewBrowserInstance();
        }
        ret.getHeaders().put("Accept", "image/png,image/*;q=0.8,*/*;q=0.5");
        ret.getHeaders().put("Cache-Control", null);
        return ret;
    }

    protected File getCaptchaImage(final String captchaAddress) throws Exception {
        if (captchaAddress == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        if (StringUtils.startsWithCaseInsensitive(captchaAddress, "data:")) {
            final String imageType = new Regex(captchaAddress, "data:image/([^;]*)").getMatch(0);
            if (imageType == null || !imageType.matches("(?i)^(png|jpe?g|gif)$")) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            final File captchaFile = this.getLocalCaptchaFile("." + imageType);
            final InputStream is = IO.dataUrlToInputStream(captchaAddress);
            try {
                IO.writeToFile(captchaFile, IO.readStream(-1, is));
            } finally {
                is.close();
            }
            return captchaFile;
        }
        final File captchaFile = this.getLocalCaptchaFile();
        final Browser brc = getCaptchaBrowser(br);
        brc.getDownload(captchaFile, captchaAddress);
        return captchaFile;
    }

    /**
     * Gibt die Datei zurück in die der aktuelle captcha geladen werden soll.
     *
     * @param plugin
     * @return Gibt einen Pfad zurück der für die nächste Captchadatei reserviert ist
     */
    public File getLocalCaptchaFile(String extension) {
        if (StringUtils.isEmpty(extension)) {
            extension = ".jpg";
        } else if (!extension.startsWith(".")) {
            extension = "." + extension;
        }
        final Calendar calendar = Calendar.getInstance();
        final String date = String.format(Locale.ROOT, "%1$td.%1$tm.%1$tY_%1$tH.%1$tM.%1$tS.", calendar) + new Random().nextInt(999);
        final File dest = JDUtilities.getResourceFile("captchas/" + this.getHost() + "_" + date + extension, true);
        return dest;
    }

    /**
     * Ein regulärer Ausdruck, der anzeigt, welche Links von diesem Plugin unterstützt werden
     *
     * @return Ein regulärer Ausdruck
     * @see Pattern
     */
    public abstract Pattern getSupportedLinks();

    /**
     * Liefert die Versionsbezeichnung dieses Plugins zurück
     *
     * @return Versionsbezeichnung
     */
    public abstract long getVersion();

    /**
     * Initialisiert das Plugin vor dem ersten Gebrauch
     */
    public void init() {
    }

    /**
     * Can be overridden, to return a descriptio of the hoster, or a short help forit's settings
     *
     * @return
     */
    public String getDescription() {
        return null;
    }

    public boolean pluginAPI(String function, Object input, Object output) throws Exception {
        return false;
    }

    private WeakReference<PluginConfigPanelNG> configPanel = null;

    public PluginConfigPanelNG getConfigPanel() {
        PluginConfigPanelNG panel = configPanel == null ? null : configPanel.get();
        if (panel == null) {
            panel = createConfigPanel();
            configPanel = new WeakReference<PluginConfigPanelNG>(panel);
        }
        return panel;
    }

    protected PluginConfigPanelNG createConfigPanel() {
        if (getConfigInterface() != null) {
            PluginConfigPanelNG ret = new PluginConfigPanelNG() {
                @Override
                public void updateContents() {
                }

                @Override
                public void save() {
                }
            };
            return ret;
        }
        return null;
    }

    public Class<? extends PluginConfigInterface> getConfigInterface() {
        for (final Class<?> cls : getClass().getClasses()) {
            if (!PluginConfigInterface.class.isAssignableFrom(cls)) {
                continue;
            }
            if (AccountConfigInterface.class.isAssignableFrom(cls)) {
                continue;
            }
            final PluginHost anno = cls.getAnnotation(PluginHost.class);
            if (anno != null && DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
                final org.jdownloader.plugins.config.Type pluginType;
                if (Plugin.this instanceof abstractPluginForCaptchaSolver) {
                    pluginType = org.jdownloader.plugins.config.Type.CAPTCHA;
                } else if (Plugin.this instanceof PluginForDecrypt) {
                    pluginType = org.jdownloader.plugins.config.Type.CRAWLER;
                } else if (Plugin.this instanceof PluginForHost) {
                    pluginType = org.jdownloader.plugins.config.Type.HOSTER;
                } else {
                    pluginType = null;
                }
                if (!StringUtils.equals(anno.host(), getHost())) {
                    LogController.CL(true).log(new Exception("Please check:" + cls + "|host missmatch:" + anno.host() + "!=" + getHost()));
                }
                if (pluginType != null && pluginType != anno.type()) {
                    LogController.CL(true).log(new Exception("Please check:" + cls + "|type missmatch:" + anno.type() + "!=" + pluginType));
                }
            }
            return (Class<? extends PluginConfigInterface>) cls;
        }
        return null;
    }

    public boolean isProxyRotationEnabledForLinkCrawler() {
        // if (AccountController.getInstance().hasAccounts(plg.getHost())) {
        // rly? are there many crawler that require an account?
        return true;
    }

    /**
     * used to disable site testing, for instance names reference is invalid domain (just a place holder). dummyplugins etc.
     *
     * @since JD2
     * @author raztoki
     * @return
     */
    public Boolean siteTesterDisabled() {
        return null;
    }

    /**
     * So plugins can override when one partular site changes away from template defaults. one needs to override.
     *
     * @since JD2
     * @author raztoki
     * @param siteTemplate
     * @param plugin
     * @param br
     * @return
     */
    public Boolean siteTester(final SiteTemplate siteTemplate, final Plugin plugin, final Browser br) {
        return SiteTester.siteTester(siteTemplate, plugin, br);
    }

    /**
     * sets the SiteTemplate defination.
     *
     * @since JD2
     * @author raztoki
     * @return
     */
    public SiteTemplate siteTemplateType() {
        return null;
    }

    /**
     * Used when names url entry contains multiple (sub\.)?domains within URLs. This allows us to return all supported domains.
     *
     * @since JD2
     * @author raztoki
     * @return
     */
    public String[] siteSupportedNames() {
        return new String[] { getHost() };
    }

    /**
     * extends siteSuportedNames, but allows you to set path, so that siteTemplateConfirmation test is done on the correct URL. Useful when
     * site runs many services on a single domain, but have different base paths for each.
     *
     * @since JD2
     * @author raztoki
     * @return
     */
    public String siteSupportedPath() {
        return null;
    }

    /**
     * returns a unmodifiiable List of all challenges done so far in this plugin
     *
     * @return
     */
    public List<Challenge<?>> getChallenges() {
        synchronized (challenges) {
            return Collections.unmodifiableList(new ArrayList<Challenge<?>>(challenges.keySet()));
        }
    }

    public Challenge<?> getLastestChallengeResponse() {
        synchronized (challenges) {
            return new LinkedList<Challenge<?>>(challenges.keySet()).peekLast();
        }
    }

    /**
     * returns the current challenge round. if there has been 1 captcha so far, this will return 1
     */
    public int getChallengeRound() {
        synchronized (challenges) {
            return challenges.size();
        }
    }

    /**
     * adds a challenge that has been used in this plugin
     *
     * @param challenge
     */
    public synchronized int addChallenge(Challenge<?> challenge) {
        synchronized (challenges) {
            if (challenges.containsKey(challenge)) {
                return challenges.size();
            }
            challenges.put(challenge, null);
            return challenges.size() - 1;
        }
    }

    /**
     * Tells the captcha solvers that the answers of all captchas of this plugin were wrong (e.g. because the host rejected them), so that
     * they can e.g. refund the solving. <br>
     * Every plugin instance has its own challenge list. Captchas can also be solved by child plugin instances (e.g. a crawler that uses a
     * hoster plugin instance, see {@link #setParentPlugin(Plugin)}), their challenges are not part of the challenge list of this plugin.
     * Therefore the call is passed on to all child instances (recursively) first.
     */
    public void invalidateLastChallengeResponse() {
        /* Children first: Their challenges are stored in their own list, not in the one of this plugin. */
        for (Plugin plugin : pluginInstances) {
            plugin.invalidateLastChallengeResponse();
        }
        final List<Challenge<?>> challenges = getChallenges();
        if (challenges == null || challenges.size() == 0) {
            return;
        }
        for (final Challenge<?> challenge : challenges) {
            final SolverJob<?> job = challenge.getJob();
            if (job != null) {
                job.invalidate();
            }
        }
    }

    protected PluginForHost getNewPluginForHostInstance(final String host) throws PluginException {
        final PluginFinder pluginFinder = new PluginFinder(getLogger());
        final LazyHostPlugin lazyHostPlugin = pluginFinder._assignHost(host);
        if (lazyHostPlugin != null) {
            return getNewPluginInstance(lazyHostPlugin);
        } else {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Could not find PluginForHost:" + host);
        }
    }

    protected PluginForDecrypt getNewPluginForDecryptInstance(final String host) throws PluginException {
        final LazyCrawlerPlugin lazyCrawlerPlugin = CrawlerPluginController.getInstance().get(host);
        if (lazyCrawlerPlugin != null) {
            final PluginForDecrypt ret = getNewPluginInstance(lazyCrawlerPlugin);
            if (this instanceof PluginForDecrypt) {
                ret.setCrawler(((PluginForDecrypt) this).getCrawler());
                ret.setLinkCrawlerGeneration(((PluginForDecrypt) this).getLinkCrawlerGeneration());
            } else if (Thread.currentThread() instanceof LinkCrawlerThread) {
                final LinkCrawlerThread lct = ((LinkCrawlerThread) Thread.currentThread());
                ret.setCrawler(lct.getCurrentLinkCrawler());
                ret.setLinkCrawlerGeneration(lct.getLinkCrawlerGeneration());
            }
            if (ret.getCrawler() == null) {
                ret.setCrawler(new LinkCrawler(false, true));
            }
            return ret;
        } else {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Could not find PluginForDecrypt:" + host);
        }
    }

    protected final CopyOnWriteArrayList<Plugin> pluginInstances = new CopyOnWriteArrayList<Plugin>();

    public void setBrowser(Browser br) {
        this.br = br;
    }

    public Browser getBrowser() {
        return br;
    }

    protected <T> T getNewPluginInstance(final LazyPlugin<?> lazyPlugin) throws PluginException {
        return getNewPluginInstance(lazyPlugin, PluginClassLoader.getThreadPluginClassLoaderChild());
    }

    private WeakReference<Plugin> parent = null;

    private void setParentPlugin(Plugin parentPlugin) {
        if (parentPlugin != null && parentPlugin != this) {
            parentPlugin.pluginInstances.add(0, this);
            this.parent = new WeakReference<Plugin>(parentPlugin);
        } else {
            this.parent = null;
        }
    }

    protected Plugin getParentPlugin() {
        final WeakReference<Plugin> parent = this.parent;
        if (parent != null) {
            return parent.get();
        }
        return null;
    }

    public static <T> T getNewPluginInstance(final Plugin parentPlugin, final LazyPlugin<?> lazyPlugin, PluginClassLoaderChild classLoader) throws PluginException {
        if (lazyPlugin != null) {
            try {
                final Plugin plugin = lazyPlugin.newInstance(classLoader, false);
                if (classLoader != null) {
                    if (parentPlugin != null) {
                        plugin.setParentPlugin(parentPlugin);
                        plugin.setLogger(parentPlugin.getLogger());
                        plugin.setBrowser(parentPlugin.getBrowser());
                    }
                    plugin.init();
                }
                return (T) plugin;
            } catch (UpdateRequiredClassNotFoundException e) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to create new instanceof:" + lazyPlugin, e);
            }
        } else {
            throw new IllegalArgumentException();
        }
    }

    protected <T> T getNewPluginInstance(final LazyPlugin<?> lazyPlugin, PluginClassLoaderChild classLoader) throws PluginException {
        return getNewPluginInstance(this, lazyPlugin, classLoader);
    }

    public static Plugin getCurrentActivePlugin() {
        final Thread thread = Thread.currentThread();
        if (thread instanceof SingleDownloadController) {
            final Plugin plugin = ((SingleDownloadController) thread).getProcessingPlugin();
            if (plugin != null) {
                return plugin;
            } else {
                return ((SingleDownloadController) thread).getDownloadLinkCandidate().getCachedAccount().getPlugin();
            }
        } else if (thread instanceof AccountCheckerThread) {
            final AccountCheckJob job = ((AccountCheckerThread) thread).getJob();
            if (job != null) {
                return job.getAccount().getPlugin();
            } else {
                return null;
            }
        } else if (thread instanceof LinkCheckerThread) {
            return ((LinkCheckerThread) thread).getPlugin();
        } else if (thread instanceof LinkCrawlerThread) {
            final Object owner = ((LinkCrawlerThread) thread).getCurrentOwner();
            if (owner instanceof Plugin) {
                return (Plugin) owner;
            } else {
                return null;
            }
        } else {
            return null;
        }
    }

    public synchronized void cleanupChallenges() {
        final List<Challenge<?>> challenges;
        synchronized (Plugin.this.challenges) {
            challenges = getChallenges();
            Plugin.this.challenges.clear();
        }
        if (challenges == null || challenges.size() == 0) {
            return;
        }
        for (final Challenge<?> challenge : challenges) {
            try {
                challenge.cleanup();
            } catch (Throwable e) {
                final LogInterface logger = getLogger();
                if (logger != null) {
                    logger.log(e);
                } else {
                    LoggerFactory.getDefaultLogger().log(e);
                }
            }
        }
    }

    /**
     * Tells the captcha solver that the answer of the latest captcha of this plugin was correct (e.g. because the process went on
     * successfully), so that it can e.g. confirm the solving. <br>
     * Every plugin instance has its own challenge list. Captchas can also be solved by child plugin instances (e.g. a crawler that uses a
     * hoster plugin instance, see {@link #setParentPlugin(Plugin)}), their challenges are not part of the challenge list of this plugin.
     * Therefore the call is passed on to all child instances (recursively), each one validates its own latest challenge.
     */
    public void validateLastChallengeResponse() {
        /* Children first: Their challenges are stored in their own list, not in the one of this plugin. */
        for (Plugin plugin : pluginInstances) {
            plugin.validateLastChallengeResponse();
        }
        final Challenge<?> last = getLastestChallengeResponse();
        if (last == null) {
            return;
        }
        final SolverJob<?> job = last.getJob();
        if (job != null) {
            job.validate();
        }
    }

    /** The reason why a captcha cannot be refreshed, see {@link Plugin#getChallengeRefreshVeto(Challenge)}. */
    public static enum ChallengeRefreshVeto implements LabelInterface {
        /** Login captchas (account check) cannot be refreshed. */
        REFRESH_LOGIN_CAPTCHA_NOT_ALLOWED {
            @Override
            public String getLabel() {
                return _GUI.T.AbstractCaptchaDialog_refreshDisabledLogin_tooltip();
            }
        },
        /**
         * The captcha was requested during the linkcheck. Plugins should not do that, so nobody waits for a refresh there: A refresh would
         * not create a new challenge.
         */
        REFRESH_LINKCHECK_NOT_ALLOWED {
            @Override
            public String getLabel() {
                return _GUI.T.AbstractCaptchaDialog_refreshDisabledLinkcheck_tooltip();
            }
        },
        /** This type of captcha cannot be refreshed, e.g. because it is not an image captcha. */
        REFRESH_CAPTCHA_TYPE_NOT_ALLOWED {
            @Override
            public String getLabel() {
                return _GUI.T.AbstractCaptchaDialog_refreshDisabledCaptchaType_tooltip();
            }
        },
        /** The captcha has been refreshed too often already, e.g. thrown by plugin that "knows" that a refresh is no longer possible */
        REFRESH_LIMIT_REACHED {
            @Override
            public String getLabel() {
                return _GUI.T.AbstractCaptchaDialog_refreshDisabledLimit_tooltip();
            }
        },
        NONE {
            @Override
            public String getLabel() {
                return null;
            }
        };
    }

    public ChallengeRefreshVeto getChallengeRefreshVeto(final Challenge<?> challenge) {
        if (challenge == null) {
            return ChallengeRefreshVeto.REFRESH_CAPTCHA_TYPE_NOT_ALLOWED;
        }
        if (isAccountLoginCaptchaChallenge(challenge)) {
            // TODO: why not also allow refresh for logins?
            /**
             * 2026-11-05: psp <br>
             * Do not allow refresh for login captchas because: <br>
             * 1. Mostly that will be interactive captchas anyways. <br>
             * 2. Every refresh could trigger a fresh login (fetchAccountInfo) attempt (re-send login credentials) which could allow the
             * user to easily get his account temp banned. <br>
             * 3. Not sure how retry + adding an account for the first time (modal add account dialog) would play together.
             */
            return ChallengeRefreshVeto.REFRESH_LOGIN_CAPTCHA_NOT_ALLOWED;
        }
        if (challenge.isCreatedInsideLinkChecker()) {
            /*
             * Captchas should be avoided during the linkcheck (see PluginForHost#handleCaptchaChallenge): There is no retry for a refresh.
             */
            return ChallengeRefreshVeto.REFRESH_LINKCHECK_NOT_ALLOWED;
        }
        /* 2025-11-05: Only alow refresh for image captchas. */
        if (!(challenge instanceof ImageCaptchaChallenge)) {
            return ChallengeRefreshVeto.REFRESH_CAPTCHA_TYPE_NOT_ALLOWED;
        }
        return ChallengeRefreshVeto.NONE;
    }

    public FEATURE[] getFeatures() {
        return new FEATURE[0];
    }

    public boolean hasChallengeResponse() {
        return getChallengeRound() > 0;
    }

    /*
     * Returns list of expected captcha types. <br> Returns null or empty list if no captcha is expected.
     */
    public CAPTCHA_TYPE[] getExpectedCaptchaTypes() {
        return null;
    }

    /**
     * Returns the result of {@link #getExpectedCaptchaTypes()} as Set. Used as default for the link specific variants in
     * {@link PluginForHost} and {@link PluginForDecrypt}. <br>
     * Returns null if no captcha is expected.
     */
    protected final Set<CAPTCHA_TYPE> getExpectedCaptchaTypesAsSet() {
        final CAPTCHA_TYPE[] types = getExpectedCaptchaTypes();
        if (types == null || types.length == 0) {
            return null;
        }
        final Set<CAPTCHA_TYPE> ret = EnumSet.noneOf(CAPTCHA_TYPE.class);
        ret.addAll(Arrays.asList(types));
        return ret;
    }

    protected void displayBubbleNotification(final String title, final String text) {
        displayBubbleNotification(title, text, new AbstractIcon(IconKey.ICON_INFO, 32));
    }

    /**
     * Displays a BubbleNotification. <br>
     * Plugins which are expected to use this function should return LazyPlugin.FEATURE of type BUBBLE_NOTIFICATION. <br>
     * Any plugin can try to display a BubbleNotification but upper handling may decide not to display it depending on user settings. <br>
     * Examples of Plugins using this functionality: RedditComCrawler, TwitterComCrawler, HighWayCore
     */
    protected void displayBubbleNotification(final String title, final String text, final Icon icon) {
        // TODO: add AbstractBubbleSupport
        BubbleNotify.getInstance().show(new AbstractNotifyWindowFactory() {
            @Override
            public AbstractNotifyWindow<?> buildAbstractNotifyWindow() {
                return new BasicNotify(title, text, icon == null ? new AbstractIcon(IconKey.ICON_INFO, 32) : icon);
            }
        });
    }
}