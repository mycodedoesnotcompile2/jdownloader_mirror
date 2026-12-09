//    jDownloader - Downloadmanager
//    Copyright (C) 2009  JD-Team support@jdownloader.org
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
package jd.plugins.hoster;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.net.MalformedURLException;
import java.net.URL;
import java.net.URLDecoder;
import java.nio.ByteBuffer;
import java.nio.ByteOrder;
import java.security.SecureRandom;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.Iterator;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import java.util.function.IntUnaryOperator;
import java.util.regex.Pattern;

import jd.PluginWrapper;
import jd.controlling.AccountController;
import jd.http.Browser;
import jd.http.Cookies;
import jd.http.Request;
import jd.http.URLConnectionAdapter;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.plugins.Account;
import jd.plugins.Account.AccountType;
import jd.plugins.AccountInfo;
import jd.plugins.AccountInvalidException;
import jd.plugins.AccountRequiredException;
import jd.plugins.AccountUnavailableException;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.Plugin;
import jd.plugins.PluginDependencies;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;
import jd.plugins.components.PluginJSonUtils;
import jd.plugins.decrypter.XHamsterGallery;

import org.appwork.storage.JSonMapperException;
import org.appwork.storage.JSonStorage;
import org.appwork.storage.TypeRef;
import org.appwork.utils.DebugMode;
import org.appwork.utils.StringUtils;
import org.appwork.utils.encoding.URLEncode;
import org.appwork.utils.formatter.SizeFormatter;
import org.appwork.utils.formatter.TimeFormatter;
import org.appwork.utils.parser.UrlQuery;
import org.jdownloader.captcha.v2.challenge.recaptcha.v2.CaptchaHelperHostPluginRecaptchaV2;
import org.jdownloader.downloader.hls.HLSDownloader;
import org.jdownloader.downloader.hls.M3U8Playlist;
import org.jdownloader.plugins.components.config.XhamsterConfig;
import org.jdownloader.plugins.components.config.XhamsterConfig.PreferredFormat;
import org.jdownloader.plugins.components.config.XhamsterConfig.PremiumDownloadMode;
import org.jdownloader.plugins.components.hls.HlsContainer;
import org.jdownloader.plugins.config.PluginJsonConfig;
import org.jdownloader.plugins.controller.LazyPlugin;
import org.jdownloader.scripting.JavaScriptEngineFactory;

@HostPlugin(revision = "$Revision: 54292 $", interfaceVersion = 3, names = {}, urls = {})
@PluginDependencies(dependencies = { XHamsterGallery.class })
public class XHamsterCom extends PluginForHost {
    public XHamsterCom(PluginWrapper wrapper) {
        super(wrapper);
        /* Actually only free accounts are supported */
        this.enablePremium("https://" + domain_premium + "/join");
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        prepBr(this, br);
        return br;
    }

    public static void prepBr(final Plugin plugin, final Browser br) {
        /* Set some cookies on all supporte free domains. */
        for (final String[] domains : getPluginDomains()) {
            for (final String domain : domains) {
                br.setCookie(domain, "lang", "en");
                br.setCookie(domain, "playerVer", "old");
                br.setCookie(domain, "video_titles_translation", "0");
            }
        }
        /* Set cookies on premium domains */
        for (final String domain : new String[] { "xhamsterpremium.com", "faphouse.com" }) {
            br.setCookie(domain, "locale", "en");
            br.setCookie(domain, "translate-video-titles", "0");
        }
        /**
         * 2022-07-22: Workaround for possible serverside bug: </br> In some countries, xhamster seems to redirect users to xhamster2.com.
         * </br> If those users send an Accept-Language header of "de,en-gb;q=0.7,en;q=0.3" they can get stuck in a redirect-loop between
         * deu.xhamster3.com and deu.xhamster3.com. </br> See initial report: https://board.jdownloader.org/showthread.php?t=91170
         */
        final String acceptLanguage = "en-gb;q=0.7,en;q=0.3";
        br.setAcceptLanguage(acceptLanguage);
        br.getHeaders().put("Accept-Language", acceptLanguage);
        /* 2023-08-29: They've started to block older user agents. */
        br.getHeaders().put("User-Agent", "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/131.0.0.0 Safari/537.36");
        br.setAllowedResponseCodes(new int[] { 400, 410, 423, 452 });
        br.setFollowRedirects(true);
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.XXX };
    }

    /** Make sure this is the same in classes XHamsterCom and XHamsterGallery! */
    private static List<String[]> getPluginDomains() {
        return XHamsterGallery.getPluginDomains();
    }

    public static String[] getDeadDomains() {
        /* Add dead domains here so plugin can correct domain in added URL if it is a dead domain. */
        return new String[] { "gold.xhamsterpremium.com", "xhamsterpremium.com", "airportxh.life" };
    }

    public static String[] getAnnotationNames() {
        return buildAnnotationNames(getPluginDomains());
    }

    @Override
    public String[] siteSupportedNames() {
        return buildSupportedNames(getPluginDomains());
    }

    public static String[] getAnnotationUrls() {
        return buildAnnotationUrls(getPluginDomains());
    }

    public static String[] buildAnnotationUrls(final List<String[]> pluginDomains) {
        final List<String> ret = new ArrayList<String>();
        final String domainPart = "https?://(?:[a-z0-9\\-]+\\.)?";
        for (final String[] domains : pluginDomains) {
            final String hostsPart = buildHostsPatternPart(domains);
            String pattern = domainPart + hostsPart + "/(";
            pattern += TYPE_VIDEOS.pattern().substring(1);
            pattern += "|" + TYPE_SHORTS.pattern().substring(1);
            pattern += "|" + TYPE_MOMENTS.pattern().substring(1);
            pattern += "|" + TYPE_MOVIES.pattern().substring(1);
            pattern += "|" + TYPE_EMBED.pattern().substring(1);
            pattern += ")";
            ret.add(pattern);
        }
        return ret.toArray(new String[0]);
    }

    public static String buildHostsPatternPart(String[] domains) {
        final StringBuilder pattern = new StringBuilder();
        pattern.append("(?:");
        for (int i = 0; i < domains.length; i++) {
            final String domain = domains[i];
            if (i > 0) {
                pattern.append("|");
            }
            if ("xhamster.com".equals(domain)) {
                pattern.append("xhamster\\d*\\.(?:com|xxx|desi|one)");
            } else {
                pattern.append(Pattern.quote(domain));
            }
        }
        pattern.append(")");
        return pattern.toString();
    }

    private boolean isSupportedDomain(final String domain) {
        for (final String domainTmp : getAnnotationNames()) {
            if (domainTmp.equalsIgnoreCase(domain)) {
                return true;
            }
        }
        return false;
    }

    private boolean isSupportedPremiumDomain(final String domain) {
        for (final String domainTmp : premium_domains) {
            if (domainTmp.equalsIgnoreCase(domain)) {
                return true;
            }
        }
        return false;
    }

    /* The list of qualities/formats displayed to the user */
    public static final String   domain_premium                                            = "faphouse.com";
    private static final Pattern TYPE_VIDEOS                                               = Pattern.compile("/(?:[a-z]{2}/)?videos/([A-Za-z0-9\\-_]+)", Pattern.CASE_INSENSITIVE);
    private static final Pattern TYPE_SHORTS                                               = Pattern.compile("/(?:[a-z]{2}/)?shorts/([A-Za-z0-9\\-_]+)", Pattern.CASE_INSENSITIVE);
    private static final Pattern TYPE_MOMENTS                                              = Pattern.compile("/moments/([a-z0-9\\-_]+)-([A-Za-z0-9]+)", Pattern.CASE_INSENSITIVE);
    private static final Pattern TYPE_MOVIES                                               = Pattern.compile("/movies/(\\d+)/([^/]+)\\.html", Pattern.CASE_INSENSITIVE);
    private static final Pattern TYPE_EMBED                                                = Pattern.compile("/(?:x?embed\\.php\\?video=|embed/)([A-Za-z0-9\\-]+)", Pattern.CASE_INSENSITIVE);
    private final String         PROPERTY_USERNAME                                         = "username";
    private final String         PROPERTY_DATE                                             = "date";
    private final String         PROPERTY_TAGS                                             = "tags";
    /* video_id that can be used to build URLs */
    private final static String  PROPERTY_VIDEOID                                          = "videoid";
    /* Internal xhamster video_id. Can be used for duplicate matching but cannot necessarily be used in user accessible URLs. */
    public final static String   PROPERTY_NUMERIC_VIDEO_ID                                 = "numeric_video_id";
    private final static String  PROPERTY_DEBUG_IS_SET_AS_FAVORITE                         = "debug_is_set_as_favorite";
    private final String         PROPERTY_ACCOUNT_LAST_USED_FREE_DOMAIN                    = "last_used_free_domain";
    private final String         PROPERTY_ACCOUNT_LAST_USED_PREMIUM_DOMAIN                 = "last_used_premium_domain";
    private final String         PROPERTY_ACCOUNT_PREMIUM_LOGIN_URL                        = "premium_login_url";
    private final String         PROPERTY_ACCOUNT_PREMIUM_MONTHLY_OFFICIAL_DOWNLOADS_LEFT  = "premium_monthly_official_downloads_left";
    private final String         PROPERTY_ACCOUNT_PREMIUM_MONTHLY_OFFICIAL_DOWNLOADS_MAX   = "premium_monthly_official_downloads_max";
    /*
     * Timestamp of when this account was a premium only account last time which means login via xhamster.com was not possible while login
     * via faphouse.com revealed that this account was a valid premium account.
     */
    private final String         PROPERTY_ACCOUNT_TIMESTAMP_LAST_TIME_PREMIUM_ONLY_ACCOUNT = "timestamp_last_time_premium_only_account";
    private static final String  COOKIE_KEY_PREMIUM                                        = "premium";

    @Override
    public String getAGBLink() {
        return "https://" + getHost() + "/info/terms";
    }

    public static final String    TYPE_MOBILE     = "(?i).+m\\.xhamster\\.+";
    /* Important: Keep this up2date! */
    private static final String[] premium_domains = new String[] { "faphouse.com", "faphouse2.com", "xhamsterpremium.com" };
    private static final String   NORESUME        = "NORESUME";
    private final String          recaptchav2     = "<div class=\"text\">\\s*In order to watch this video please prove you are a human";
    private String                dllink          = null;
    public static final String    DOMAIN_CURRENT  = "xhamster.com";

    public static String getCorrectedURL(String url) {
        /*
         * Remove language-subdomain to enforce original/English language else xhamster may auto-translate video-titles based on that
         * subdomain. ge(germany), fra(france)...
         */
        url = url.replaceFirst("://(www\\.)?([a-z]{2,3}\\.)?", "://");
        final String domainFromURL = Browser.getHost(url, true);
        String newDomain = domainFromURL;
        for (final String deadDomain : getDeadDomains()) {
            if (StringUtils.equalsIgnoreCase(domainFromURL, deadDomain)) {
                newDomain = DOMAIN_CURRENT;
                break;
            }
        }
        if (new Regex(url, TYPE_EMBED).patternFind() || url.matches(TYPE_MOBILE)) {
            /* Correct embed url or old mobile urls to normal video url */
            return "https://" + newDomain + "/videos/" + getFID(url);
        }
        if (!StringUtils.equals(domainFromURL, newDomain)) {
            url = url.replaceFirst(Pattern.quote(domainFromURL), newDomain);
        }
        return url;
    }

    /**
     * Returns true if the full content behind the given URL can only be viewed with a paid account.
     *
     * @throws MalformedURLException
     */
    private boolean isPremiumURL(final String url) throws MalformedURLException {
        if (url == null) {
            return false;
        }
        final String domain = new URL(url).getHost();
        if (this.isSupportedPremiumDomain(domain)) {
            return true;
        } else {
            return false;
        }
    }

    @Override
    public String getLinkID(final DownloadLink link) {
        /*
         * 2026-09-01: Using the internal video_id as linkID was a bad idea since that id is only available for items that went through a
         * single link-check.
         */
        // String video_id = link.getStringProperty(PROPERTY_NUMERIC_VIDEO_ID);
        // if (video_id == null) {
        // video_id = getFID(link);
        // }
        final String video_id = getFID(link.getPluginPatternMatcher());
        if (video_id != null) {
            return this.getHost() + "://" + video_id;
        } else {
            return super.getLinkID(link);
        }
    }

    private static String getFID(final DownloadLink link) {
        if (link.getPluginPatternMatcher() == null) {
            return null;
        }
        /* Extract id from url */
        return getFID(link.getPluginPatternMatcher());
    }

    /** Looks for unique numeric video_id in html code. */
    private String find_internal_video_id(final Browser br) {
        String id = br.getRegex("\"video_id\":(\\d+)").getMatch(0);
        if (id != null) {
            return id;
        }
        return find_internal_video_id_for_download(br);
    }

    /**
     * Checks fir internal video_id in html code. <br>
     * This is is required for downloading.
     */
    private String find_internal_video_id_for_download(final Browser br) {
        /* For xhamster premium/faphouse items */
        String id = br.getRegex("data-el-video-id=\"(\\d+)").getMatch(0);
        if (id != null) {
            return id;
        }
        /* 2026-06-30: For VR videos */
        id = br.getRegex("data-el-item-id\\s*=\\s*\"(\\d+)").getMatch(0);
        if (id != null) {
            return id;
        }
        id = br.getRegex("data-video-id\\s*=\\s*\"(\\d+)").getMatch(0);
        if (id != null) {
            return id;
        }
        return id;
    }

    public static String getFID(final String url) {
        if (url == null) {
            return null;
        }
        String match = null;
        match = new Regex(url, TYPE_EMBED).getMatch(0);
        if (match != null) {
            return match;
        }
        match = new Regex(url, TYPE_MOMENTS).getMatch(1);
        if (match != null) {
            return match;
        }
        match = new Regex(url, TYPE_VIDEOS).getMatch(0);
        if (match != null) {
            /* Extract fid from url-title string that contains title + fid. */
            final String fid = new Regex(match, ("-([A-Za-z0-9]+)$")).getMatch(0);
            if (fid != null) {
                return fid;
            } else {
                /* Hmmm maybe pattern has changed */
                return match;
            }
        }
        match = new Regex(url, TYPE_SHORTS).getMatch(0);
        if (match != null) {
            /* Extract fid from url-title string that contains title + fid. */
            final String fid = new Regex(match, ("-([A-Za-z0-9]+)$")).getMatch(0);
            if (fid != null) {
                return fid;
            } else {
                /* Hmmm maybe pattern has changed */
                return match;
            }
        }
        match = new Regex(url, TYPE_MOVIES).getMatch(0);
        if (match != null) {
            return match;
        }
        return null;
    }

    private static String getUrlTitle(final String url) {
        String match = null;
        match = new Regex(url, TYPE_MOMENTS).getMatch(0);
        if (match != null) {
            return match;
        }
        match = new Regex(url, TYPE_VIDEOS).getMatch(0);
        if (match != null) {
            /* match = potentially title + video_id in one string -> Extract title-only! */
            final String title = new Regex(match, "(.+)-[A-Za-z0-9]+$").getMatch(0);
            match = StringUtils.firstNotEmpty(title, match);
            return match;
        }
        match = new Regex(url, TYPE_MOVIES).getMatch(1);
        if (match != null) {
            return match;
        }
        return null;
    }

    private String getFallbackFileTitle(final String url) {
        if (url == null) {
            return null;
        }
        final String urlTitle = getUrlTitle(url);
        if (urlTitle != null) {
            return urlTitle;
        } else {
            return getFID(getDownloadLink());
        }
    }

    @Override
    public boolean isProxyRotationEnabledForLinkChecker() {
        return false;
    }

    private String getFreeDomain(final Account account, String fallback) {
        return account.getStringProperty(PROPERTY_ACCOUNT_LAST_USED_FREE_DOMAIN, fallback);
    }

    private void setFreeDomain(final Account account, String domain) {
        if (!this.isSupportedDomain(domain)) {
            return;
        }
        account.setProperty(PROPERTY_ACCOUNT_LAST_USED_FREE_DOMAIN, domain);
    }

    private void setPremiumDomain(final Account account, String domain) {
        if (!this.isSupportedPremiumDomain(domain)) {
            /** Most likely a domain that needs to be added to our list of supported domains or a very bad developer mistake. */
            logger.warning("Rejecting to set unsupported premium domain: " + domain);
            return;
        }
        account.setProperty(PROPERTY_ACCOUNT_LAST_USED_PREMIUM_DOMAIN, domain);
    }

    private String getPremiumDomain(final Account account, final boolean allowFallback) {
        final String fallback = allowFallback ? domain_premium : null;
        return account.getStringProperty(PROPERTY_ACCOUNT_LAST_USED_PREMIUM_DOMAIN, fallback);
    }

    private String getPremiumAPIBase(final Account account) {
        return "https://" + this.getPremiumDomain(account, true) + "/api";
    }

    private void setCookies(final Cookies cookies) {
        br.setCookies(cookies);
        for (final String[] domains : getPluginDomains()) {
            for (final String domain : domains) {
                br.setCookies(domain, cookies);
            }
        }
    }

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws Exception {
        Account premiumAccount = null;
        final ArrayList<Account> accounts = AccountController.getInstance().getValidAccounts(this.getHost());
        if (accounts != null && accounts.size() > 0) {
            for (final Account acc : accounts) {
                if (isPremiumAccount(acc)) {
                    premiumAccount = acc;
                    break;
                }
            }
            if (premiumAccount != null) {
                return requestFileInformation(link, premiumAccount);
            } else {
                /* No premium account available -> Use first in list */
                return requestFileInformation(link, accounts.get(0));
            }
        } else {
            /* No account */
            return requestFileInformation(link, null);
        }
    }

    private String getTitle(final DownloadLink link, final Browser br) throws Exception {
        String title = br.getRegex("\"videoEntity\"\\s*:\\s*\\{[^\\}\\{]*\"title\"\\s*:\\s*\"(.*?)\"\\s*,").getMatch(0);
        if (title != null) {
            // JSON String to String, no further post processing required
            title = (String) JavaScriptEngineFactory.jsonToJavaObject("\"" + title + "\"");
        }
        final String titleLocalized = br.getRegex("\"videoEntity\"\\s*:\\s*\\{[^\\}\\{]*\"titleLocalized\"\\s*:\\s*(\\{.*?\\})\\s*,").getMatch(0);
        if (title == null && titleLocalized != null) {
            // JSON, no further post processing required
            final Map<String, Object> map = restoreFromString(titleLocalized, TypeRef.MAP);
            title = (String) map.get("value");
        }
        if (title == null) {
            /* Premium content */
            title = br.getRegex("class=\"video__title\">\\s*([^<]+)\\s*</h1>").getMatch(0);
        }
        if (title == null) {
            title = br.getRegex("<meta property\\s*=\\s*\"og:title\"\\s*content\\s*=\\s*\"([^\"]+)\"\\s*>").getMatch(0);
        }
        if (title == null) {
            title = br.getRegex("<title[^>]*>([^<>\"]*?)\\s*(-|\\|)\\s*xHamster[^<]*</title>").getMatch(0);
        }
        if (title == null) {
            /* Fallback to extract title from url */
            title = new Regex(br.getURL(), "/(?:videos|movies|moments)/(.+)(?:$|\\?)").getMatch(0);
            if (title != null) {
                /* Remote file-id from url-title */
                final String fid = getFID(link);
                title = title.replaceFirst("-" + Pattern.quote(fid), "");
            }
        }
        if (StringUtils.isEmpty(title)) {
            return getFID(link);
        }
        title = URLEncode.decodeURIComponent(Encoding.htmlOnlyDecode(title));
        return title;
    }

    public AvailableStatus requestFileInformation(final DownloadLink link, final Account account) throws Exception {
        dllink = null;
        final boolean isDownload = this.getPluginEnvironment() == PluginEnvironment.DOWNLOAD;
        final String contenturl = getCorrectedURL(link.getPluginPatternMatcher());
        final String extDefault = ".mp4";
        if (!link.isNameSet()) {
            link.setName(getFallbackFileTitle(contenturl) + extDefault);
        }
        final String video_id = getFID(link);
        String video_id_for_filename = video_id;
        if (account != null) {
            login(account, contenturl, true);
        } else {
            br.getPage(contenturl);
        }
        if (StringUtils.containsIgnoreCase(br.getURL(), "/site/error")) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        if (this.canHandle(br.getURL())) {
            /*
             * TODO: 2026-07-01: Check if this is still needed, I think it was only relevant for the case when video-id is in filename (=
             * default for this plugin)
             */
            /* Check if video_id has changed, eg re-uploaded to different version and old video redirects to new one */
            final String fidAfter = getFID(br.getURL());
            if (fidAfter != null && !StringUtils.equals(video_id, fidAfter)) {
                // video link redirects to another video, eg shorter video, maybe uploaded longer version
                logger.info("VideoID has changed: Old: " + video_id + " | New: " + fidAfter);
                // this one updates the property only
                link.setProperty(PROPERTY_VIDEOID, fidAfter);
                video_id_for_filename = fidAfter;
            }
        }
        /* Check for self-embed */
        String selfEmbeddedURL = br.getRegex("<iframe[^>]*src\\s*=\\s*\"(https?://xh\\.video/(?:[A-Za-z])/" + getFID(link) + ")\"[^>]*></iframe>").getMatch(0);
        if (selfEmbeddedURL == null) {
            selfEmbeddedURL = br.getRegex("<iframe[^>]*src\\s*=\\s*\"(https?://xh\\.video/(?:[A-Za-z])/[^\"]+)\"[^>]*></iframe>").getMatch(0);
        }
        if (selfEmbeddedURL != null) {
            /* 2022-09-12: Some special domains like xhamster.one / xhamster.tv show a different page and self-embeds */
            logger.info("Found self-embed: " + selfEmbeddedURL);
            br.getPage(selfEmbeddedURL);
            /* Now this may have sent us to an embed URL --> Fix that */
            this.embedToNormalHandling(br, link);
        } else if (new Regex(br.getURL(), TYPE_EMBED).patternFind()) {
            this.embedToNormalHandling(br, link);
        }
        String internal_video_id = link.getStringProperty(PROPERTY_NUMERIC_VIDEO_ID);
        if (internal_video_id == null) {
            /* Search for id in html code */
            internal_video_id = this.find_internal_video_id(br);
            if (internal_video_id != null) {
                link.setProperty(PROPERTY_NUMERIC_VIDEO_ID, internal_video_id);
            }
        }
        final int responsecode = br.getRequest().getHttpConnection().getResponseCode();
        if (responsecode == 423) {
            if (isVideoOnlyForFriends(br)) {
                return AvailableStatus.TRUE;
            } else if (br.containsHTML("<title>\\s*Page was deleted\\s*</title>")) {
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            } else if (isPasswordProtected(br)) {
                return AvailableStatus.TRUE;
            } else {
                String exactErrorMessage = br.getRegex("class=\"item-status not-found\">\\s*<i class=\"xh-icon smile-sad cobalt\"></i>\\s*<div class=\"status-text\">([^<>]+)</div>").getMatch(0);
                if (exactErrorMessage == null) {
                    /* 2021-07-27 */
                    exactErrorMessage = br.getRegex("class=\"error-title\"[^>]*>([^<>\"]+)<").getMatch(0);
                }
                if (exactErrorMessage != null) {
                    throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Server error 423: " + exactErrorMessage, 60 * 60 * 1000l);
                } else {
                    throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Server error 423", 60 * 60 * 1000l);
                }
            }
        } else if (responsecode == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (responsecode == 410) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (responsecode == 451) {
            throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Error 451 Unavailable For Legal Reasons");
        } else if (responsecode == 452) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        if (internal_video_id == null) {
            logger.warning("Failed to find internal_video_id");
        }
        /* Set some Packagizer properties */
        String username = br.getRegex("class=\"entity-author-container__name\"[^>]*href=\"https?://[^/]+/users/([^<>\"]+)\"").getMatch(0);
        String datePublished = br.getRegex("\"datePublished\":\"(\\d{4}-\\d{2}-\\d{2})\"").getMatch(0);
        if (datePublished == null) {
            datePublished = br.getRegex("data-tooltip\\s*=\\s*\"(\\d{4}-\\d{2}-\\d{2}) \\d{2}:\\d{2}:\\d{2} UTC\"").getMatch(0);
        }
        String filename = null;
        if (isPremiumURL(contenturl)) {
            String title = getTitle(link, br);
            if (this.isPremiumAccount(account)) {
                /* Premium users can download the full videos in different qualities. */
                if (isDownload) {
                    dllink = getDllinkPremium(link, account, true);
                } else {
                    final String filesizeStr = getDllinkPremium(link, account, false);
                    if (filesizeStr != null) {
                        link.setDownloadSize(SizeFormatter.getSize(filesizeStr));
                    }
                }
            } else {
                /* Free / Free-Account users can only download trailers. */
                dllink = br.getRegex("id=\"video-trailer\"[^<]*data-fallback=\"(http[^<>\"]+)\"").getMatch(0); // Progressive
                if (dllink == null) {
                    dllink = br.getRegex("id=\"video-trailer\"[^<]*src=\"(http[^\"]+)\"").getMatch(0); // HLS
                }
                if (dllink == null) {
                    logger.info("Trailer unavailable or age verification required");
                }
            }
            if (title != null) {
                filename = title + extDefault;
                link.setFinalFileName(filename);
            }
            datePublished = br.getRegex("class=\"video-publish-date\"[^>]*>[^0-9]*([0-9\\.]+)\\s*</span>").getMatch(0);
            username = br.getRegex("class=\"video-info-details__row\">\\s*<a href=\"/(?:[a-z]{2}/)?studios/([\\w-]+)\"").getMatch(0);
        } else {
            /* Free content */
            // embeded correction --> Usually not needed
            if (contenturl.matches("(?i).+/xembed\\.php.*")) {
                logger.info("Trying to change embed URL --> Real URL");
                String realpage = br.getRegex("main_url=(https?[^\\&]+)").getMatch(0);
                if (realpage != null && !StringUtils.equals(realpage, contenturl)) {
                    logger.info("Successfully changed: " + contenturl + " ----> " + realpage);
                    link.setUrlDownload(Encoding.htmlDecode(realpage));
                    br.getPage(realpage);
                } else {
                    logger.info("Failed to change embed URL --> Real URL");
                }
            }
            // recaptchav2 here, don't trigger captcha until download....
            if (br.containsHTML(recaptchav2)) {
                if (isDownload) {
                    final String recaptchaV2Response = new CaptchaHelperHostPluginRecaptchaV2(this, br).getToken();
                    final Browser captcha = br.cloneBrowser();
                    captcha.getHeaders().put("Accept", "*/*");
                    captcha.getHeaders().put("X-Requested-With", "XMLHttpRequest");
                    captcha.getPage("/captcha?g-recaptcha-response=" + recaptchaV2Response);
                    br.getPage(br.getURL());
                } else {
                    /* Do not ask user to solve captcha during availablecheck, only during download! */
                    return AvailableStatus.UNCHECKABLE;
                }
            }
            if (br.containsHTML("(403 Forbidden|>\\s*This video was deleted\\s*<)")) {
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            }
            try {
                final Object[] ret = getDllink(link, br);
                if (ret != null) {
                    if (ret[0] instanceof URL) {
                        dllink = ((URL) ret[0]).toExternalForm();
                    } else if (ret[0] instanceof String) {
                        dllink = (String) ret[0];
                    } else if (ret[0] instanceof HlsContainer) {
                        final HlsContainer hls = (HlsContainer) ret[0];
                        dllink = hls.getM3U8URL();
                    } else {
                        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                    }
                }
            } catch (Exception e) {
                if (PluginEnvironment.DOWNLOAD.equals(getPluginEnvironment())) {
                    throw e;
                } else {
                    getLogger().log(e);
                }
            }
            String title = getTitle(link, br);
            final String ext;
            if (StringUtils.containsIgnoreCase(dllink, ".m3u8")) {
                ext = extDefault;
            } else if (!StringUtils.isEmpty(dllink)) {
                ext = getFileNameExtensionFromString(dllink, extDefault);
            } else {
                ext = extDefault;
            }
            if (title != null) {
                // title = Encoding.htmlDecode(Encoding.unicodeDecode(title));
                if (PluginJsonConfig.get(this.getConfigInterface()).isFilenameId()) {
                    filename = title + "_" + video_id_for_filename;
                } else {
                    filename = video_id_for_filename + "_" + title;
                }
                filename = Encoding.htmlDecode(filename).trim();
                filename += ext;
                link.setFinalFileName(filename);
            }
        }
        if (username != null) {
            link.setProperty(PROPERTY_USERNAME, Encoding.htmlDecode(username).trim());
        } else {
            logger.warning("Failed to find tag: " + PROPERTY_USERNAME);
        }
        final String[] tagsList = br.getRegex("<a class=\"categories-container__item\"[^>]*href=\"https?://[^/]+/tags/([^\"]+)\"").getColumn(0);
        if (tagsList.length > 0) {
            final StringBuilder sb = new StringBuilder();
            for (String tag : tagsList) {
                tag = Encoding.htmlDecode(tag).trim();
                if (StringUtils.isNotEmpty(tag)) {
                    if (sb.length() > 0) {
                        sb.append(",");
                    }
                    sb.append(tag);
                }
            }
            if (sb.length() > 0) {
                link.setProperty(PROPERTY_TAGS, sb.toString());
            }
        }
        if (datePublished != null) {
            link.setProperty(PROPERTY_DATE, datePublished);
        } else {
            logger.warning("Failed to find tag: " + PROPERTY_DATE);
        }
        /* 2020-01-31: Do not check filesize if we're currently in download mode as directurl may expire then. */
        if (!StringUtils.isEmpty(dllink) && !link.isSizeSet() && !StringUtils.containsIgnoreCase(dllink, ".m3u8") && !isDownload) {
            final Browser brc = br.cloneBrowser();
            final Request request = brc.createHeadRequest(this.dllink);
            this.basicLinkCheck(brc, request, link, filename, extDefault);
        }
        return AvailableStatus.TRUE;
    }

    /**
     * This function can be called at the end of the linkcheck, then every checked video item will be added as favorite for the current
     * account. <br>
     * This function is to be used only by developers! <br>
     * Only call this function if the global browser object is logged in!
     */
    private void developer_debug_addVideoToAccountFavorites(final DownloadLink link, final Account account) throws Exception {
        if (!DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
            /* This should never happen! It will only happen if a developer forgets to remove call after debugging. */
            logger.warning("This is to be used only by devs!!");
            return;
        }
        if (account == null) {
            logger.info("Cannot add items to favorites without xhamster account!");
            return;
        }
        if (link.hasProperty(PROPERTY_DEBUG_IS_SET_AS_FAVORITE)) {
            /* Item has already been set as favorite */
            return;
        }
        /* Developer: Put the id of your personal favorites playlist here */
        final String uuid = java.util.UUID.randomUUID().toString();
        final String collection_id = "developerPutYourFavoritesPlaylistIdHere";
        if (!collection_id.matches("[a-f0-9]{24}")) {
            /* Developer mistake */
            throw new IllegalArgumentException("Hardcoded collection_id has invalid format");
        }
        String video_id = getFID(link);
        if (StringUtils.isEmpty(video_id)) {
            logger.info("video_id is empty");
            return;
        }
        if (!video_id.matches("\\d+")) {
            /* Try a very lazy way to obtain internal video_id from html code. */
            video_id = br.getRegex("\"videoId\":(\\d+)").getMatch(0);
            if (video_id == null) {
                logger.info("video_id has invalid format -> Cannot set this as favorite, needs to be numbers-only!");
                return;
            }
        }
        final Browser brc = br.cloneBrowser();
        brc.getHeaders().put("x-requested-with", "XMLHttpRequest");
        brc.getHeaders().put("content-type", "text/plain");
        brc.getHeaders().put("accept", "*/*");
        brc.postPageRaw("https://xhamster.com/x-api", String.format("[{\"name\":\"favoriteVideosModelSync\",\"requestData\":{\"model\":{\"id\":null,\"$id\":%s,\"modelName\":\"favoriteVideosModel\",\"itemState\":\"changed\",\"collections\":[%s],\"contentType\":\"videos\",\"contentEntity\":{\"id\":%s}},\"stats\":{\"favoriteSource\":\"thumb\"}}}]", encodeToJSON(uuid), encodeToJSON(collection_id), encodeToJSON(video_id)));
        final List<Object> ressourcelist = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.LIST);
        final Map<String, Object> extras = (Map<String, Object>) JavaScriptEngineFactory.walkJson(ressourcelist, "{0}/extras");
        final Boolean result = (Boolean) extras.get("result");
        if (Boolean.TRUE.equals(result)) {
            link.setProperty(PROPERTY_DEBUG_IS_SET_AS_FAVORITE, true);
        } else {
            logger.warning("Something went wrong -> Item may not have been set as favorite!");
        }
    }

    private static String encodeToJSON(Object value) {
        final String ret;
        if (value == null) {
            ret = "null";
        } else if (value instanceof String) {
            ret = JSonStorage.toString(value);
        } else {
            ret = JSonStorage.toString(value);
        }
        return ret;
    }

    private boolean isPremiumAccount(final Account account) {
        if (account == null || account.getType() == null) {
            return false;
        } else if (account.getType().equals(AccountType.PREMIUM) || account.getType().equals(AccountType.LIFETIME)) {
            return true;
        } else {
            return false;
        }
    }

    /** Returns true if this account can only be used to login in faphouse.com and not for xhamster.com. */
    private boolean isPremiumOnlyAccount(final Account account) {
        return account.hasProperty(PROPERTY_ACCOUNT_TIMESTAMP_LAST_TIME_PREMIUM_ONLY_ACCOUNT);
    }

    @Override
    protected void handleConnectionErrors(final Browser br, final URLConnectionAdapter con) throws PluginException, IOException {
        if (!this.looksLikeDownloadableContent(con)) {
            br.followConnection(true);
            if (con.getResponseCode() == 416) {
                final DownloadLink link = getDownloadLink();
                logger.info("Response code 416 --> Handling it");
                if (link.getBooleanProperty(NORESUME, false)) {
                    link.setProperty(NORESUME, Boolean.valueOf(false));
                    throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Server error 416", 30 * 60 * 1000l);
                }
                link.setProperty(NORESUME, Boolean.valueOf(true));
                link.setChunksProgress(null);
                throw new PluginException(LinkStatus.ERROR_RETRY, "Server error 416");
            }
            final String xMessage = br.getHttpConnection().getHeaderField("X-Message");
            if ("Wrong key".equalsIgnoreCase(xMessage) || br.getRegex("(?i)^Wrong key$").patternMatches()) {
                throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Wrong key");
            }
            throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Video broken?");
        }
    }

    /** Looks for normal video URL in html code and accesses it if necessary. */
    private void embedToNormalHandling(final Browser br, final DownloadLink link) throws IOException {
        final String nonEmbedURL = findNonEmbedURL(br);
        if (nonEmbedURL == null) {
            logger.warning("Failed to find nonEmbedURL -> Content offline?");
            return;
        }
        if (!StringUtils.equalsIgnoreCase(br.getURL(), nonEmbedURL)) {
            logger.info("Found non-embed URL: Old: " + br.getURL() + " | New: " + nonEmbedURL);
            br.getPage(nonEmbedURL);
            final String realVideoID = getFID(nonEmbedURL);
            if (realVideoID != null) {
                link.setProperty(PROPERTY_VIDEOID, realVideoID);
            }
        }
    }

    /**
     * Designed to find "real" URL inside html of embed video.
     */
    private String findNonEmbedURL(final Browser br) {
        String url = br.getRegex("class=\"xh-helper-hidden xplayer-fallback-image\" href=\"(https?://[^/]+/videos/[\\w\\-]+)").getMatch(0);
        if (url == null) {
            url = PluginJSonUtils.getJson(br, "video_url");
            if (url == null && StringUtils.containsIgnoreCase(br.getURL(), "/embed/")) {
                url = PluginJSonUtils.getJson(br, "shareLink");
            }
        }
        if (StringUtils.isEmpty(url)) {
            return null;
        }
        final String videoidFromCurrentURL = getFID(br.getURL());
        /* Check if this is the correct URL. */
        if (videoidFromCurrentURL == null || url.contains(videoidFromCurrentURL)) {
            return url;
        } else {
            return null;
        }
    }

    /**
     * @returns: Not null = video is only available for friends of user XXX.
     */
    private String isVideoOnlyForFriendsOf(final Browser br) {
        String friendsname = br.getRegex(">([^<>\"]*?)</a>\\'s friends only\\s*</div>").getMatch(0);
        if (StringUtils.isEmpty(friendsname)) {
            /* 2019-06-05 */
            friendsname = br.getRegex("This video is visible to\\s*<br>\\s*friends of\\s*<a[^>]*>([^<]+)</a> only").getMatch(0);
        }
        if (friendsname != null) {
            return Encoding.htmlDecode(friendsname).trim();
        } else {
            return null;
        }
    }

    private boolean isVideoOnlyForFriends(final Browser br) {
        final int rcode = br.getHttpConnection().getResponseCode();
        if ((rcode == 403 || rcode == 423) && br.containsHTML(">\\s*This (gallery|video) is visible (for|to)\\s*<")) {
            return true;
        } else {
            return false;
        }
    }

    private boolean isPasswordProtected(final Browser br) {
        return br.containsHTML("class\\s*=\\s*\"video\\-password\\-block\"");
    }

    private boolean isPaidContent(final Browser br) {
        if (br.containsHTML("class\\s*=\\s*\"buy_tips\"|<tipt>\\s*This video is paid\\s*</tipt>")) {
            return true;
        } else {
            return false;
        }
    }

    /**
     * Returns best file size as string or null if isDownload == false <br>
     * returns downloadurl if isDownload == true.
     *
     * @throws Exception
     */
    private String getDllinkPremium(final DownloadLink link, final Account account, final boolean isDownload) throws Exception {
        checkPremiumOfficialDownloadsLimitReached(account);
        final XhamsterConfig cfg = PluginJsonConfig.get(this.getConfigInterface());
        final PremiumDownloadMode mode = cfg.getPremiumDownloadMode();
        final int userPreferredQualityHeight = getPreferredQualityHeight();
        if (!isDownload) {
            /* Do not perform http request now to speed up linkcheck */
            return null;
        }
        if (br.containsHTML("class=\"video-info-details__actions video-info-details__actions_not-buyed\"") || br.containsHTML("data-el-jes=\"video_get_full\"")) {
            /* Some videos are not included in users' paid subscription for example: /videos/syW3z3 */
            throw new AccountRequiredException("This video needs to be bought separately");
        } else if (br.containsHTML("data-testid=\"vr-join-button\"")) {
            /* e.g. /videos/teach-3PfVM1 */
            throw new AccountRequiredException("This video needs to be bought separately as part of VR subscription");
        }
        final String streamHlsMaster = br.getRegex("data-el-hls-url=\"(https?://[^\"]+)").getMatch(0);
        if (mode == PremiumDownloadMode.STREAM_DOWNLOAD_ONLY) {
            /* User allows stream downloads only */
            if (streamHlsMaster == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            return streamHlsMaster;
        }
        final int montlyPremiumDownloadsLeftCached = this.getPremiumMonthlyOfficialDownloadsLeft(account);
        synchronized (account) {
            boolean isMonthlyMaxOfficialDownloadsLimitReached = montlyPremiumDownloadsLeftCached == 0;
            if (!isMonthlyMaxOfficialDownloadsLimitReached && br.containsHTML(">\\s*You've reached the download limit for this month")) {
                logger.info("Detected monthly download limit reached by html code");
                account.setProperty(PROPERTY_ACCOUNT_PREMIUM_MONTHLY_OFFICIAL_DOWNLOADS_LEFT, 0);
                isMonthlyMaxOfficialDownloadsLimitReached = true;
            }
            if (isMonthlyMaxOfficialDownloadsLimitReached) {
                if (mode == PremiumDownloadMode.AUTO) {
                    /* Fallback to stream download is allowed. */
                    if (streamHlsMaster == null) {
                        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                    }
                    logger.info("Official video download is not possible -> Auto fallback to stream download");
                    return streamHlsMaster;
                }
                throwExceptionPremiumMonthlyDownloadLimitReached(account);
                /* Unreachable code */
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            /* Preconditions are fine -> Try official video download */
            final String internalVideoID = find_internal_video_id_for_download(br);
            if (internalVideoID == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            br.getPage(String.format(this.getPremiumAPIBase(account) + "/videos/%s/original-video-config", internalVideoID));
            final Map<String, Object> entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
            final Map<String, Object> errors = (Map<String, Object>) entries.get("errors");
            if (errors != null) {
                /* E.g. {"errors":{"_global":["NOT_PURCHASED"]},"userId":1234567,"hasGoldSubscription":true,"username":"username"} */
                final Boolean hasGoldSubscription = (Boolean) entries.get("hasGoldSubscription");
                /* Check if this is not a premium account anymore. */
                if (Boolean.FALSE.equals(hasGoldSubscription)) {
                    throw new AccountInvalidException("Premium Account expired?");
                }
                String error_code = null;
                try {
                    /* Try to find a more precise error reason */
                    final Object _global = errors.get("_global");
                    if (_global != null) {
                        final List<String> _global_list = (List<String>) _global;
                        error_code = _global_list.get(0).toString();
                        if (_global_list.contains("NOT_PURCHASED")) {
                            isMonthlyMaxOfficialDownloadsLimitReached = true;
                        }
                    }
                } catch (final Exception e) {
                }
                String error_msg = "Official download not possible";
                if (error_code != null) {
                    error_msg += " | Reason: " + error_code;
                }
                if (isMonthlyMaxOfficialDownloadsLimitReached) {
                    account.setProperty(PROPERTY_ACCOUNT_PREMIUM_MONTHLY_OFFICIAL_DOWNLOADS_LEFT, 0);
                    if (mode == PremiumDownloadMode.AUTO) {
                        /* Fallback to stream download is allowed. */
                        if (streamHlsMaster == null) {
                            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                        }
                        logger.info("Official video download is not possible -> Auto fallback to stream download");
                        return streamHlsMaster;
                    }
                    throwExceptionPremiumMonthlyDownloadLimitReached(account);
                    /* Unreachable code */
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                } else {
                    /* Assume that error is related to this specific video item -> Dead end */
                    throw new PluginException(LinkStatus.ERROR_FATAL, error_msg);
                }
            }
            /* No error happened -> Decrease max official downloads left counter */
            if (montlyPremiumDownloadsLeftCached > 0) {
                account.setProperty(PROPERTY_ACCOUNT_PREMIUM_MONTHLY_OFFICIAL_DOWNLOADS_LEFT, montlyPremiumDownloadsLeftCached - 1);
            }
            final String username = (String) entries.get("username");
            if (username != null) {
                /* Set Packagizer property */
                link.setProperty(PROPERTY_USERNAME, username);
            }
            /* If this is empty, it is an Array instead of a map (wtf) */
            final Object downloadFormatsO = entries.get("downloadFormats");
            Map<String, Object> downloadFormats = null;
            if (downloadFormatsO instanceof Map) {
                downloadFormats = (Map<String, Object>) downloadFormatsO;
            }
            final Map<String, Object> streamFormats = (Map<String, Object>) entries.get("streamFormats");
            if ((downloadFormats == null || downloadFormats.isEmpty()) && (streamFormats == null || streamFormats.isEmpty())) {
                logger.warning("Zero downloadable formats available");
                return null;
            }
            final Map<String, Object> downloadMap;
            if (downloadFormats != null && downloadFormats.size() > 0) {
                downloadMap = downloadFormats;
            } else {
                downloadMap = streamFormats;
            }
            final String preferredFormat = (String) downloadMap.get(Integer.toString(userPreferredQualityHeight));
            if (preferredFormat != null) {
                return preferredFormat;
            }
            final int originalHeight = ((Number) entries.get("originalHeight")).intValue();
            final String originalFormat = (String) downloadMap.get(Integer.toString(originalHeight));
            if (originalFormat != null) {
                return originalFormat;
            }
            /* Return best */
            int heightMax = -1;
            String dllinkMax = null;
            for (final Entry<String, Object> entry : downloadMap.entrySet()) {
                final int thisHeight = Integer.parseInt(entry.getKey());
                if (dllinkMax == null || thisHeight > heightMax) {
                    heightMax = thisHeight;
                    dllinkMax = entry.getValue().toString();
                }
            }
            return dllinkMax;
        }
    }

    private int getPreferredQualityHeight() {
        final XhamsterConfig cfg = PluginJsonConfig.get(this.getConfigInterface());
        switch (cfg.getPreferredFormat()) {
        case Q2160:
            return 2160;
        case Q1440:
            return 1440;
        case Q1080:
            return 1080;
        case Q960:
            return 960;
        case Q720:
            return 720;
        case Q480:
            return 480;
        case Q360:
            return 360;
        case Q240:
            return 240;
        case Q144:
            return 144;
        default:
        case BEST:
            return -1;
        }
    }

    private String decryptURL(final Browser br, String cryptedURL) throws Exception {
        String url = cryptedURL;
        if (url.startsWith("/")) {
            url = br.getURL(url).toExternalForm();
        } else if (!StringUtils.startsWithCaseInsensitive(url, "http")) {
            /* 2025-08-19 */
            url = Encoding.Base64Decode(url);
            if (url.startsWith("xor_")) {
                final String input = url.substring(4);
                String xor = null;
                synchronized (XOR) {
                    final String xplayer = br.getRegex("src\\s*=\\s*\"([^\"]*xplayer\\.js)\"").getMatch(0);
                    if (xplayer != null) {
                        if (XOR.containsKey(xplayer)) {
                            xor = XOR.get(xplayer);
                        } else {
                            final Browser brc = br.cloneBrowser();
                            brc.getPage(xplayer);
                            xor = brc.getRegex("substring\\(4\\)\\s*,\\s*\\w+\\s*=\\s*(\"|')(xh[^'\"]+)(\"|')\\s*,").getMatch(1);
                            XOR.put(xplayer, xor);
                        }
                    }
                }
                if (xor == null) {
                    xor = "xh7999";
                }
                final StringBuilder ret = new StringBuilder();
                for (int i = 0; i < input.length(); i++) {
                    ret.append(Character.toChars(input.codePointAt(i) ^ xor.charAt(i % xor.length())));
                }
                url = ret.toString();
            }
            if (url.startsWith("rot13_")) {
                final String input = url.substring(6);
                class rot13 {
                    char rot13Char(char c) {
                        int base = (c <= 'Z') ? 'A' : 'a';
                        return (char) ((c - base + 13) % 26 + base);
                    }
                }
                rot13 rot13 = new rot13();
                final StringBuilder ret = new StringBuilder();
                for (int i = 0; i < input.length(); i++) {
                    char c = input.charAt(i);
                    if (Character.isLetter(c)) {
                        ret.append(rot13.rot13Char((c)));
                    } else {
                        ret.append(c);
                    }
                }
                url = ret.toString();
            }
            url = url.replaceFirst("^encrypted_", "");
            if (!StringUtils.startsWithCaseInsensitive(url, "http")) {
                try {
                    url = new Decoder().decode(cryptedURL);
                } catch (Exception e) {
                    logger.log(e);
                }
            }
            if (!StringUtils.startsWithCaseInsensitive(url, "http")) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
        } else {
            final String maybeCrypted = new Regex(url, "\\.[a-z]+/([a-f0-9]+)(,(end=)?\\d+(/|,)|/)").getMatch(0);
            if (maybeCrypted != null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
        }
        return url;
    }

    /**
     * https://static.xhmediacdn.com/xh-shared/js/vc63829ebee.xplayer.js
     *
     * converted with help of LLM from yt_dlp
     *
     */
    private static class Decoder {
        public static final String TABLE = "mK5kEwoGMevnTQcqLdYz-jt394J6xy_10hSIPAROBW8lCUrZiHVDp2gNufsbX7aF";
        public static final int    KEY   = 1237489019;
        public static final int[]  ORDER = { 4, 5, 1, 0, 2, 3 };

        private int mathImul(int a, int b) {
            return a * b;
        }

        private int rotateL(int x, int n) {
            n %= 32;
            if (n < 0) {
                n += 32;
            }
            return (x << n) | (x >>> (32 - n));
        }

        private static int decodeBaseN(String input, int base, String table) {
            int result = 0;
            for (int i = 0; i < input.length(); i++) {
                int idx = table.indexOf(input.charAt(i));
                if (idx == -1) {
                    throw new IllegalArgumentException("Invalid character in token: " + input.charAt(i));
                }
                result = result * base + idx;
            }
            return result;
        }

        public class ByteGenerator {
            private final IntUnaryOperator algorithm;
            private int                    s;

            public ByteGenerator(int algoId, int seed) {
                switch (algoId) {
                case 0:
                    this.algorithm = this::algo0;
                    break;
                case 1:
                    this.algorithm = this::algo1;
                    break;
                case 2:
                    this.algorithm = this::algo2;
                    break;
                case 3:
                    this.algorithm = this::algo3;
                    break;
                case 4:
                    this.algorithm = this::algo4;
                    break;
                case 5:
                    this.algorithm = this::algo5;
                    break;
                default:
                    throw new IllegalArgumentException("Unknown algorithm ID \"" + algoId + "\"");
                }
                this.s = seed;
            }

            private int algo0(int s) {
                s = this.s = s + 0x8164d35d;
                int e = mathImul(s ^ (s >>> 15), 0x37c82373);
                e = mathImul(e ^ (e >>> 13), 0x0a4955d1);
                return e ^ (e >>> 16);
            }

            private int algo1(int s) {
                s = this.s = mathImul(s, 0xc2569a5d) + 0x0299b133;
                return (s ^ (s >>> 17)) >>> (((s >>> 28) + 8) % 32);
            }

            private int algo2(int s) {
                s = this.s = s + 0x697d0bb7;
                int e = s ^ (s << 7);
                return mathImul(e ^ (e >>> 11), 0xfb43a483) >>> 19;
            }

            private int algo3(int s) {
                s = this.s = s + 0xe5939839;
                int e = (rotateL(s, 11) ^ s) + 0x2965c351;
                return mathImul(e ^ (e >>> 12), 0x0228ce65) >>> 21;
            }

            private int algo4(int s) {
                s = this.s = mathImul(s, 0xaadad1e9) + 0xec5e86a1;
                return rotateL(s ^ (s >>> 13), 32 - (s >>> 27));
            }

            private int algo5(int s) {
                s = this.s = s + 0xa645b893;
                int e = mathImul(s, 0x6a077c9d);
                e = mathImul(e ^ (e >>> 16), 0xd6ea4269);
                return ((e ^ (e >>> 12)) + (s >>> 7)) >>> 8;
            }

            public int next() {
                return this.algorithm.applyAsInt(this.s) & 0xFF;
            }
        }

        private String decode(final String input) throws Exception {
            final ByteArrayOutputStream out = new ByteArrayOutputStream();
            for (int i = 0; i < input.length(); i += 4) {
                final String group = input.substring(i, Math.min(i + 4, input.length()));
                int origLen = group.length();
                final StringBuilder padded = new StringBuilder(group);
                while (padded.length() < 4) {
                    padded.append(TABLE.charAt(0));
                }
                final int val = decodeBaseN(padded.toString(), 64, TABLE);
                final byte[] threeBytes = new byte[] { (byte) ((val >>> 16) & 0xFF), (byte) ((val >>> 8) & 0xFF), (byte) (val & 0xFF) };
                final int sliceLen = Math.max(0, origLen - 1);
                out.write(threeBytes, 0, sliceLen);
            }
            final byte[] byteData = out.toByteArray();
            if (byteData.length <= 4) {
                throw new IllegalArgumentException("Invalid video URL token");
            }
            final int last4Int = ByteBuffer.wrap(byteData, byteData.length - 4, 4).order(ByteOrder.LITTLE_ENDIAN).getInt();
            final int seed = last4Int ^ KEY;
            final int mult = mathImul(seed, 0xe8980ba3);
            final int shifted = mult >>> 16;
            final int algoId = ORDER[Integer.remainderUnsigned(shifted, 6)];
            final ByteGenerator gen = new ByteGenerator(algoId, seed + KEY);
            final int outputLen = Math.max(0, byteData.length - 5);
            final byte[] output = new byte[outputLen];
            for (int i = 0; i < outputLen; i++) {
                output[i] = (byte) ((byteData[i] & 0xFF) ^ gen.next());
            }
            return URLDecoder.decode(toPercentEncoding(output), "UTF-8");
        }

        private String toPercentEncoding(byte[] e) {
            StringBuilder sb = new StringBuilder();
            for (byte b : e) {
                String hex = Integer.toHexString(b & 0xFF);
                if (hex.length() < 2) {
                    hex = "0" + hex;
                }
                sb.append("%").append(hex);
            }
            return sb.toString();
        }
    }

    /**
     * NOTE: They also have .mp4 version of the videos in the html code -> For mobile devices Those are a bit smaller in size
     */
    public Object[] getDllink(final DownloadLink link, final Browser br) throws Exception {
        final XhamsterConfig cfg = PluginJsonConfig.get(this.getConfigInterface());
        return getDllink(link, br, cfg.getPreferredFormat());
    }

    /* Both arrays are sorted highest to lowest quality and share the same index per quality. */
    private static final int[]             ALL_HEIGHTS = new int[] { 2160, 1440, 1080, 960, 720, 480, 360, 240, 144 };
    private static final PreferredFormat[] ALL_FORMATS = new PreferredFormat[] { PreferredFormat.Q2160, PreferredFormat.Q1440, PreferredFormat.Q1080, PreferredFormat.Q960, PreferredFormat.Q720, PreferredFormat.Q480, PreferredFormat.Q360, PreferredFormat.Q240, PreferredFormat.Q144 };

    public Object[] getDllink(final DownloadLink link, final Browser br, final PreferredFormat selectedFormat) throws Exception {
        final Map<String, Object> hlsMap = new HashMap<String, Object>();
        final Map<Integer, Set<Object>> availableQualities = new HashMap<Integer, Set<Object>>();
        final boolean wantBest = selectedFormat == null || selectedFormat == PreferredFormat.BEST;
        int selectedIndex = 0;
        if (!wantBest) {
            while (selectedIndex < ALL_FORMATS.length && ALL_FORMATS[selectedIndex] != selectedFormat) {
                selectedIndex++;
            }
        }
        final int selectedQualityHeight = wantBest ? -1 : ALL_HEIGHTS[selectedIndex];
        final Object[] directHit = parseAvailableQualities(link, br, selectedQualityHeight, hlsMap, availableQualities);
        if (directHit != null) {
            return directHit;
        }
        /* 1) Requested quality, then successively lower ones. 2) Last resort: whatever higher quality is available. */
        for (int i = selectedIndex; i < ALL_HEIGHTS.length; i++) {
            final Object[] found = selectQuality(availableQualities, ALL_HEIGHTS[i]);
            if (found != null) {
                return found;
            }
        }
        for (int i = 0; i < selectedIndex; i++) {
            final Object[] found = selectQuality(availableQualities, ALL_HEIGHTS[i]);
            if (found != null) {
                return found;
            }
        }
        return null;
    }

    /** Returns {source, height} for the first available progressive URL at this height, else the first available HLS source, else null. */
    private Object[] selectQuality(final Map<Integer, Set<Object>> availableQualities, final int height) {
        final Set<Object> sources = availableQualities.get(height);
        if (sources == null) {
            return null;
        }
        for (final Object source : sources) {
            if (source instanceof String) {
                logger.info("Returning progressive quality: " + height + "|" + source);
                return new Object[] { source, height };
            }
        }
        for (final Object source : sources) {
            if (source instanceof HlsContainer) {
                logger.info("Returning hls quality: " + height + "|" + ((HlsContainer) source).getM3U8URL() + "|" + source);
                return new Object[] { source, height };
            }
        }
        return null;
    }

    /**
     * Parses window.initials JSON, collecting all available qualities into availableQualities/hlsMap. <br>
     * Returns a direct {source, height} hit if the requested quality was found (and, for progressive URLs, verified), else null.
     */
    private Object[] parseAvailableQualities(final DownloadLink link, final Browser br, final int selectedQualityHeight, final Map<String, Object> hlsMap, final Map<Integer, Set<Object>> availableQualities) throws Exception {
        try {
            String jsonStr = br.getRegex(">\\s*window\\.initials\\s*=\\s*(\\{.*?\\})\\s*;\\s*</").getMatch(0);
            // jsonStr = new Regex(IO.readFileToString(new File("C:\\Users\\Daniel Wilhelm\\Desktop\\xhamster.txt")),
            // ">\\s*window\\.initials\\s*=\\s*(\\{.*?\\})\\s*;\\s*</").getMatch(0);
            if (jsonStr == null) {
                logger.warning("Failed to find json source");
                return null;
            }
            final Map<String, Object> json = restoreFromString(jsonStr, TypeRef.MAP);
            if (Boolean.TRUE.equals(json.get("isVr"))) {
                logger.info("This is a VR video which most likely only has only one quality available via xplayerSettings2");
            }
            String xplayerRev = br.getRegex("\"xplayerRev\"\\s*:\\s*\"(.*?)\"").getMatch(0);
            Map<String, Object> hostMap = null;
            if (xplayerRev != null) {
                try {
                    xplayerRev = new Decoder().decode(xplayerRev);
                    hostMap = restoreFromString(xplayerRev, TypeRef.MAP);
                } catch (Exception e) {
                    logger.log(e);
                }
            }
            final Map<String, Object> videoModel = (Map<String, Object>) json.get("videoModel");
            if (videoModel != null) {
                final Map<String, Object> sources = (Map<String, Object>) videoModel.get("sources");
                /** 2025-07-03: Sometimes max progressive quality for map down below is 720p thus this is a better source. */
                final Map<String, Object> sources_mp4 = sources == null ? null : (Map<String, Object>) sources.get("mp4");
                if (sources_mp4 != null) {
                    final Iterator<Entry<String, Object>> iterator = sources_mp4.entrySet().iterator();
                    while (iterator.hasNext()) {
                        final Entry<String, Object> entry = iterator.next();
                        final String qualityStr = entry.getKey();
                        final int qualityHeight = Integer.parseInt(qualityStr.replaceFirst("(?i)p", ""));
                        final String url = entry.getValue().toString();
                        Set<Object> sourcesQuality = availableQualities.get(qualityHeight);
                        if (sourcesQuality == null) {
                            sourcesQuality = new LinkedHashSet<Object>();
                            availableQualities.put(qualityHeight, sourcesQuality);
                        }
                        // not verified
                        sourcesQuality.add(url);
                        if (qualityHeight == selectedQualityHeight) {
                            logger.info("Found preferred progressive quality(videoModel,url):" + qualityStr + "->" + url);
                            return new Object[] { url, selectedQualityHeight };
                        }
                    }
                }
            }
            final class VideoSourcesParser {
                private String rewriteHost(final String sourcePath, final String qualityStr, String url, Map<String, Object> hostMap) throws IOException {
                    final String host = new URL(url).getHost();
                    final String subdomain = new Regex(host, "^(.*?)\\.").getMatch(0);
                    final String domain = Browser.getHost(host, false);
                    if (subdomain != null && subdomain.endsWith("-h")) {
                        if (hostMap != null) {
                            for (Entry<String, Object> entry : hostMap.entrySet()) {
                                final Object hostMapping = entry.getValue();
                                if (!(hostMapping instanceof String)) {
                                    continue;
                                }
                                if (url.endsWith(".m3u8")) {
                                    if (sourcePath.contains("h264") && entry.getKey().contains("hls") && entry.getKey().contains("h264")) {
                                        return url.replaceFirst(host, (String) entry.getValue() + "." + domain);
                                    }
                                    if (sourcePath.contains("av1") && entry.getKey().contains("hls") && entry.getKey().contains("av1")) {
                                        return url.replaceFirst(host, (String) entry.getValue() + "." + domain);
                                    }
                                } else {
                                    if (sourcePath.contains("h264") && entry.getKey().contains("standard") && entry.getKey().contains("h264") && entry.getKey().contains(qualityStr)) {
                                        return url.replaceFirst(host, (String) entry.getValue() + "." + domain);
                                    }
                                    if (sourcePath.contains("av1") && entry.getKey().contains("standard") && entry.getKey().contains("av1") && entry.getKey().contains(qualityStr)) {
                                        return url.replaceFirst(host, (String) entry.getValue() + "." + domain);
                                    }
                                }
                            }
                        }
                        return null;
                    }
                    return url;
                }

                public Object[] parse(final Integer selectedQualityHeight, final String sourcePath, final List<Map<String, Object>> video_sources, Map<String, Object> hostMap) throws Exception {
                    if (video_sources == null || video_sources.size() == 0) {
                        return null;
                    }
                    for (final Map<String, Object> source : video_sources) {
                        final String qualityStr = (String) source.get("quality");
                        String url = (String) source.get("url");
                        url = decryptURL(br, url);
                        url = rewriteHost(sourcePath, qualityStr, url, hostMap);
                        if (url == null) {
                            logger.info("hostmapping failed for:" + url + hostMap + " " + qualityStr);
                            continue;
                        }
                        source.put("url", url);
                        if (StringUtils.containsIgnoreCase(new URL(url).getPath(), ".m3u8")) {
                            /* HLS */
                            if (hlsMap.size() == 0) {
                                hlsMap.putAll(source);
                                final Browser brc = br.cloneBrowser();
                                final String m3u8 = (String) hlsMap.get("url");
                                try {
                                    final List<HlsContainer> hlsQualities = HlsContainer.getHlsQualities(brc, m3u8);
                                    for (HlsContainer hlsQuality : hlsQualities) {
                                        final int qualityHeight = hlsQuality.getHeight();
                                        Set<Object> sourcesQuality = availableQualities.get(qualityHeight);
                                        if (sourcesQuality == null) {
                                            sourcesQuality = new LinkedHashSet<Object>();
                                            availableQualities.put(qualityHeight, sourcesQuality);
                                        }
                                        // not verified
                                        sourcesQuality.add(hlsQuality);
                                    }
                                } catch (Exception e) {
                                    logger.log(e);
                                }
                            }
                        } else {
                            /* Progressive */
                            final String qualityStrNumber = qualityStr.replaceFirst("(?i)p", "");
                            if (!qualityStrNumber.matches("\\d+")) {
                                /* Skip invalid items -> Most likely "auto" */
                                continue;
                            }
                            final int qualityHeight = Integer.parseInt(qualityStrNumber);
                            Set<Object> sourcesQuality = availableQualities.get(qualityHeight);
                            if (sourcesQuality == null) {
                                sourcesQuality = new LinkedHashSet<Object>();
                                availableQualities.put(qualityHeight, sourcesQuality);
                            }
                            /* We found the quality we were looking for. */
                            if (qualityHeight != selectedQualityHeight) {
                                // unverified
                                sourcesQuality.add(url);
                                continue;
                            }
                            if (verifyURL(url)) {
                                logger.info("Found preferred progressive quality(xplayerSettings,url):" + qualityStr + "->" + url);
                                return new Object[] { url, selectedQualityHeight };
                            } else {
                                logger.info("Sources(failed):" + qualityStr);
                                continue;
                            }
                        }
                    }
                    return null;
                }
            }
            if (hostMap == null) {
                hostMap = (Map<String, Object>) JavaScriptEngineFactory.walkJson(json, "hostMap");
            }
            final VideoSourcesParser parser = new VideoSourcesParser();
            if (!link.hasProperty(PROPERTY_VIDEOID)) {
                final Object videoIdRaw = JavaScriptEngineFactory.walkJson(json, "xplayerSettings/videoId");
                if (videoIdRaw != null) {
                    final String videoIdFromJson = videoIdRaw.toString();
                    logger.info("Found videoId via xplayerSettings/videoId: " + videoIdFromJson);
                    link.setProperty(PROPERTY_VIDEOID, videoIdFromJson);
                }
            }
            for (String sourcePath : new String[] { "xplayerSettings2/sources/standard/mp4", "xplayerSettings/sources/standard/mp4", "xplayerSettings2/sources/standard/h264", "xplayerSettings/sources/standard/h264", "xplayerSettings2/sources/standard/av1", "xplayerSettings/sources/standard/av1" }) {
                final Object[] selectedVideoSource = parser.parse(selectedQualityHeight, sourcePath, (List<Map<String, Object>>) JavaScriptEngineFactory.walkJson(json, sourcePath), hostMap);
                if (selectedVideoSource != null) {
                    return selectedVideoSource;
                }
            }
            return null;
        } catch (final JSonMapperException e) {
            logger.log(e);
            return null;
        }
    }

    private static Map<String, String> XOR = new HashMap<String, String>();

    public boolean verifyURL(String url) throws IOException, PluginException {
        URLConnectionAdapter con = null;
        final Browser br2 = br.cloneBrowser();
        try {
            con = br2.openHeadConnection(url);
            if (!looksLikeDownloadableContent(con)) {
                br2.followConnection(true);
                throw new IOException();
            }
            return true;
        } catch (final IOException e) {
            logger.log(e);
            return false;
        } finally {
            try {
                con.disconnect();
            } catch (final Exception e) {
            }
        }
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception {
        handleDownload(link, null);
    }

    @Override
    public void handlePremium(final DownloadLink link, final Account account) throws Exception {
        handleDownload(link, account);
    }

    @SuppressWarnings("deprecation")
    public void handleDownload(final DownloadLink link, final Account account) throws Exception {
        requestFileInformation(link, account);
        final String contentURL = getCorrectedURL(link.getPluginPatternMatcher());
        final boolean isPremiumURL = isPremiumURL(contentURL);
        if (StringUtils.isEmpty(dllink) && !isPremiumURL) {
            // Access the page again to get a new direct link because by checking the availability the first linkisn't valid anymore
            if (isPasswordProtected(br)) {
                final boolean passwordHandlingBroken = true;
                if (passwordHandlingBroken) {
                    throw new PluginException(LinkStatus.ERROR_FATAL, "Password-protected handling broken");
                }
                String passCode = link.getDownloadPassword();
                if (passCode == null) {
                    passCode = getUserInput("Password?", link);
                }
                if (DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
                    /* New way */
                    final String videoID = getFID(link);
                    if (videoID == null) {
                        /* This should never happen */
                        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                    }
                    final Browser brc = br.cloneBrowser();
                    /* 2020-09-03: Browser sends crypted password but uncrypted password seems to work fine too */
                    final String json = String.format("[{\"name\":\"entityUnlockModelSync\",\"requestData\":{\"model\":{\"id\":null,\"$id\":\"c280e6b4-d696-479c-bb7d-eb0627d36fb1\",\"modelName\":\"entityUnlockModel\",\"itemState\":\"changed\",\"password\":%s,\"entityModel\":\"videoModel\",\"entityID\":%s}}}]", encodeToJSON(passCode), encodeToJSON(videoID));
                    brc.getHeaders().put("x-requested-with", "XMLHttpRequest");
                    brc.getHeaders().put("content-type", "text/plain");
                    brc.getHeaders().put("accept", "*/*");
                    brc.postPageRaw("/x-api", json);
                    /*
                     * 2020-09-03: E.g. wrong password:
                     * [{"name":"entityUnlockModelSync","extras":{"result":false,"error":{"password":"Falsches Passwort"}},"responseData":{
                     * "$id":"c280e6b4-d696-479c-bb7d-eb0627d36fb1"}}]
                     */
                    if (brc.containsHTML("\"password\"")) {
                        link.setDownloadPassword(null);
                        throw new PluginException(LinkStatus.ERROR_RETRY, "Wrong password entered");
                    }
                    link.setDownloadPassword(passCode);
                    /*
                     * 2020-09-03: WTF:
                     * [{"name":"entityUnlockModelSync","extras":{"result":false,"showCaptcha":true,"code":"403 Forbidden"},"responseData":{
                     * "$id":"c280e6b4-d696-479c-bb7d-eb0627d36fb1"}}]
                     */
                } else {
                    /* Old way */
                    br.postPage(br.getURL(), "password=" + Encoding.urlEncode(passCode));
                    if (isPasswordProtected(br)) {
                        link.setDownloadPassword(null);
                        throw new PluginException(LinkStatus.ERROR_RETRY, "Wrong password entered");
                    }
                    link.setDownloadPassword(passCode);
                }
            } else {
                final Object[] ret = getDllink(link, br);
                if (ret != null) {
                    if (ret[0] instanceof URL) {
                        dllink = ((URL) ret[0]).toExternalForm();
                    } else if (ret[0] instanceof String) {
                        dllink = (String) ret[0];
                    } else if (ret[0] instanceof HlsContainer) {
                        dllink = ((HlsContainer) ret[0]).getM3U8URL();
                    } else {
                        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                    }
                }
            }
        }
        if (StringUtils.isEmpty(dllink)) {
            final String ageVerificationText = "Add age verified account or switch IP GEO-location.";
            final String onlyforFriendsWithThisName = isVideoOnlyForFriendsOf(br);
            if (onlyforFriendsWithThisName != null) {
                throw new AccountRequiredException("You need to be friends with " + onlyforFriendsWithThisName + " to access this content.");
            } else if (this.isVideoOnlyForFriends(br)) {
                throw new AccountRequiredException("You need to be friends with the uploader to access this content.");
            } else if (isPaidContent(br)) {
                throw new AccountRequiredException("Paid content");
            } else if (isPremiumURL) {
                throw new AccountRequiredException("Paid content & trailer download failed or no trailer available or trailer not accessible due to age verification required");
            } else if (br.containsHTML("\"ageVerificationNeeded\"\\s*:\\s*true")) {
                throw new AccountRequiredException(ageVerificationText);
            } else if (br.containsHTML("ageVerificationBannerProps")) {
                throw new AccountRequiredException(ageVerificationText);
            } else if (br.containsHTML("class=\"trailer-sfw-notice__action\"")) {
                /* 2026-01-06: faphouse.com "Verify your age to watch this trailer" e.g. /videos/Y5oa3v */
                throw new AccountRequiredException(ageVerificationText);
            } else {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
        }
        if (StringUtils.containsIgnoreCase(dllink, ".m3u8")) {
            /* 2021-02-01: HLS download */
            br.getPage(this.dllink);
            final String m3u8URL;
            final List<HlsContainer> hlsContainers = HlsContainer.getHlsQualities(this.br);
            if (hlsContainers.size() == 0) {
                final List<M3U8Playlist> m3u8 = M3U8Playlist.parseM3U8(this.br);
                if (m3u8.size() == 0) {
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
                m3u8URL = dllink;
            } else {
                HlsContainer chosenQuality = null;
                final int preferredVideoQualityHeight = getPreferredQualityHeight();
                for (final HlsContainer container : hlsContainers) {
                    if (container.getHeight() == preferredVideoQualityHeight) {
                        logger.info("Found preferred quality: " + preferredVideoQualityHeight);
                        chosenQuality = container;
                        break;
                    }
                }
                if (chosenQuality == null) {
                    /* Best quality */
                    chosenQuality = HlsContainer.findBestVideoByBandwidth(hlsContainers);
                }
                m3u8URL = chosenQuality.getStreamURL();
            }
            if (m3u8URL == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            checkFFmpeg(link, "Download a HLS Stream");
            dl = new HLSDownloader(link, br, m3u8URL);
            dl.startDownload();
        } else {
            boolean resume = true;
            if (link.getBooleanProperty(NORESUME, false)) {
                resume = false;
            }
            dl = new jd.plugins.BrowserAdapter().openDownload(br, link, this.dllink, resume, 0);
            handleConnectionErrors(br, dl.getConnection());
            dl.startDownload();
        }
    }

    public void login(final Account account, final String checkURL, final boolean force) throws Exception {
        synchronized (account) {
            // used in finally to restore browser redirect status.
            br.setCookiesExclusive(true);
            /**
             * 2020-01-31: They got their free page xhamster.com and paid faphouse.com. <br>
             * This plugin will always try to login into both. <br>
             * Free users can also login via their premium page but they just cannot watch anything or only trailers. <br>
             * 2025-06-13: Users can now also create sole faphouse.com accounts whose login credentials will not work for xhamster.com! A
             * user can also have a sole faphouse.com account with working login credentials but no premium subscription.
             */
            boolean forceLogincheckFree = force;
            boolean forceLogincheckPremium = force;
            if (checkURL != null && force) {
                /* Custom check-URL given -> Only check free or premium login depending on the link -> Speeds things up. */
                if (isPremiumURL(checkURL)) {
                    forceLogincheckFree = false;
                    // forceLogincheckPremium = true;
                } else {
                    // forceLogincheckFree = true;
                    forceLogincheckPremium = false;
                }
            }
            boolean freeLoginSuccess = false;
            AccountInvalidException freeLoginFailedException = null;
            if (this.isPremiumOnlyAccount(account)) {
                logger.info("Skipping free login because this account is known to be premium only (= " + this.getPremiumDomain(account, true) + " only)");
                freeLoginSuccess = false;
            } else {
                try {
                    this.loginFree(br, account, checkURL, forceLogincheckFree);
                    freeLoginSuccess = true;
                } catch (final AccountInvalidException aie) {
                    logger.log(aie);
                    logger.info("Free login failed -> Continue for now to check if premium login is possible");
                    freeLoginFailedException = aie;
                }
            }
            this.loginPremium(br, account, checkURL, forceLogincheckPremium);
            /* Premium login success but that does not mean that this account is a premium account! */
            if (account.getType() != AccountType.PREMIUM && !freeLoginSuccess) {
                if (freeLoginFailedException != null) {
                    throw freeLoginFailedException;
                } else {
                    throw new AccountInvalidException("Account cannot be used for xhamster.com login and at the same time is not a " + this.getPremiumDomain(account, true) + " premium account which means there is no point in using it with JDownloader.");
                }
            }
            if (!freeLoginSuccess) {
                account.setProperty(PROPERTY_ACCOUNT_TIMESTAMP_LAST_TIME_PREMIUM_ONLY_ACCOUNT, System.currentTimeMillis());
            } else {
                account.removeProperty(PROPERTY_ACCOUNT_TIMESTAMP_LAST_TIME_PREMIUM_ONLY_ACCOUNT);
            }
            /* Fallback: Double-check to make sure that our target-URL has been accessed. */
            if (checkURL != null) {
                final URL customCheckURL = new URL(checkURL);
                if (br.getURL() == null || !br.getURL().endsWith(customCheckURL.getPath())) {
                    br.getPage(checkURL);
                }
            }
        }
    }

    private void loginFree(final Browser br, final Account account, final String customCheckURL, final boolean validateCookies) throws IOException, PluginException, InterruptedException {
        /* Nullification */
        String freeDomain = this.getFreeDomain(account, null);
        if (freeDomain == null) {
            logger.info("Determining current free domain");
            if (customCheckURL != null && !isPremiumURL(customCheckURL)) {
                br.getPage(customCheckURL);
            } else {
                br.getPage("https://" + this.getHost() + "/");
            }
            freeDomain = br.getHost();
            logger.info("Current free domain is: " + freeDomain);
            this.setFreeDomain(account, freeDomain);
        }
        final Cookies cookies = account.loadCookies("");
        if (cookies != null) {
            logger.info("Trying free cookie login");
            this.setCookies(cookies);
            if (!validateCookies) {
                /* Do not check cookies */
                return;
            }
            if (checkLoginFree(br, account, customCheckURL)) {
                freeDomain = br.getHost();
                logger.info("Free cookie login successful | domain: " + freeDomain);
                /* Save new cookie timestamp */
                account.saveCookies(br.getCookies(br.getHost()), "");
                this.setFreeDomain(account, freeDomain);
                return;
            }
            /* Try full login */
            logger.info("Free cookie login failed");
            br.clearCookies(null);
            prepBr(this, br);
        }
        logger.info("Performing full login");
        /* Only access URL if it hasn't been accessed before */
        br.getPage("https://" + freeDomain + "/");
        final String urlBeforeLogin = br.getURL();
        String siteKeyV3 = PluginJSonUtils.getJson(br, "recaptchaKeyV3");
        if (StringUtils.isEmpty(siteKeyV3)) {
            /* 2023-09-11 */
            siteKeyV3 = PluginJSonUtils.getJson(br, "recaptchaEnterpriseKeyV3");
        }
        final String siteKey = PluginJSonUtils.getJson(br, "recaptchaKey");
        final String id = createID();
        final String requestdataFormat = "[{\"name\":\"authorizedUserModelSync\",\"requestData\":{\"model\":{\"id\":null,\"$id\":%s,\"modelName\":\"authorizedUserModel\",\"itemState\":\"unchanged\"},\"trusted\":true,\"username\":%s,\"password\":%s,\"remember\":1,\"redirectURL\":null,\"captcha\":\"\",\"g-recaptcha-response\":%s}}]";
        final String requestdataFormatTwoFa = "[{\"name\":\"authorizedUserModelSync\",\"requestData\":{\"model\":{\"id\":null,\"$id\":%s,\"modelName\":\"authorizedUserModel\",\"itemState\":\"unchanged\"},\"username\":%s,\"password\":%s,\"remember\":1,\"redirectURL\":null,\"captcha\":\"\",\"trusted\":true,\"secondFactorToken\":%s}}]";
        final String requestdataFormatCaptcha = "[{\"name\":\"authorizedUserModelSync\",\"requestData\":{\"model\":{\"id\":null,\"$id\":%s,\"modelName\":\"authorizedUserModel\",\"itemState\":\"unchanged\"},\"username\":%s,\"password\":%s,\"remember\":1,\"redirectURL\":null,\"captcha\":\"\",\"trusted\":true,\"g-recaptcha-response\":%s}}]";
        String requestData = String.format(requestdataFormat, encodeToJSON(id), encodeToJSON(account.getUser()), encodeToJSON(account.getPass()), encodeToJSON(""));
        final Browser brc = br.cloneBrowser();
        brc.getHeaders().put("X-Requested-With", "XMLHttpRequest");
        brc.postPageRaw("/x-api", requestData);
        if (twoFaLoginRequired(brc)) {
            logger.info("2FA code required");
            final String twoFACode = this.getTwoFACode(account, "\\d{6}");
            logger.info("Submitting 2FA code");
            requestData = String.format(requestdataFormatTwoFa, encodeToJSON(id), encodeToJSON(account.getUser()), encodeToJSON(account.getPass()), encodeToJSON(twoFACode));
            brc.postPageRaw("/x-api", requestData);
            if (brc.containsHTML("\"invalidToken\":\\s*true")) {
                throw new AccountInvalidException(org.jdownloader.gui.translate._GUI.T.jd_gui_swing_components_AccountDialog_2FA_login_invalid());
            }
            logger.info("2FA login successful");
        }
        if (brc.containsHTML("showCaptcha\":true")) {
            logger.info("Captcha required");
            final String recaptchaV2Response;
            if (!StringUtils.isEmpty(siteKeyV3)) {
                /* 2020-03-17 */
                recaptchaV2Response = getCaptchaHelperHostPluginRecaptchaV2Invisible(this, brc, siteKeyV3).getToken();
            } else {
                /* Old */
                recaptchaV2Response = new CaptchaHelperHostPluginRecaptchaV2(this, brc, siteKey).getToken();
            }
            requestData = String.format(requestdataFormatCaptcha, encodeToJSON(id), encodeToJSON(account.getUser()), encodeToJSON(account.getPass()), encodeToJSON(recaptchaV2Response));
            /* TODO: Fix this */
            brc.postPageRaw("/x-api", requestData);
            if (twoFaLoginRequired(brc)) {
                logger.info("Looks like user has entered invalid 2FA token");
                throw new AccountInvalidException(org.jdownloader.gui.translate._GUI.T.jd_gui_swing_components_AccountDialog_2FA_login_invalid());
            }
        }
        /* First login or not a premium account? One more step required! */
        if (this.getMagicPremiumLoginURL(account) == null) {
            if (!this.checkLoginFree(br, account, urlBeforeLogin)) {
                /* This should never happen! */
                throw new AccountInvalidException();
            }
        }
        account.saveCookies(brc.getCookies(br.getHost()), "");
    }

    private boolean twoFaLoginRequired(final Browser br) {
        return br.containsHTML("\"secondFactorRequired\":\\s*true");
    }

    private boolean checkLoginFree(final Browser br, final Account account, final String customCheckURL) throws IOException {
        final String fallbackDomain = br.getHost() != null ? br.getHost() : getHost();
        final String freeDomain = this.getFreeDomain(account, fallbackDomain);
        if (customCheckURL == null || isPremiumURL(customCheckURL)) {
            br.getPage("https://" + freeDomain + "/");
        } else {
            final String customCheckURLWithCorrectDomain = customCheckURL.replaceFirst(Browser.getHost(customCheckURL, true), freeDomain);
            br.getPage(customCheckURLWithCorrectDomain);
        }
        account.setProperty(PROPERTY_ACCOUNT_LAST_USED_FREE_DOMAIN, br.getHost());
        if (!isLoggedInHTMLFree(br)) {
            logger.info("Free cookie login failed");
            return false;
        }
        logger.info("Free cookie login successful");
        /* Save new cookie timestamp */
        account.saveCookies(br.getCookies(br.getHost()), "");
        String premiumLoginLink = br.getRegex("\"(https?://[^/]+/faphouse/out\\?xhMedium=[^\"]+)\"").getMatch(0);
        if (premiumLoginLink == null) {
            /* 2024-03-25 */
            premiumLoginLink = br.getRegex("\"(https?://[^/]+/fh/out\\?url=[^\"]+)\"").getMatch(0);
        }
        if (premiumLoginLink != null) {
            /* Premium login is possible. This does not mean that this is a premium account!! */
            account.setProperty(PROPERTY_ACCOUNT_PREMIUM_LOGIN_URL, premiumLoginLink);
        } else {
            account.removeProperty(PROPERTY_ACCOUNT_PREMIUM_LOGIN_URL);
            account.clearCookies(COOKIE_KEY_PREMIUM);
        }
        return true;
    }

    private boolean isLoggedInHTMLFree(final Browser br) {
        return br.containsHTML("class\\s*=\\s*\"user-section-row\"");
    }

    /** Use this for faphouse.com */
    private boolean isLoggedinHTMLPremium(final Browser br, final Account account) {
        final String subscriptionStatus = PluginJSonUtils.getJson(br, "userHasSubscription");
        final String currentUserId = PluginJSonUtils.getJson(br, "currentUserId");
        if (subscriptionStatus == null || subscriptionStatus.equals("null") && (currentUserId == null || currentUserId.equals("null"))) {
            /* We are not logged in */
            return false;
        }
        /* We are logged in -> Determine premium status. Return false if this is not a premium account. */
        /**
         * Developer: It is crucial to set the account type here in order for the handling afterwards to work correct. <br>
         * DO NOT TOUCH THIS!
         */
        if ("true".equals(subscriptionStatus)) {
            account.setType(AccountType.PREMIUM);
        } else {
            account.setType(AccountType.FREE);
        }
        return true;
    }

    private void loginPremium(final Browser br, final Account account, final String customCheckURL, final boolean validateCookies) throws IOException, PluginException, InterruptedException {
        final Cookies premiumCookies = account.loadCookies(COOKIE_KEY_PREMIUM);
        if (premiumCookies != null) {
            String premiumDomain = this.getPremiumDomain(account, true);
            this.setCookies(premiumCookies);
            if (!validateCookies) {
                return;
            }
            if (this.checkLoginPremium(br, account, customCheckURL)) {
                premiumDomain = br.getHost();
                logger.info("Premium cookie login successful | Domain: " + premiumDomain);
                account.saveCookies(br.getCookies(premiumDomain), COOKIE_KEY_PREMIUM);
                this.setPremiumDomain(account, premiumDomain);
                return;
            }
            logger.info("Premium cookie login failed");
            br.clearCookies(premiumDomain);
            prepBr(this, br);
        }
        final String magicPremiumLoginURL = getMagicPremiumLoginURL(account);
        if (magicPremiumLoginURL != null) {
            /* Magic link from xhamster.com which will redirect to faphouse.com and should grant us premium login cookies. */
            logger.info("Attempting premium login via magic link");
            br.getPage(magicPremiumLoginURL);
            final String redirecturl = br.getRegex("http-equiv=\"refresh\" content=\"\\d+; url=(https?://[^\"]+)").getMatch(0);
            if (redirecturl != null) {
                br.getPage(redirecturl);
            } else {
                logger.warning("Failed to find redirect to premium domain -> Possible login failure");
            }
            if (isLoggedinHTMLPremium(br, account)) {
                final String premiumDomain = br.getHost();
                logger.info("Premium login via magic link was successful | Domain: " + premiumDomain);
                account.saveCookies(br.getCookies(premiumDomain), COOKIE_KEY_PREMIUM);
                this.setPremiumDomain(account, premiumDomain);
                return;
            }
            logger.info("Simple login via magic link failed --> Attempting advanced magic link login");
            extendedMagicLinkLogin: if (true) {
                final String callback_url_urlencoded = br.getRegex("callback_url=(http[^\"]+)").getMatch(0);
                if (callback_url_urlencoded == null) {
                    logger.warning("Magic link login: Failed to find callback_url");
                    break extendedMagicLinkLogin;
                }
                final String callback_url_urldecoded = Encoding.htmlDecode(callback_url_urlencoded);
                final String callback_url_raw = UrlQuery.parse(callback_url_urldecoded).get("url");
                if (callback_url_raw == null) {
                    logger.warning("Magic link login: Failed to find callback_url_raw");
                    break extendedMagicLinkLogin;
                }
                final String callback_url = callback_url_raw + "&authType=2";
                br.postPageRaw("/api/auth/xh-one-tap-frame", "{\"isSubscribedToUpdates\":0,\"callbackUrl\":\"https://" + domain_premium + "/auth/one-tap?url=" + callback_url + "\"}");
                final Map<String, Object> entries = JSonStorage.restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
                final String status = (String) entries.get("status");
                if (!StringUtils.equalsIgnoreCase(status, "success")) {
                    logger.warning("Magic link login: Failed to login");
                    break extendedMagicLinkLogin;
                }
                final Map<String, Object> data = (Map<String, Object>) entries.get("data");
                final String redirectUrl = data.get("redirectUrl").toString();
                br.getPage(redirectUrl);
                if (isLoggedinHTMLPremium(br, account)) {
                    final String premiumDomain = br.getHost();
                    logger.info("Extended premium login via magic link was successful | Domain: " + premiumDomain);
                    account.saveCookies(br.getCookies(domain_premium), COOKIE_KEY_PREMIUM);
                    this.setPremiumDomain(account, premiumDomain);
                    return;
                }
            }
        }
        logger.info("Performing full login");
        br.clearCookies(br.getHost());
        prepBr(this, br);
        logger.info("Performing full premium login");
        String recaptchaV2Response = "";
        br.getPage("https://" + domain_premium + "/");
        final Browser brc = br.cloneBrowser();
        /* 2025-06-13: No login captcha required */
        final boolean askForCaptcha = false;
        if (askForCaptcha) {
            String rcKey = br.getRegex("data-site-key=\"([^\"]+)\"").getMatch(0);
            if (rcKey == null) {
                /* Fallback: reCaptchaKey timestamp: 2020-08-04 */
                rcKey = "6LfoawAVAAAAADDXDc7xDBOkr1FQqdfUrEH5Z7up";
                logger.info("Using fallback value for reCaptchaKey: " + rcKey);
            }
            recaptchaV2Response = getCaptchaHelperHostPluginRecaptchaV2Invisible(this, brc, rcKey).getToken();
        }
        final String csrftoken = br.getRegex("data-name=\"csrf-token\" content=\"([^<>\"]+)\"").getMatch(0);
        if (csrftoken != null) {
            brc.getHeaders().put("x-csrf-token", csrftoken);
        } else {
            logger.warning("Failed to find csrftoken --> Premium login might fail because of this");
        }
        /*
         * trackingParamsBag: Use default value which when base64Decoded resolves to:
         * {"promo_id":"","video_id":null,"studio_id":null,"producer_id":null,"orientation":"straight","ml_page":"main_page",
         * "ml_page_value_id":null,"ml_page_value":null,"ml_page_number":null}
         */
        brc.postPageRaw("/api/auth/signin", String.format("{\"login\":%s,\"password\":%s,\"rememberMe\":\"1\",\"recaptcha\":%s,\"trackingParamsBag\":\"eyJwcm9tb19pZCI6IiIsInZpZGVvX2lkIjpudWxsLCJzdHVkaW9faWQiOm51bGwsInByb2R1Y2VyX2lkIjpudWxsLCJvcmllbnRhdGlvbiI6InN0cmFpZ2h0IiwibWxfcGFnZSI6Im1haW5fcGFnZSIsIm1sX3BhZ2VfdmFsdWVfaWQiOm51bGwsIm1sX3BhZ2VfdmFsdWUiOm51bGwsIm1sX3BhZ2VfbnVtYmVyIjpudWxsfQ==\"}", encodeToJSON(account.getUser()), encodeToJSON(account.getPass()), encodeToJSON(recaptchaV2Response)));
        final Map<String, Object> entries = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
        /* e.g. error response: { "errors": { "_global": [ "Invalid credentials" ] }, "userId": null, "hasGoldSubscription": false} */
        final Object errorsO = entries.get("errors");
        if (errorsO != null) {
            throw new AccountInvalidException();
        }
        if (!Boolean.TRUE.equals(entries.get("success"))) {
            throw new AccountInvalidException();
        }
        logger.info("Login successful");
        account.saveCookies(brc.getCookies(domain_premium), COOKIE_KEY_PREMIUM);
        if (Boolean.TRUE.equals(entries.get("hasGoldSubscription"))) {
            account.setType(AccountType.PREMIUM);
        } else {
            account.setType(AccountType.FREE);
        }
    }

    /** Typically returns https://xy.xhamster.com/faphouse/out?xhMedium=button */
    private String getMagicPremiumLoginURL(final Account account) {
        return account.getStringProperty(PROPERTY_ACCOUNT_PREMIUM_LOGIN_URL);
    }

    /** Checks premium login status and sets AccountInfo */
    private boolean checkLoginPremium(final Browser br, final Account account, String checkURL) throws IOException {
        if (checkURL == null || !isPremiumURL(checkURL)) {
            checkURL = "https://" + this.getPremiumDomain(account, true) + "/en";
        }
        /* Check via html */
        br.getPage(checkURL);
        return this.isLoggedinHTMLPremium(br, account);
    }

    protected CaptchaHelperHostPluginRecaptchaV2 getCaptchaHelperHostPluginRecaptchaV2Invisible(PluginForHost plugin, Browser br, final String key) throws PluginException {
        return new CaptchaHelperHostPluginRecaptchaV2(this, br, key) {
            @Override
            public org.jdownloader.captcha.v2.challenge.recaptcha.v2.AbstractRecaptchaV2.TYPE getType() {
                return TYPE.INVISIBLE;
            }
        };
    }

    private String createID() {
        StringBuffer result = new StringBuffer();
        byte bytes[] = new byte[16];
        SecureRandom random = new SecureRandom();
        random.nextBytes(bytes);
        if (bytes[6] == 15) {
            bytes[6] |= 64;
        }
        if (bytes[8] == 63) {
            bytes[8] |= 128;
        }
        for (int i = 0; i < bytes.length; i++) {
            result.append(String.format(Locale.ROOT, "%02x", bytes[i] & 0xFF));
            if (i == 3 || i == 5 || i == 7 || i == 9) {
                result.append("-");
            }
        }
        return result.toString();
    }

    @Override
    public AccountInfo fetchAccountInfo(final Account account) throws Exception {
        login(account, null, true);
        final AccountInfo ai = new AccountInfo();
        if (AccountType.PREMIUM.equals(account.getType()) || AccountType.LIFETIME.equals(account.getType())) {
            /* Check vja ajax request -> json */
            logger.info("Fetching detailed premium account information");
            br.getPage(this.getPremiumAPIBase(account) + "/subscription/get");
            /**
             * Returns "null" (without quotation mark) if cookies are valid but this is not a premium account. </br> Redirects to main page
             * if cookies are invalid. </br> Return json if cookies are valid. </br> Can also return json along with http response code 400
             * for valid cookies but user is non-premium.
             */
            ai.setUnlimitedTraffic();
            /* Premium domain cookies are valid and we can expect json */
            /*
             * E.g. error 400 for free users:
             * {"errors":{"_global":["Payment system temporary unavailable. Please try later."]},"userId":1234567}
             */
            final Map<String, Object> entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
            long expireTimestamp = 0;
            final String expireStr = (String) entries.get("expiredAt");
            final boolean isLifetime = ((Boolean) entries.get("isLifetime")).booleanValue();
            final boolean isTrial = ((Boolean) entries.get("isTrial")).booleanValue();
            final boolean hasGoldSubscription = ((Boolean) entries.get("hasGoldSubscription")).booleanValue();
            final Boolean isRebillEnabled = (Boolean) entries.get("isRebillEnabled");
            if (!StringUtils.isEmpty(expireStr)) {
                if (expireStr.matches("^\\d{1,2} [A-Za-z]+ \\d{4}$")) {
                    /* 2024-03-25 */
                    expireTimestamp = TimeFormatter.getMilliSeconds(expireStr, "dd MMM yyyy", Locale.ENGLISH);
                } else {
                    expireTimestamp = TimeFormatter.getMilliSeconds(expireStr, "yyyy-MM-dd HH:mm:ss", Locale.ENGLISH);
                }
            }
            if (isLifetime || Boolean.TRUE.equals(hasGoldSubscription) || isTrial || expireTimestamp > System.currentTimeMillis()) {
                if (isLifetime) {
                    account.setType(AccountType.LIFETIME);
                } else {
                    account.setType(AccountType.PREMIUM);
                }
                String accountStatusText;
                if (Boolean.TRUE.equals(isTrial)) {
                    /* Trial account */
                    accountStatusText = "Trial Account";
                } else {
                    accountStatusText = account.getType().getLabel();
                }
                /* Do not set expire date and rebill status for lifetime accounts. */
                if (!isLifetime) {
                    if (expireTimestamp > System.currentTimeMillis()) {
                        ai.setValidUntil(expireTimestamp, br);
                    } else {
                        logger.warning("Failed to find premium/trial expire date");
                    }
                    if (Boolean.TRUE.equals(isRebillEnabled)) {
                        accountStatusText += " | Rebill: Yes";
                    } else {
                        accountStatusText += " | Rebill: No";
                    }
                }
                logger.info("Obtaining account download limits");
                br.getPage(this.getPremiumAPIBase(account) + "/user/download-limits");
                final Map<String, Object> limitresponse = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
                /* E.g. {"isLimitReached":false,"monthlyDownloads":{"limit":300,"available":299}} */
                final Map<String, Object> monthlyDownloads = (Map<String, Object>) limitresponse.get("monthlyDownloads");
                final int monthlyDownloadsLeft = ((Number) monthlyDownloads.get("available")).intValue();
                final int monthlyDownloadsMax = ((Number) monthlyDownloads.get("limit")).intValue();
                accountStatusText += " | Monthly DLs left: " + monthlyDownloadsLeft + "/" + monthlyDownloads.get("limit");
                ai.setStatus(accountStatusText);
                /* Store these values, they help improve error handling in premium download handling. */
                account.setProperty(PROPERTY_ACCOUNT_PREMIUM_MONTHLY_OFFICIAL_DOWNLOADS_LEFT, monthlyDownloadsLeft);
                account.setProperty(PROPERTY_ACCOUNT_PREMIUM_MONTHLY_OFFICIAL_DOWNLOADS_MAX, monthlyDownloadsMax);
                checkPremiumOfficialDownloadsLimitReached(account);
                /* Double-check */
                if (PluginJsonConfig.get(this.getConfigInterface()).getPremiumDownloadMode() == PremiumDownloadMode.OFFICIAL_DOWNLOAD_ONLY && Boolean.TRUE.equals(limitresponse.get("isLimitReached"))) {
                    throwExceptionPremiumMonthlyDownloadLimitReached(account);
                    /* Unreachable code */
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
            } else {
                /* Expired premium or free account */
                account.setType(AccountType.FREE);
            }
        } else {
            account.setType(AccountType.FREE);
        }
        return ai;
    }

    /**
     * Checks if monthly download limit has been reached based on values stored on Account object. <br>
     * Throws exception if user allows official downloads only && limit has been reached.
     *
     * @throws PluginException
     */
    private void checkPremiumOfficialDownloadsLimitReached(final Account account) throws PluginException {
        if (PluginJsonConfig.get(this.getConfigInterface()).getPremiumDownloadMode() == PremiumDownloadMode.OFFICIAL_DOWNLOAD_ONLY && this.getPremiumMonthlyOfficialDownloadsLeft(account) == 0) {
            throwExceptionPremiumMonthlyDownloadLimitReached(account);
            /* Unreachable code */
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
    }

    /** Returns 0-unlimited as downloads left, returns -1 if that number is unknown. */
    private int getPremiumMonthlyOfficialDownloadsLeft(final Account account) {
        return account.getIntegerProperty(PROPERTY_ACCOUNT_PREMIUM_MONTHLY_OFFICIAL_DOWNLOADS_LEFT, -1);
    }

    /** Returns monthly max official downloads limit. */
    private int getPremiumMonthlyOfficialDownloadsMax(final Account account) {
        /* Fallback values obtained from website. */
        /**
         * 2026-03-27: <br>
         * Normal premium: 5 <br>
         * Ultra: 500 <br>
         * Lifetime: 300
         */
        final int fallbackValue;
        if (AccountType.LIFETIME == account.getType()) {
            fallbackValue = 300;
        } else {
            fallbackValue = 5;
        }
        return account.getIntegerProperty(PROPERTY_ACCOUNT_PREMIUM_MONTHLY_OFFICIAL_DOWNLOADS_MAX, fallbackValue);
    }

    private void throwExceptionPremiumMonthlyDownloadLimitReached(final Account account) throws AccountUnavailableException {
        final int monthlyDownloadsMax = this.getPremiumMonthlyOfficialDownloadsMax(account);
        throw new AccountUnavailableException("Reached monthly official downloads limit of " + monthlyDownloadsMax + " | Purchase more downloads, try again next month or update plugin settings to allow stream download as fallback", 1 * 60 * 1000l);
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return Integer.MAX_VALUE;
    }

    @Override
    public int getMaxSimultanPremiumDownloadNum() {
        return Integer.MAX_VALUE;
    }

    @Override
    public Class<? extends XhamsterConfig> getConfigInterface() {
        return XhamsterConfig.class;
    }
}