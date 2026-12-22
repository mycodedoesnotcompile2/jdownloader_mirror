//jDownloader - Downloadmanager
//Copyright (C) 2009  JD-Team support@jdownloader.org
//
//This program is free software: you can redistribute it and/or modify
//it under the terms of the GNU General Public License as published by
//the Free Software Foundation, either version 3 of the License, or
//(at your option) any later version.
//
//This program is distributed in the hope that it will be useful,
//but WITHOUT ANY WARRANTY; without even the implied warranty of
//MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
//GNU General Public License for more details.
//
//You should have received a copy of the GNU General Public License
//along with this program.  If not, see <http://www.gnu.org/licenses/>.
package jd.plugins.hoster;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.appwork.storage.config.annotations.AboutConfig;
import org.appwork.storage.config.annotations.DefaultBooleanValue;
import org.appwork.utils.StringUtils;
import org.appwork.utils.parser.UrlQuery;
import org.jdownloader.downloader.hls.HLSDownloader;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.plugins.components.hls.HlsContainer;
import org.jdownloader.plugins.config.Order;
import org.jdownloader.plugins.config.PluginConfigInterface;
import org.jdownloader.plugins.config.PluginHost;
import org.jdownloader.plugins.config.Type;
import org.jdownloader.plugins.controller.LazyPlugin;
import org.jdownloader.scripting.JavaScriptEngineFactory;
import org.jdownloader.translate._JDT;

import jd.PluginWrapper;
import jd.controlling.AccountController;
import jd.controlling.linkcrawler.LinkCrawlerDeepInspector;
import jd.http.Browser;
import jd.http.Cookies;
import jd.http.URLConnectionAdapter;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.parser.html.Form;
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
import jd.plugins.PluginDependencies;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;
import jd.plugins.decrypter.JulesjordanComDecrypter;

@HostPlugin(revision = "$Revision: 54395 $", interfaceVersion = 3, names = {}, urls = {})
@PluginDependencies(dependencies = { JulesjordanComDecrypter.class })
public class JulesjordanCom extends PluginForHost {
    public JulesjordanCom(PluginWrapper wrapper) {
        super(wrapper);
        this.enablePremium("http://enter." + getHost() + "/signup/signup.php");
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.XXX, LazyPlugin.FEATURE.COOKIE_LOGIN_OPTIONAL };
    }

    @Override
    public String getAGBLink() {
        return "https://www." + getHost() + "/terms.html";
    }

    private String dllink = null;

    public static Browser prepBR(final Browser br, final String host) {
        br.setFollowRedirects(true);
        return br;
    }

    private static List<String[]> getPluginDomains() {
        return JulesjordanComDecrypter.getPluginDomains();
    }

    public static String[] getAnnotationNames() {
        return buildAnnotationNames(getPluginDomains());
    }

    @Override
    public String[] siteSupportedNames() {
        return buildSupportedNames(getPluginDomains());
    }

    public static String[] getAnnotationUrls() {
        final List<String> ret = new ArrayList<String>();
        for (final String[] domains : getPluginDomains()) {
            final String domainspatternpart = buildHostsPatternPart(domains);
            ret.add("https?://dl\\d+\\." + domainspatternpart + "/dl/.+|https?://(?:www\\.)?" + domainspatternpart + "/(?:trial|members)/(?:movies|scenes)/[^/]+\\.html");
        }
        return ret.toArray(new String[0]);
    }

    public int getMaxChunks(final Account account) {
        return 0;
    }

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws Exception {
        final Account account = AccountController.getInstance().getValidAccount(this);
        return requestFileInformation(link, account, false);
    }

    public AvailableStatus requestFileInformation(final DownloadLink link, final Account account, final boolean isDownload) throws Exception {
        dllink = null;
        this.setBrowserExclusive();
        br.setFollowRedirects(true);
        final String extDefault = ".mp4";
        if (account != null) {
            /* Login if account is available. */
            this.login(account, false);
        }
        // final String decrypter_filename = link.getStringProperty("decrypter_filename", null);
        if (isTrailerURL(link.getPluginPatternMatcher())) {
            /* Trailer download */
            br.getPage(getURLFree(link.getPluginPatternMatcher()));
            if (JulesjordanComDecrypter.isOffline(this.br)) {
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            }
            long width_max = 0;
            String dllink_temp = null;
            final String[] jsons = this.br.getRegex("movie\\[\"[^\"]+\"\\]\\[\"[^\"]+\"\\] = (\\{.*?\\})").getColumn(0);
            for (final String json : jsons) {
                final Map<String, Object> entries = JavaScriptEngineFactory.jsonToJavaMap(json);
                final long width = JavaScriptEngineFactory.toLong(entries.get("movie_width"), 0);
                dllink_temp = (String) entries.get("path");
                if (width > width_max && !StringUtils.isEmpty(dllink_temp)) {
                    width_max = width;
                    dllink = dllink_temp;
                }
            }
            if (dllink == null) {
                /* 2023-07-15 */
                dllink = br.getRegex("<source data-bitrate=\"trailer\"[^>]*src=\"(http[^\"]+)").getMatch(0);
            }
            String title = getURLName(link.getPluginPatternMatcher()).replace("-", " ");
            title = Encoding.htmlDecode(title).trim();
            /* Do NOT set final filename yet!! */
            link.setName(title + extDefault);
            if (!StringUtils.isEmpty(dllink)) {
                this.basicLinkCheck(br, br.createHeadRequest(dllink), link, title, extDefault);
            }
        } else {
            /* Full video/zip (premium) download */
            dllink = link.getPluginPatternMatcher();
            URLConnectionAdapter con = null;
            final boolean isHLS = isHLS(link.getPluginPatternMatcher());
            final boolean isZIP = !isHLS && isZIPUrl(link);
            try {
                if (isHLS) {
                    con = br.openGetConnection(dllink);
                } else {
                    con = br.openHeadConnection(dllink);
                }
                if (!isZIP && con.getResponseCode() == 410) {
                    /* 2026-04-09: Refreshing directurl shall only be needed for video items */
                    logger.info("Directurl expired --> Trying to refresh it");
                    if (account == null) {
                        logger.info("Cannot refresh directurl because: Account missing");
                        throw new AccountRequiredException();
                    }
                    /* Refresh directurl */
                    final String mainlink = link.getStringProperty("mainlink");
                    final String quality = link.getStringProperty("quality");
                    if (mainlink == null || quality == null) {
                        /* This should never happen */
                        throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
                    }
                    br.getPage(mainlink);
                    /* Check if content has been removed in the meanwhile. */
                    if (JulesjordanComDecrypter.isOffline(this.br)) {
                        throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
                    }
                    final Map<String, String[]> allQualities = JulesjordanComDecrypter.findAllQualities(this.br);
                    final String[] dlinfo = allQualities.get(quality);
                    if (dlinfo == null) {
                        logger.warning("Failed to refresh directurl");
                        throw new PluginException(LinkStatus.ERROR_FATAL, "Failed to refresh directurl");
                    }
                    dllink = dlinfo[0];
                    if (isHLS) {
                        con = br.openGetConnection(dllink);
                    } else {
                        con = br.openHeadConnection(dllink);
                    }
                }
                if (isHLS) {
                    br.followConnection();
                }
                this.handleConnectionErrors(br, con);
                if (!isHLS) {
                    link.setFinalFileName(getFileNameFromConnection(con));
                    if (con.getCompleteContentLength() > 0) {
                        if (con.isContentDecoded()) {
                            link.setDownloadSize(con.getCompleteContentLength());
                        } else {
                            link.setVerifiedFileSize(con.getCompleteContentLength());
                        }
                    }
                }
            } finally {
                try {
                    con.disconnect();
                } catch (final Throwable e) {
                }
            }
        }
        return AvailableStatus.TRUE;
    }

    @Override
    protected boolean looksLikeDownloadableContent(final URLConnectionAdapter urlConnection) {
        if (LinkCrawlerDeepInspector.looksLikeMpegURL(urlConnection)) {
            return true;
        } else {
            return super.looksLikeDownloadableContent(urlConnection);
        }
    }

    private boolean isHLS(final String url) {
        return StringUtils.containsIgnoreCase(url, ".m3u8");
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception, PluginException {
        handleDownload(link, null);
    }

    private void handleDownload(final DownloadLink link, final Account account) throws Exception, PluginException {
        requestFileInformation(link, account, true);
        if (dllink == null) {
            /*
             * If trailer download is possible but dllink == null in theory this would be a PLUGIN_DEFECT but I think that premiumonly
             * message is more suitable here as a trailer is usually not what you'd want to download.
             */
            throw new AccountRequiredException();
        }
        final boolean isHLS = isHLS(link.getPluginPatternMatcher());
        if (isHLS) {
            /* HLS video stream */
            br.followConnection();
            /* Either multiple qualities as HLS playlist or a single HLS stream. */
            final HlsContainer hlsbest = HlsContainer.findBestVideoByBandwidth(HlsContainer.getHlsQualities(this.br));
            final String url_hls = hlsbest != null ? hlsbest.getStreamURL() : br.getURL();
            checkFFmpeg(link, "Download a HLS Stream");
            dl = new HLSDownloader(link, br, url_hls);
            dl.startDownload();
        } else {
            dl = jd.plugins.BrowserAdapter.openDownload(br, link, dllink, true, this.getMaxChunks(account));
            if (!this.looksLikeDownloadableContent(dl.getConnection())) {
                br.followConnection(true);
                if (dl.getConnection().getResponseCode() == 403) {
                    throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Server error 403", 60 * 60 * 1000l);
                } else if (dl.getConnection().getResponseCode() == 404) {
                    throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Server error 404", 60 * 60 * 1000l);
                } else {
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
            }
            dl.startDownload();
        }
    }

    public boolean allowHandle(final DownloadLink link, final PluginForHost plugin) {
        final boolean is_this_plugin = link.getHost().equalsIgnoreCase(plugin.getHost());
        if (is_this_plugin) {
            /* Original plugin is always allowed to download. */
            return true;
        } else if (!link.isEnabled() && "".equals(link.getPluginPatternMatcher())) {
            /*
             * setMultiHostSupport uses a dummy DownloadLink, with isEnabled == false. we must set to true for the host to be added to the
             * supported host array.
             */
            return true;
        } else {
            /* MOCHs should only be tried for compatible URLs. */
            return isMultihostDownloadAllowed(link);
        }
    }

    public void login(final Account account, final boolean force) throws Exception {
        synchronized (account) {
            prepBR(br, account.getHoster());
            br.setCookiesExclusive(true);
            final Cookies cookies = account.loadCookies("");
            final Cookies userCookies = account.loadUserCookies();
            if (cookies != null || userCookies != null) {
                /*
                 * Try to avoid login captcha at all cost! Important: ALWAYS check this as their cookies can easily become invalid e.g. when
                 * the user logs in via browser.
                 */
                if (userCookies != null) {
                    br.setCookies(userCookies);
                } else {
                    br.setCookies(cookies);
                }
                if (!force) {
                    logger.info("Trust cookies without checking");
                    return;
                }
                br.getPage("https://www." + this.getHost() + "/members/index.php");
                checkErrorsAfterPossibleLoginSuccess(account);
                if (isLoggedin(br)) {
                    logger.info("Cookie login successful");
                    if (userCookies == null) {
                        account.saveCookies(br.getCookies(br.getHost()), "");
                    }
                    return;
                } else {
                    if (userCookies != null) {
                        /* Dead end */
                        logger.info("User Cookie login failed");
                        if (account.hasEverBeenValid()) {
                            throw new AccountInvalidException(_GUI.T.accountdialog_check_cookies_expired());
                        } else {
                            throw new AccountInvalidException(_GUI.T.accountdialog_check_cookies_invalid());
                        }
                    }
                    /* Try full login */
                    logger.info("Cookie login failed");
                    br.clearCookies(null);
                    account.clearCookies("");
                }
            }
            logger.info("Performing full login");
            br.getPage("https://www." + this.getHost() + "/trial_pg/");
            String signin_path = br.getRegex("href=\"(/[^\"]+)\" class=\"nav-login\"").getMatch(0);
            if (signin_path == null && br.containsHTML("/verifymyage")) {
                logger.warning("Failed to find login path -> Using static fallback value");
                // old: /members/
                signin_path = "/verifymyage/"; // 2026-03-31
            } else if (signin_path == null) {
                signin_path = "/members/";
            }
            /* 2026-03-31: new */
            if (signin_path.matches("/verifymyage/?")) {
                logger.info("Age verification might be required after login");
            }
            br.getPage(signin_path);
            final Form loginform = br.getFormbyActionRegex(".*auth\\.form.*");
            if (loginform == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            // final String forURL = br.getURL("/members/").toExternalForm();
            // loginform.put("for", Encoding.urlEncode(forURL));
            final String code = this.getCaptchaCode("/img.cptcha", this.getDownloadLink());
            loginform.put("img", Encoding.urlEncode(code));
            loginform.put("uid", Encoding.urlEncode(account.getUser()));
            loginform.put("pwd", Encoding.urlEncode(account.getPass()));
            loginform.put("rmb", "y");
            br.getHeaders().put("Origin", "https://www." + this.getHost());
            br.submitForm(loginform);
            if (!isLoggedin(br)) {
                if (br.containsHTML("captcha_x=1")) {
                    /* User entered invalid login-captcha */
                    throw new PluginException(LinkStatus.ERROR_CAPTCHA);
                }
                checkErrorsAfterPossibleLoginSuccess(account);
                /* No other error happened until now -> All we know is that login has failed. */
                throw new AccountInvalidException();
            }
            account.saveCookies(br.getCookies(br.getHost()), "");
        }
    }

    /** Check for "in between" errors: Errors which happen when the logins are valid but the account still cannot be used. */
    void checkErrorsAfterPossibleLoginSuccess(final Account account) throws AccountInvalidException, AccountUnavailableException {
        if (br.getURL().matches("(?i).*/expired/?$")) {
            /* Login is valid but account is not premium anymore. */
            throw new AccountInvalidException("Account is expired");
        }
        /* 2026-12-21: Detection method down below is outdated. */
        // if (br.getURL().matches("(?i).*/trial_pg/?$")) {
        // throw new AccountUnavailableException("Age verification required", 2 * 60 * 60 * 1000);
        // }
        if (br.containsHTML(">\\s*Please note that you are accessing [^<]* from a location that requires us to to verify your age")) {
            /* 2025-10-13: auntjudysxxx.com + USA Ashburn VA VPN, example not blocked: USA Washington */
            throw new AccountUnavailableException("Age verification required", 2 * 60 * 60 * 1000);
        } else if (br.containsHTML("id=\"avVerifyBtn\"")) {
            /* 2026-03-31: julesjordan.com + any(?) country */
            String cookieLoginHint = "";
            final Cookies userCookies = account.loadUserCookies();
            if (userCookies == null) {
                /* User did not use cookie login method -> Tell user to try cookie login */
                cookieLoginHint = ", try cookie login method";
            }
            throw new AccountUnavailableException("Age verification required, try cookie login" + cookieLoginHint, 2 * 60 * 60 * 1000);
        }
    }

    private boolean isLoggedin(final Browser br) {
        if (br.containsHTML("members/logout")) {
            return true;
        } else {
            return false;
        }
    }

    @Override
    public AccountInfo fetchAccountInfo(final Account account) throws Exception {
        login(account, true);
        /*
         * 2017-08-02: No way to verify premium status and/or expire date - I guess if an account works, it always has a subscription
         * (premium status) ...
         */
        /**
         * 2026-04-08: There is a new (sketchy) way to obtain more account information:
         * https://julesjordan.com/members/pages.php?id=My-Membership
         */
        if (new Regex(account.getUser(), "^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z]{2,}$").patternFind()) {
            /* Username looks like valid email address -> Try to obtain more account information */
            try {
                // br.getPage("/members/pages.php?id=My-Membership");
                final UrlQuery query = new UrlQuery();
                query.appendEncoded("email", account.getUser());
                br.postPage("/members/pages.php?id=My-Membership", query);
                /**
                 * Accounts can have an expiration date but we do not know the format, example html of account without expiration date: <br>
                 * <p>
                 * <strong>Expiration Date:</strong> Not set
                 * </p>
                 */
                if (br.containsHTML("Active\\s*</span>")) {
                    logger.info("Account status: Active");
                } else {
                    logger.info("Account status: Unknown");
                }
            } catch (final Exception e) {
                logger.log(e);
            }
        } else {
            logger.info("Cannot determine account type for sure since user did not enter an e-mail address into username field");
        }
        account.setType(AccountType.PREMIUM);
        account.setConcurrentUsePossible(true);
        final AccountInfo ai = new AccountInfo();
        ai.setUnlimitedTraffic();
        return ai;
    }

    @Override
    public void handlePremium(final DownloadLink link, final Account account) throws Exception {
        this.handleDownload(link, account);
    }

    @Override
    public int getMaxSimultanPremiumDownloadNum() {
        return Integer.MAX_VALUE;
    }

    @Override
    public String buildExternalDownloadURL(final DownloadLink link, final PluginForHost buildForThisPlugin) {
        if (!StringUtils.equals(this.getHost(), buildForThisPlugin.getHost()) && isMultihostDownloadAllowed(link)) {
            return getURLFree(link.getPluginPatternMatcher());
        } else {
            return super.buildExternalDownloadURL(link, buildForThisPlugin);
        }
    }

    public static String getTitle(final Browser br) {
        final String title = br.getRegex("class=\"title_bar\">([^<]+)<").getMatch(0);
        return title;
    }

    private boolean isMultihostDownloadAllowed(final DownloadLink dl) {
        if (isTrailerURL(dl.getPluginPatternMatcher())) {
            return true;
        } else {
            return false;
        }
    }

    private boolean isZIPUrl(final DownloadLink link) {
        return StringUtils.endsWithCaseInsensitive(link.getPluginPatternMatcher(), ".zip") || StringUtils.startsWithCaseInsensitive(link.getStringProperty("quality"), "photo_");
    }

    public static boolean isTrailerURL(final String inputurl) {
        return inputurl != null && (inputurl.matches("(?i).+/(?:trial|members)/.+\\.html$"));
    }

    public static String getURLName(final String inputurl) {
        final String url_name;
        if (isTrailerURL(inputurl)) {
            url_name = new Regex(inputurl, "(?i)/([^/]+)\\.html$").getMatch(0);
        } else {
            url_name = new Regex(inputurl, "(?i)/([^/]+\\.mp4)$").getMatch(0);
        }
        return url_name;
    }

    public static String getURLFree(final String inputurl) {
        if (inputurl == null) {
            return null;
        }
        final String host = Browser.getHost(inputurl);
        if (host == null) {
            return null;
        }
        final String linkpart = new Regex(inputurl, "(?i)https?://[^/]+/[^/]+/(.+)").getMatch(0);
        return String.format("https://www.%s/trial/%s", host, linkpart);
    }

    public static String getURLPremium(final String inputurl) {
        if (inputurl == null) {
            return null;
        }
        final String host = Browser.getHost(inputurl);
        if (host == null) {
            return null;
        }
        final String linkpart = new Regex(inputurl, "(?i)https?://[^/]+/[^/]+/(.+)").getMatch(0);
        return String.format("https://www.%s/members/%s", host, linkpart);
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return Integer.MAX_VALUE;
    }

    @Override
    public Class<? extends PluginConfigInterface> getConfigInterface() {
        return JulesjordanComConfigInterface.class;
    }

    @PluginHost(host = "julesjordan.com", type = Type.HOSTER, multi = true)
    public static interface JulesjordanComConfigInterface extends PluginConfigInterface {
        public static class TRANSLATION {
            public String getGrabBESTEnabled_label() {
                return _JDT.T.lit_add_only_the_best_video_quality();
            }

            public String getOnlyBestVideoQualityOfSelectedQualitiesEnabled_label() {
                return _JDT.T.lit_add_only_the_best_video_quality_within_user_selected_formats();
            }

            public String getAddUnknownQualitiesEnabled_label() {
                return _JDT.T.lit_add_unknown_formats();
            }

            public String getGrabHTTPMp4_4kEnabled_label() {
                return "Grab 4k HD MP4 10804k (mp4)?";
            }

            public String getGrabHTTPMp4_1080pEnabled_label() {
                return "Grab 1080p HD MP4 1080P (mp4)?";
            }

            public String getGrabHTTPMp4_720pHDEnabled_label() {
                return "Grab 720p HD MP4 720P (mp4)?";
            }

            public String getGrabHTTPMp4_MobileSDEnabled_label() {
                return "Grab Mobile SD MP4 (mp4)?";
            }
        }

        public static final TRANSLATION TRANSLATION = new TRANSLATION();

        @AboutConfig
        @DefaultBooleanValue(false)
        @Order(20)
        boolean isGrabBESTEnabled();

        void setGrabBESTEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(false)
        @Order(21)
        boolean isOnlyBestVideoQualityOfSelectedQualitiesEnabled();

        void setOnlyBestVideoQualityOfSelectedQualitiesEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(true)
        @Order(22)
        boolean isAddUnknownQualitiesEnabled();

        void setAddUnknownQualitiesEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(true)
        @Order(90)
        boolean isGrabHTTPMp4_4kEnabled();

        void setGrabHTTPMp4_4kEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(true)
        @Order(90)
        boolean isGrabHTTPMp4_1080pEnabled();

        void setGrabHTTPMp4_1080pEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(true)
        @Order(100)
        boolean isGrabHTTPMp4_720pHDEnabled();

        void setGrabHTTPMp4_720pHDEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(true)
        @Order(110)
        boolean isGrabHTTPMp4_MobileSDEnabled();

        void setGrabHTTPMp4_MobileSDEnabled(boolean b);
    }
}