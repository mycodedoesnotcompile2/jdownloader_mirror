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

import java.io.IOException;
import java.net.URL;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Pattern;

import jd.PluginWrapper;
import jd.controlling.AccountController;
import jd.http.Browser;
import jd.http.URLConnectionAdapter;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.plugins.Account;
import jd.plugins.Account.AccountType;
import jd.plugins.AccountInfo;
import jd.plugins.AccountInvalidException;
import jd.plugins.AccountRequiredException;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.Plugin;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.TypeRef;
import org.appwork.utils.Exceptions;
import org.appwork.utils.StringUtils;
import org.jdownloader.plugins.components.config.CivitaiComConfig;
import org.jdownloader.plugins.controller.LazyPlugin;
import org.jdownloader.scripting.JavaScriptEngineFactory;

@HostPlugin(revision = "$Revision: 54257 $", interfaceVersion = 3, names = {}, urls = {})
public class CivitaiCom extends PluginForHost {
    public CivitaiCom(PluginWrapper wrapper) {
        super(wrapper);
        this.enablePremium("https://" + getHost() + "/login?returnUrl=/login?returnUrl=/");
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.API_KEY_LOGIN };
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    @Override
    public String getAGBLink() {
        return "https://" + getHost() + "/content/tos";
    }

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "civitai.com", "civitai.red" });
        return ret;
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
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "(" + PATTERN_IMAGE.pattern() + "|" + PATTERN_DOWNLOAD_MODELS.pattern() + ")");
        }
        return ret.toArray(new String[0]);
    }

    /* Connection stuff */
    private static final Pattern PATTERN_IMAGE           = Pattern.compile("/images/(\\d+).*", Pattern.CASE_INSENSITIVE);
    private static final Pattern PATTERN_DOWNLOAD_MODELS = Pattern.compile("/api/download/models/(\\d+).*", Pattern.CASE_INSENSITIVE);
    public static final String   PROPERTY_DIRECTURL      = "directurl";
    public static final String   PROPERTY_DATE           = "date";
    public static final String   PROPERTY_TYPE           = "type";
    public static final String   PROPERTY_USERNAME       = "username";

    @Override
    public String getLinkID(final DownloadLink link) {
        final Regex regex_image = new Regex(link.getPluginPatternMatcher(), PATTERN_IMAGE);
        final Regex regex_download_models;
        if (regex_image.patternFind()) {
            return "civitai://image/" + regex_image.getMatch(0);
        } else if ((regex_download_models = new Regex(link.getPluginPatternMatcher(), PATTERN_DOWNLOAD_MODELS)).patternFind()) {
            return "civitai://download_models/" + regex_download_models.getMatch(0);
        } else {
            return super.getLinkID(link);
        }
    }

    private String getApiBase() {
        return "https://" + getHost() + "/api/v1";
    }

    private String getContentURL(final DownloadLink link) {
        /* 2026-07-29: Temp workaround to avoid Cloudflare problems, CF seems to be configured less aggressive for the .com domain. */
        return link.getPluginPatternMatcher().replace("civitai.red/", "civitai.com/");
    }

    private String getFID(final DownloadLink link) {
        final Regex regex_image = new Regex(link.getPluginPatternMatcher(), PATTERN_IMAGE);
        final Regex regex_download_models;
        if (regex_image.patternFind()) {
            return regex_image.getMatch(0);
        } else if ((regex_download_models = new Regex(link.getPluginPatternMatcher(), PATTERN_DOWNLOAD_MODELS)).patternFind()) {
            return regex_download_models.getMatch(0);
        } else {
            /* Unsupported link */
            return null;
        }
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        return true;
    }

    public int getMaxChunks(final DownloadLink link, final Account account) {
        return 0;
    }

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws Exception {
        final Account account = AccountController.getInstance().getValidAccount(this.getHost());
        return requestFileInformation(link, account);
    }

    private AvailableStatus requestFileInformation(final DownloadLink link, final Account account) throws Exception {
        final String contentID;
        final String contenturl = this.getContentURL(link);
        final Regex regex_image = new Regex(contenturl, PATTERN_IMAGE);
        final Regex regex_download_models;
        String extDefault = null;
        if (regex_image.patternFind()) {
            contentID = regex_image.getMatch(0);
            extDefault = ".jpg";
        } else if ((regex_download_models = new Regex(contenturl, PATTERN_DOWNLOAD_MODELS)).patternFind()) {
            contentID = regex_download_models.getMatch(0);
        } else {
            /* Developer mistake */
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        this.setBrowserExclusive();
        try {
            final CivitaiComConfig cfg = get(CivitaiComConfig.class);
            if (regex_image.patternFind()) {
                if (account != null) {
                    return requestFileInformationImageAPI(link, account, contentID);
                }
                br.getPage(contenturl);
                if (br.getHttpConnection().getResponseCode() == 404) {
                    throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
                } else if (br.getHttpConnection().getResponseCode() == 503) {
                    throw new PluginException(LinkStatus.ERROR_HOSTER_TEMPORARILY_UNAVAILABLE, "Error 503 service unavailable");
                }
                final String json = br.getRegex("type\\s*=\\s*\"application/json\"[^>]*>(\\{\"props.*?)</script>").getMatch(0);
                if (json == null) {
                    /* Embedded JSON not found, e.g. page structure changed or anti-bot page. */
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to find embedded JSON");
                }
                final Map<String, Object> entries = restoreFromString(json, TypeRef.MAP);
                /*
                 * Find the SSR-prefetched ["image","get"] query. When the image is online, the server prefetches it into the tRPC state;
                 * when it is offline/removed, that query is absent (only auxiliary queries such as ["hiddenPreferences", "getHidden"]
                 * remain). Do not rely on a fixed query index - the image query is not always first.
                 */
                final List<Map<String, Object>> queries = (List<Map<String, Object>>) JavaScriptEngineFactory.walkJson(entries, "props/pageProps/trpcState/json/queries");
                Map<String, Object> imagemap = null;
                for (final Map<String, Object> query : queries) {
                    final List<Object> queryName = (List<Object>) ((List<Object>) query.get("queryKey")).get(0);
                    if (queryName.contains("image") && queryName.contains("get")) {
                        imagemap = (Map<String, Object>) JavaScriptEngineFactory.walkJson(query, "state/data");
                        break;
                    }
                }
                if (imagemap == null) {
                    /* No ["image","get"] query present -> image is offline. */
                    throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
                }
                final Map<String, Object> metadata = (Map<String, Object>) imagemap.get("metadata");
                final Map<String, Object> user = (Map<String, Object>) imagemap.get("user");
                String filename = (String) imagemap.get("name");
                final Number filesize = (Number) metadata.get("size");
                if (cfg.isUseIndexIDForImageFilename()) {
                    filename = contentID;
                } else if (!StringUtils.isEmpty(filename)) {
                    // images/videos may include ?token=YZX in name
                    filename = filename.replaceFirst("\\?token=.+", "");
                    filename = Encoding.htmlDecode(filename).trim();
                    link.setName(filename);
                } else {
                    /* Fallback */
                    filename = contentID;
                }
                final String type = imagemap.get("type").toString();
                link.setProperty(PROPERTY_TYPE, type);
                final boolean isVideo = type.equalsIgnoreCase("video");
                final String mimeType = (String) imagemap.get("mimeType");
                final String ext = getExtensionFromMimeType(mimeType);
                if (ext != null) {
                    link.setFinalFileName(this.applyFilenameExtension(filename, "." + ext));
                } else {
                    link.setName(filename);
                }
                if (filesize != null) {
                    link.setDownloadSize(filesize.longValue());
                }
                /* Set Packagizer properties */
                link.setProperty(PROPERTY_DATE, imagemap.get("createdAt"));
                link.setProperty(PROPERTY_USERNAME, user.get("username"));
                if (imagemap.get("url") == null) {
                    final Number nsfwLevel = (Number) imagemap.get("nsfwLevel");
                    if (nsfwLevel != null && nsfwLevel.intValue() > 1) {
                        throw new AccountRequiredException("Mature content, account required, nsfwLevel=" + nsfwLevel);
                    }
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
                /**
                 * 2024-03-11: Important: Do not open up the regex for original image too much or you run into risk of accidentally
                 * downloading the wrong image, see: </br> https://board.jdownloader.org/showthread.php?t=95419
                 */
                /* 2023-09-11: Base URL hardcoded from: https://civitai.com/_next/static/chunks/pages/_app-191d571abe9dc30e.js */
                final String baseURL = "https://image.civitai.com/xG1nkqKTMzGDvpLrqFT7WA/";
                final String directurlOriginal = br.getRegex("class=\"mantine-it6rft\" src=\"(https?://image\\.civitai\\.com/[^\"]+/original=true/[^\"]+)").getMatch(0);
                if (directurlOriginal != null) {
                    /* Best case: We can download the original file. */
                    link.setProperty(PROPERTY_DIRECTURL, directurlOriginal);
                } else if (isVideo) {
                    final String directurl = baseURL + imagemap.get("url") + "/optimized=true/" + Encoding.urlEncode(filename);
                    link.setProperty(PROPERTY_DIRECTURL, directurl);
                } else {
                    /**
                     * Build image-URL manually. This only works for images. <br>
                     * If done for videos, this would return the video thumbnail instead of the video.
                     */
                    final String directurl = baseURL + imagemap.get("url") + "/width=" + metadata.get("width") + "/" + Encoding.urlEncode(filename);
                    link.setProperty(PROPERTY_DIRECTURL, directurl);
                }
            } else {
                if (PluginEnvironment.DOWNLOAD.isCurrentPluginEnvironment()) {
                    /* Do nothing - download handling will take care. */
                    return AvailableStatus.UNCHECKABLE;
                }
                basicLinkCheck(br, br.createGetRequest(contenturl), link, null, extDefault, FILENAME_SOURCE.CUSTOM, FILENAME_SOURCE.HEADER);
            }
        } catch (final AccountRequiredException e) {
            if (PluginEnvironment.DOWNLOAD.isCurrentPluginEnvironment()) {
                throw e;
            } else {
                /* File is online but account is required to download it. */
                return AvailableStatus.TRUE;
            }
        } catch (final PluginException e) {
            if (e.getLinkStatus() == LinkStatus.ERROR_FILE_NOT_FOUND) {
                String directURL = link.getStringProperty(PROPERTY_DIRECTURL);
                if (directURL != null) {
                    if ("video".equals(link.getStringProperty(PROPERTY_TYPE))) {
                        directURL = directURL.replace("/original=true/", "/optimized=true/");
                    }
                    try {
                        basicLinkCheck(br, br.createGetRequest(directURL), link, null, ".mp4", FILENAME_SOURCE.CUSTOM, FILENAME_SOURCE.HEADER);
                        link.setProperty(PROPERTY_DIRECTURL, directURL);
                        return AvailableStatus.TRUE;
                    } catch (Exception ignore) {
                        throw Exceptions.addSuppressed(e, ignore);
                    }
                }
            }
            throw e;
        }
        return AvailableStatus.TRUE;
    }

    @SuppressWarnings("unchecked")
    /** Disadvantage: This cannot find the name of the image (because images have no names and so we need to fetch the postID??)! */
    private AvailableStatus requestFileInformationImageAPI(final DownloadLink link, final Account account, final String imageID) throws Exception {
        if (link == null || account == null || imageID == null) {
            throw new IllegalArgumentException();
        }
        final Browser brc = br.cloneBrowser();
        this.login(brc, account);
        /* GET /api/v1/images?imageId=<id> — Authorization header already set by caller via login() */
        /* browsingLevel=31 (PG|PG-13|R|X|XXX) is required to also receive mature content; without it only PG is returned. */
        brc.getPage(getApiBase() + "/images?imageId=" + imageID + "&browsingLevel=31");
        final Map<String, Object> response = checkErrorsAPI(brc, true);
        final List<Object> items = (List<Object>) response.get("items");
        if (items == null || items.isEmpty()) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final Map<String, Object> item = (Map<String, Object>) items.get(0);
        final String cdnURL = (String) item.get("url");
        if (StringUtils.isEmpty(cdnURL)) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final String type = item.get("type").toString();
        link.setProperty(PROPERTY_TYPE, type);
        link.setProperty(PROPERTY_DATE, item.get("createdAt"));
        link.setProperty(PROPERTY_USERNAME, item.get("username"));
        /* Build direct URL for original/optimized quality */
        final String directURL;
        if ("video".equalsIgnoreCase(type)) {
            directURL = cdnURL + "/optimized=true/" + Encoding.urlEncode(imageID);
        } else {
            directURL = cdnURL + "/original=true/" + Encoding.urlEncode(imageID);
        }
        link.setProperty(PROPERTY_DIRECTURL, directURL);
        final CivitaiComConfig cfg = get(CivitaiComConfig.class);
        String filename;
        if (cfg.isUseIndexIDForImageFilename()) {
            filename = imageID;
            /* Ensure correct file extension based on direct URL. */
            final String ext = getFileNameExtensionFromURL(cdnURL, null);
            if (ext != null) {
                filename = this.applyFilenameExtension(filename, ext);
            }
        } else {
            filename = Plugin.getFileNameFromURL(new URL(cdnURL));
        }
        link.setFinalFileName(filename);
        return AvailableStatus.TRUE;
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception, PluginException {
        handleDownload(link, null);
    }

    private void handleDownload(final DownloadLink link, final Account account) throws Exception, PluginException {
        requestFileInformation(link, account);
        final String contenturl = this.getContentURL(link);
        String dllink;
        if (new Regex(contenturl, PATTERN_IMAGE).patternFind()) {
            dllink = link.getStringProperty(PROPERTY_DIRECTURL);
            if (StringUtils.isEmpty(dllink)) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to find final downloadurl");
            }
        } else {
            br.setFollowRedirects(false);
            br.getPage(contenturl);
            dllink = br.getRedirectLocation();
            if (dllink == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to find final downloadurl");
            }
            /* Allow subsequent redirects. */
            br.setFollowRedirects(true);
        }
        /*
         * Important! Clear authorization header in case browser instance was used for API requests before else we will run into http error
         * "401 Unauthorized" on download attempt!
         */
        br.getHeaders().remove(HTTPConstants.HEADER_REQUEST_AUTHORIZATION);
        final String widthValue = new Regex(dllink, "(/width=\\d+[^/]*/)").getMatch(0);
        if (widthValue != null) {
            /*
             * Special: Replace the 'width' part with 'original=true does in some cases grant us access to download a better quality
             * (original image).
             */
            final String modifiedOriginalURL = dllink.replace(widthValue, "/original=true/");
            logger.info("Trying to download original image via modified URL: " + modifiedOriginalURL);
            dl = jd.plugins.BrowserAdapter.openDownload(br, link, modifiedOriginalURL, this.isResumeable(link, account), this.getMaxChunks(link, account));
            if (!this.looksLikeDownloadableContent(dl.getConnection())) {
                br.followConnection(true);
                logger.info("Failed to download original image with trick -> Download normal image");
                dl = jd.plugins.BrowserAdapter.openDownload(br, link, dllink, this.isResumeable(link, account), this.getMaxChunks(link, account));
            }
        } else {
            /* Download the URL we have */
            dl = jd.plugins.BrowserAdapter.openDownload(br, link, dllink, this.isResumeable(link, account), this.getMaxChunks(link, account));
        }
        handleConnectionErrors(br, dl.getConnection());
        dl.startDownload();
    }

    @Override
    protected void handleConnectionErrors(final Browser br, final URLConnectionAdapter con) throws PluginException, IOException {
        if (this.looksLikeDownloadableContent(con)) {
            /* No error */
            return;
        }
        br.followConnection(true);
        /* Centralized API JSON parsing + error handling (auth errors, 404, 429, 500, ...). Body may be non-JSON here. */
        checkErrorsAPI(br, false);
        if (con.getURL().toExternalForm().matches("https?://[^/]+/login.*")) {
            throw new AccountRequiredException("Free account required to download this file");
        }
        throwConnectionExceptions(br, con);
        throwFinalConnectionException(br, con);
    }

    @Override
    protected boolean looksLikeDownloadableContent(URLConnectionAdapter urlConnection) {
        if (super.looksLikeDownloadableContent(urlConnection)) {
            return true;
        } else if (urlConnection.getResponseCode() == 200 || urlConnection.getResponseCode() == 206) {
            /*
             * 2024-03-25: They're sometimes returning wrong content-type information for images, see:
             * https://board.jdownloader.org/showthread.php?t=95419
             */
            final long completeContentLength = urlConnection.getCompleteContentLength();
            return "text/plain".equals(urlConnection.getContentType()) && (completeContentLength == -1 || completeContentLength > 512);
        } else {
            return false;
        }
    }

    private void login(final Browser br, final Account account) throws Exception {
        synchronized (account) {
            br.setCookiesExclusive(true);
            /* See: https://github.com/civitai/civitai/wiki/REST-API-Reference#authorization */
            br.getHeaders().put(HTTPConstants.HEADER_REQUEST_AUTHORIZATION, "Bearer " + account.getPass());
        }
    }

    /**
     * Parses the JSON body of a Civitai API response and throws on documented API errors. <br>
     * This centralizes all API JSON parsing and error handling. <br>
     * See: https://developer.civitai.com/site/guide/errors
     *
     * @param br
     *            Browser holding the API response to evaluate.
     * @param jsonExpected
     *            true if the response body must be valid JSON (pure API endpoints); in that case an unparseable body throws.
     * @return the parsed JSON map, or null if the response body was not valid JSON and jsonExpected is false.
     */
    private Map<String, Object> checkErrorsAPI(final Browser br, final boolean jsonExpected) throws PluginException {
        Map<String, Object> entries = null;
        try {
            entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
        } catch (final Exception ignore) {
            /* Response body is not (valid) JSON, e.g. an HTML error page or binary content. */
        }
        if (entries == null && jsonExpected) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Invalid API response");
        }
        if (entries != null) {
            /*
             * Auth errors can appear in the JSON body independent of the HTTP status code. The "code" field is used by both the direct API
             * ("bad_auth_token") and the tRPC layer ("UNAUTHORIZED"); the "error"/"status" fields are used by other endpoints (e.g.
             * /api/v1/me).
             */
            final String code = StringUtils.valueOfOrNull(entries.get("code"));
            final String error = StringUtils.valueOfOrNull(entries.get("error"));
            final String status = StringUtils.valueOfOrNull(entries.get("status"));
            if ("banned".equalsIgnoreCase(status)) {
                throw new AccountInvalidException("Account banned");
            } else if ("bad_auth_token".equalsIgnoreCase(code) || "UNAUTHORIZED".equalsIgnoreCase(code) || "Unauthorized".equalsIgnoreCase(error) || "401".equals(status)) {
                throw new AccountInvalidException("Invalid API key / auth token");
            }
        }
        /* Check documented HTTP status codes, see errors table in the API docs. */
        final int responsecode = br.getHttpConnection().getResponseCode();
        switch (responsecode) {
        case 401:
            throw new AccountInvalidException("HTTP 401 unauthorized");
        case 403:
            /* Valid credentials but insufficient permissions for this specific resource -> do not disable the account. */
            throw new PluginException(LinkStatus.ERROR_FATAL, "HTTP 403 forbidden - insufficient permissions");
        case 404:
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        case 429:
            throw new PluginException(LinkStatus.ERROR_IP_BLOCKED, "Error 429 too many requests", 1 * 60 * 1000l);
        case 500:
            throw new PluginException(LinkStatus.ERROR_HOSTER_TEMPORARILY_UNAVAILABLE, "Error 500 internal server error", 5 * 60 * 1000l);
        default:
            break;
        }
        return entries;
    }

    @Override
    public AccountInfo fetchAccountInfo(final Account account) throws Exception {
        final AccountInfo ai = new AccountInfo();
        final Browser brc = br.cloneBrowser();
        login(brc, account);
        // https://developer.civitai.com/site/reference/users
        brc.getPage(getApiBase() + "/me");
        final Map<String, Object> response = checkErrorsAPI(brc, true);
        final String email = (String) response.get("email");
        if (email != null) {
            account.setUser(email);
        }
        ai.setUnlimitedTraffic();
        account.setType(AccountType.FREE);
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
    protected String getDefaultFileName(final DownloadLink link) {
        final String fid = getFID(link);
        if (new Regex(link.getPluginPatternMatcher(), PATTERN_IMAGE).patternFind()) {
            return fid + ".jpg";
        } else {
            return fid;
        }
    }

    @Override
    public boolean hasCaptcha(DownloadLink link, jd.plugins.Account acc) {
        return false;
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return Integer.MAX_VALUE;
    }

    @Override
    public void resetDownloadlink(final DownloadLink link) {
        link.removeProperty(PROPERTY_DIRECTURL);
    }

    @Override
    protected String getAPILoginHelpURL() {
        return "https://" + getHost() + "/user/account";
    }

    @Override
    public String updateAccountPassword(final Account account, final String password) {
        if (password == null) {
            return null;
        }
        String ret = super.updateAccountPassword(account, password);
        ret = ret.toLowerCase(Locale.ROOT);
        return ret;
    }

    @Override
    protected boolean looksLikeValidAPIKey(final String str) {
        if (str == null) {
            return false;
        } else if (str.matches("[a-f0-9]{32}")) {
            return true;
        } else {
            return false;
        }
    }

    public static String createImageURL(final String imageID) {
        return "https://civitai.com/images/" + imageID;
    }
}