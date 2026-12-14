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
package jd.plugins.hoster;

import java.io.IOException;
import java.lang.reflect.InvocationTargetException;
import java.net.URL;
import java.text.DecimalFormat;
import java.text.ParseException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.regex.Pattern;

import jd.PluginWrapper;
import jd.config.ConfigContainer;
import jd.config.ConfigEntry;
import jd.config.SubConfiguration;
import jd.http.Browser;
import jd.http.Cookies;
import jd.http.Request;
import jd.http.URLConnectionAdapter;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.parser.html.Form;
import jd.parser.html.Form.MethodType;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.FilePackage;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.Plugin;
import jd.plugins.PluginDependencies;
import jd.plugins.PluginException;
import jd.plugins.PluginForDecrypt;
import jd.plugins.PluginForHost;
import jd.plugins.decrypter.ImageFapCrawler;

import org.appwork.utils.ReflectionUtils;
import org.appwork.utils.StringUtils;
import org.appwork.utils.parser.UrlQuery;
import org.jdownloader.captcha.v2.challenge.recaptcha.v2.CaptchaHelperCrawlerPluginRecaptchaV2;
import org.jdownloader.captcha.v2.challenge.recaptcha.v2.CaptchaHelperHostPluginRecaptchaV2;
import org.jdownloader.plugins.controller.LazyPlugin;

@HostPlugin(revision = "$Revision: 54349 $", interfaceVersion = 3, names = {}, urls = {})
@PluginDependencies(dependencies = { ImageFapCrawler.class })
public class ImageFap extends PluginForHost {
    public ImageFap(final PluginWrapper wrapper) {
        super(wrapper);
        config = getPluginConfig();
        setConfigElements();
    }

    public static List<String[]> getPluginDomains() {
        return ImageFapCrawler.getPluginDomains();
    }

    public static String[] getAnnotationNames() {
        return buildAnnotationNames(getPluginDomains());
    }

    @Override
    public String[] siteSupportedNames() {
        return buildSupportedNames(getPluginDomains());
    }

    private static final Pattern PATTERN_VIDEO = Pattern.compile("/video\\.php\\?vid=(\\d+)", Pattern.CASE_INSENSITIVE);

    public static String[] getAnnotationUrls() {
        final List<String> ret = new ArrayList<String>();
        for (final String[] domains : getPluginDomains()) {
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + PATTERN_VIDEO.pattern());
        }
        return ret.toArray(new String[0]);
    }

    private boolean isVideoLink(final String url) {
        return new Regex(url, PATTERN_VIDEO).patternFind();
    }

    @Override
    public void init() {
        setRequestIntervalLimitGlobal(this);
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        prepBR(br);
        return br;
    }

    public static Browser prepBR(final Browser br) {
        br.setAllowedResponseCodes(new int[] { 429 });
        br.setFollowRedirects(true);
        return br;
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.XXX };
    }

    public static void setRequestIntervalLimitGlobal(Plugin plugin) {
        final int limit = plugin.getPluginConfig().getIntegerProperty(SETTING_REQUEST_LIMIT_MILLISECONDS, defaultSETTING_REQUEST_LIMIT_MILLISECONDS);
        if (limit > 0) {
            Browser.setRequestIntervalLimitGlobal(plugin.getHost(), limit);
        }
    }

    @Override
    public String getLinkID(final DownloadLink link) {
        final String fid = getContentID(link);
        if (fid != null) {
            return this.getHost() + "://" + fid;
        } else {
            return super.getLinkID(link);
        }
    }

    @Override
    public String getAGBLink() {
        return "https://www." + getHost() + "/termsofservice.php";
    }

    /** Properties for plugin settings */
    private static final String               CUSTOM_FILENAME                             = "CUSTOM_FILENAME";
    private static final String               FORCE_RECONNECT_ON_RATELIMIT                = "FORCE_RECONNECT_ON_RATELIMIT";
    private static final String               SETTING_REQUEST_LIMIT_MILLISECONDS          = "REQUEST_LIMIT_MILLISECONDS";
    private static final String               SETTING_ENABLE_START_DOWNLOADS_SEQUENTIALLY = "ENABLE_START_DOWNLOADS_SEQUENTIALLY";
    public static final String                PROPERTY_PHOTO_ID                           = "photoID";
    public static final String                PROPERTY_ALBUM_ID                           = "galleryID";
    public static final String                PROPERTY_ALBUM_ID_2                         = "galleryID2";
    public static final String                PROPERTY_PHOTO_INDEX                        = "photo_index";
    public static final String                PROPERTY_PHOTO_PAGE_NUMBER                  = "photo_page_number";
    public static final String                PROPERTY_PHOTO_GALLERY_TITLE                = "photo_gallery_title";
    public static final String                PROPERTY_ORDER_ID                           = "orderid";
    public static final String                PROPERTY_USERNAME                           = "directusername";
    public static final String                PROPERTY_INCOMPLETE_FILENAME                = "incomplete_filename";
    public static final String                PROPERTY_ORIGINAL_FILENAME                  = "original_filename";
    protected static Object                   LOCK                                        = new Object();
    protected static HashMap<String, Cookies> sessionCookies                              = new HashMap<String, Cookies>();
    private static AtomicInteger              maxFreeDownloadsForSequentialMode           = new AtomicInteger(1);

    private void loadSessionCookies(final Browser prepBr, final String host) {
        synchronized (sessionCookies) {
            if (!sessionCookies.isEmpty()) {
                for (final Map.Entry<String, Cookies> cookieEntry : sessionCookies.entrySet()) {
                    final String key = cookieEntry.getKey();
                    if (key != null && key.equals(host)) {
                        try {
                            prepBr.setCookies(key, cookieEntry.getValue(), false);
                        } catch (final Throwable e) {
                        }
                    }
                }
            }
        }
    }

    @Override
    public String getPluginContentURL(final DownloadLink link) {
        return getContentURL(link);
    }

    private String getContentURL(final DownloadLink link) {
        if (isVideoLink(link.getPluginPatternMatcher())) {
            return link.getPluginPatternMatcher();
        }
        final String photoID = getContentID(link);
        final String photoAlbumID = link.getStringProperty(PROPERTY_ALBUM_ID);
        final int photoIndex = link.getIntegerProperty(PROPERTY_PHOTO_INDEX, -1);
        final int photoPageNumber = link.getIntegerProperty(PROPERTY_PHOTO_PAGE_NUMBER, 0);
        if (photoID != null) {
            String url = "https://www." + getHost() + "/photo/" + photoID + "/";
            if (photoAlbumID != null) {
                String pg_id = link.getStringProperty(PROPERTY_ALBUM_ID_2);
                /**
                 * 2026-05-20: This parameter is now required when accessing urls to images that are part of an album. <br>
                 * They aren't validating the value though so it is possible to use random values.
                 */
                if (pg_id == null) {
                    /* Falback: Use dummy value to make older image links work. */
                    pg_id = "ffffffffffffffffffffffffffffffff";
                }
                url += "?pgid=" + pg_id + "&gid=" + photoAlbumID + "&page=" + photoPageNumber;
            }
            if (photoIndex != -1) {
                url += "#" + photoIndex;
            }
            return url;
        }
        return link.getPluginPatternMatcher();
    }

    private String getContentID(final DownloadLink link) {
        String id = new Regex(link.getPluginPatternMatcher(), PATTERN_VIDEO).getMatch(0);
        if (id == null) {
            id = link.getStringProperty(PROPERTY_PHOTO_ID);
            if (id == null) {
                id = new Regex(link.getPluginPatternMatcher(), "(\\d+)$").getMatch(0);
            }
        }
        return id;
    }

    public static String getGalleryName(final Browser br, final DownloadLink dl, boolean isImageLink) {
        String galleryName = dl != null ? dl.getStringProperty(PROPERTY_PHOTO_GALLERY_TITLE) : null;
        if (galleryName == null) {
            if (isImageLink) {
                galleryName = br.getRegex("Gallery:\\s*</td>\\s*<td[^>]*\\s*><a[^>]*gid=\\d+\"[^>]*>\\s*(.*?)\\s*<").getMatch(0);
            } else {
                galleryName = br.getRegex("<font[^<>]*?itemprop=\"name\"[^<>]*?>([^<>]+)<").getMatch(0);
                if (galleryName == null) {
                    galleryName = br.getRegex("<title>.*? in gallery ([^<>\"]*?) \\(Picture \\d+\\) uploaded by").getMatch(0);
                    if (galleryName == null) {
                        galleryName = br.getRegex("<title>\\s*Porn pics of\\s*(.*?)\\s*\\(Page 1\\)\\s*</title>").getMatch(0);
                        if (galleryName == null) {
                            galleryName = br.getRegex("<font face=\"verdana\" color=\"white\" size=\"4\"><b>(.*?)</b></font>").getMatch(0);
                            if (galleryName == null) {
                                galleryName = br.getRegex("<meta name=\"description\" content=\"Airplanes porn pics - Imagefap\\.com\\. The ultimate social porn pics site\" />").getMatch(0);
                                if (galleryName == null) {
                                    galleryName = br.getRegex("<font[^<>]*?itemprop=\"name\"[^<>]*?>([^<>]+)<").getMatch(0);
                                    if (galleryName == null) {
                                        galleryName = br.getRegex("<title>\\s*(.*?)\\s*(Porn Pics (&amp;|&) Porn GIFs)?\\s*</title>").getMatch(0);
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
        return galleryName;
    }

    public static String getGalleryID(final Browser br, final DownloadLink dl, boolean isImageLink) {
        String ret = dl != null ? dl.getStringProperty(PROPERTY_ALBUM_ID) : null;
        if (ret == null) {
            if (isImageLink) {
                ret = br.getRegex("(?i)Gallery\\s*:\\s*</td>\\s*<td[^>]*\\s*><a[^>]*gid=(\\d+)\"[^>]*>").getMatch(0);
            }
        }
        return ret;
    }

    public static String getOrderID(final Browser br, final DownloadLink dl) {
        String ret = dl.getStringProperty(PROPERTY_ORDER_ID);
        if (ret == null) {
            final int imageIndex = dl.getIntegerProperty(PROPERTY_PHOTO_INDEX, -1);
            if (imageIndex != -1) {
                ret = new DecimalFormat("0000").format(imageIndex + 1);
            }
        }
        return ret;
    }

    public static String getUserName(final Browser br, final DownloadLink dl, boolean isImageLink) {
        String username = dl != null ? dl.getStringProperty(PROPERTY_USERNAME) : null;
        if (username == null) {
            username = br.getRegex("<b><font size=\"3\" color=\"#CC0000\">Uploaded by ([^<>\"]+)</font></b>").getMatch(0);
            if (username == null) {
                username = br.getRegex("<b><font size=\"4\" color=\"#CC0000\">(.*?)\\'s gallery</font></b>").getMatch(0);
                if (username == null) {
                    username = br.getRegex("<td class=\"mnu0\"><a href=\"https?://(?:www\\.)?imagefap\\.com/profile\\.php\\?user=([^<>\"]+)\"").getMatch(0);
                    if (username == null) {
                        username = br.getRegex("<td class=\"mnu0\"><a href=\"/profile\\.php\\?user=(.*?)\"").getMatch(0);
                        if (username == null) {
                            username = br.getRegex("jQuery\\.BlockWidget\\(\\d+,\"(.*?)\",\"left\"\\);").getMatch(0);
                            if (username == null) {
                                username = br.getRegex("Uploaded by ([^<>\"]+)</font>").getMatch(0);
                            }
                        }
                    }
                }
            }
        }
        if (username == null) {
            username = "Anonymous";
        }
        return username;
    }

    private final SubConfiguration config;

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        if (config.getBooleanProperty(SETTING_ENABLE_START_DOWNLOADS_SEQUENTIALLY, defaultSETTING_ENABLE_START_DOWNLOADS_SEQUENTIALLY)) {
            /* Start free downloads sequentially. */
            return maxFreeDownloadsForSequentialMode.get();
        } else {
            /* No limit && allow parallel download-starts. */
            return -1;
        }
    }

    @Override
    protected String getDefaultFileName(final DownloadLink link) {
        final String contentID = getContentID(link);
        if (isVideoLink(link.getPluginPatternMatcher())) {
            return contentID + ".mp4";
        } else {
            return contentID + ".jpg";
        }
    }

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws Exception {
        prepBR(this.br);
        loadSessionCookies(this.br, this.getHost());
        final String contenturl = getContentURL(link);
        getRequest(this, this.br, br.createGetRequest(contenturl));
        if (isVideoLink(contenturl)) {
            /* Video */
            final String extDefault = ".mp4";
            /*
             * 2021-05-05: Offline videos can't be easily recognized by html code e.g.: https://www.imagefap.com/video.php?vid=999999999999
             */
            if (br.containsHTML("<td>\\s*Duration:\\s*</td>\\s*<td id=\"vid_duration\">00:00</td>")) {
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            } else if (!br.containsHTML("<td>\\s*Duration:\\s*</td>\\s*<td id=\"vid_duration\">[^<]*</td>")) {
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            }
            final String filename = br.getRegex(">Title:</td>\\s*<td width=35%>([^<>\"]*?)</td>").getMatch(0);
            if (filename == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            link.setFinalFileName(Encoding.htmlDecode(filename) + extDefault);
        } else {
            /* Image */
            if (br.getHttpConnection().getResponseCode() == 404 || br.containsHTML("(>The image you are trying to access does not exist|<title> \\(Picture 1\\) uploaded by  on ImageFap\\.com</title>)")) {
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            }
            final String pictureTitle = br.getRegex("<title>\\s*([^<]+)\\s*(in gallery|uploaded by|Porn Pic)").getMatch(0);
            if (StringUtils.isNotEmpty(pictureTitle)) {
                link.setProperty(PROPERTY_ORIGINAL_FILENAME, pictureTitle);
                link.removeProperty(PROPERTY_INCOMPLETE_FILENAME);
            }
            String galleryName = ImageFap.getGalleryName(br, link, true);
            String username = ImageFap.getUserName(br, link, true);
            final String orderID = getOrderID(br, link);
            if (orderID != null && !link.hasProperty(PROPERTY_ORDER_ID)) {
                link.setProperty(PROPERTY_ORDER_ID, orderID);
            }
            final String galleryID = getGalleryID(br, link, true);
            if (galleryID != null && !link.hasProperty(PROPERTY_ALBUM_ID)) {
                link.setProperty(PROPERTY_ALBUM_ID, galleryID);
            }
            if (StringUtils.isEmpty(galleryName) || StringUtils.isEmpty(pictureTitle)) {
                logger.info("Possibly missing data: galleryName: " + galleryName + " picture_name: " + pictureTitle);
                // throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            if (galleryName != null && !link.hasProperty(PROPERTY_PHOTO_GALLERY_TITLE)) {
                galleryName = Encoding.htmlDecode(galleryName);
                galleryName = galleryName.trim();
                link.setProperty(PROPERTY_PHOTO_GALLERY_TITLE, galleryName);
            }
            if (username != null && !link.hasProperty(PROPERTY_USERNAME)) {
                username = Encoding.htmlDecode(username);
                username = username.trim();
                link.setProperty(PROPERTY_USERNAME, username);
            }
            final String photoIndexFromHTML = br.getRegex("_start_img\\s*=\\s*(\\d+)").getMatch(0);
            if (photoIndexFromHTML != null && !link.hasProperty(PROPERTY_PHOTO_INDEX)) {
                link.setProperty(PROPERTY_PHOTO_INDEX, Integer.parseInt(photoIndexFromHTML));
            }
            link.setFinalFileName(getFormattedFilename(this, link));
            /* Set FilePackage if not set yet so single added images can be auto merged into corresponding gallery-packages. */
            if (FilePackage.isDefaultFilePackage(link.getFilePackage())) {
                final FilePackage fp = FilePackage.getInstance();
                fp.setName(username + " - " + galleryName);
                fp.add(link);
            }
        }
        return AvailableStatus.TRUE;
    }

    private final String findFinalLink(final Browser br, final DownloadLink link) throws Exception {
        if (isVideoLink(link.getPluginPatternMatcher())) {
            String configLink = br.getRegex("flashvars\\.config = escape\\(\"(https?://[^<>\"]*?)\"").getMatch(0);
            if (configLink == null) {
                /* 2020-03-23 */
                configLink = br.getRegex("url\\s*:\\s*'(https?[^<>\"\\']+)\\'").getMatch(0);
                if (configLink == null) {
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
            }
            int retry = 5;
            final Set<String> testedServerQualities = new HashSet<String>();
            final Map<Integer, String> qualities = new HashMap<Integer, String>();
            Integer bestQuality = null;
            while (retry-- >= 0) {
                final Browser brc = br.cloneBrowser();
                logger.info("Try VideoConfig, round:" + retry);
                getRequest(this, brc, brc.createGetRequest(configLink));
                final String videoLinks[] = brc.getRegex("<videoLink>(https?://[^<>\"]*?)</videoLink>").getColumn(0);
                if (videoLinks == null || videoLinks.length == 0) {
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
                for (final String videoLinksEntry : videoLinks) {
                    final String quality = new Regex(videoLinksEntry, "(?i)-(\\d+)p\\.(mp4|flv|webm)").getMatch(0);
                    final Integer p = quality != null ? Integer.parseInt(quality) : -1;
                    final String url = Encoding.htmlDecode(videoLinksEntry);
                    URLConnectionAdapter con = null;
                    try {
                        final String testServerQuality = new URL(url).getHost() + p;
                        if (testedServerQualities.add(testServerQuality)) {
                            final Browser brc2 = br.cloneBrowser();
                            con = brc2.openHeadConnection(url);
                            if (looksLikeDownloadableContent(con)) {
                                qualities.put(p, url);
                                if (bestQuality == null || p > bestQuality) {
                                    bestQuality = p;
                                }
                            } else {
                                brc.followConnection(true);
                            }
                        }
                    } catch (final IOException e) {
                        logger.log(e);
                    } finally {
                        if (con != null) {
                            con.disconnect();
                        }
                    }
                }
                if (isAbort()) {
                    throw new PluginException(LinkStatus.ERROR_RETRY);
                } else if (bestQuality == null) {
                    sleep(2000, link);
                } else {
                    final String videoLink = qualities.get(bestQuality);
                    logger.info("VideoConfig result:" + bestQuality + "->" + videoLink);
                    return videoLink;
                }
            }
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        } else {
            final String totalNumberofItemsStr = br.getRegex("data-total=\"(\\d+)").getMatch(0);
            final String idxStr = br.getRegex("data-idx=\"(\\d+)").getMatch(0);
            if (totalNumberofItemsStr == null || idxStr == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            /*
             * See https://www.imagefap.com/combine.php?type=js&str=jquery.scroll-follow.js,jquery.cookie.js,jquery.scrollTo -min
             * .js,jquery.validate.js,tools.js,jquery.rating.js,jquery.tools.overlay.js,jquery.tools.toolbox.expose.js, 019ce
             * .js,gallerificPlus.js,gallery.js,tools.comments.js,adsmanager.js,facets.js,12403.js
             */
            final String imageID = this.getContentID(link);
            {
                List<String> fullImageLinksWithoutDuplicates = new ArrayList<String>(new LinkedHashSet<String>(Arrays.asList(br.getRegex("(https?://[^/]+/images/full/[^\"]+)").getColumn(0))));
                for (final String fullImageLink : fullImageLinksWithoutDuplicates) {
                    if (fullImageLink.contains(imageID)) {
                        /* Safe hit */
                        return fullImageLink;
                    }
                }
                final UrlQuery query = new UrlQuery();
                final String photoAlbumID = link.getStringProperty(PROPERTY_ALBUM_ID);
                final int photoIndex = link.getIntegerProperty(PROPERTY_PHOTO_INDEX, -1);
                /*
                 * The server returns 24 items beginning at "idx". A negative value returns a wrong range which does not contain the wanted
                 * image so it must not be smaller than 0.
                 */
                final int startIndex = Math.max(0, photoIndex - 16 - (photoIndex % 8));
                query.add("gid", photoAlbumID);
                query.add("idx", Integer.toString(startIndex));
                query.add("partial", "true");
                final String asyncloadurl = "/photo/" + imageID + "/?" + query.toString();
                br.getPage(asyncloadurl);
                fullImageLinksWithoutDuplicates = new ArrayList<String>(new LinkedHashSet<String>(Arrays.asList(br.getRegex("(https?://[^/]+/images/full/[^\"]+)").getColumn(0))));
                for (final String fullImageLink : fullImageLinksWithoutDuplicates) {
                    if (fullImageLink.contains(imageID)) {
                        /* Safe hit */
                        return fullImageLink;
                    }
                }
            }
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
    }

    private boolean looksLikeThumbnail(final URL url) {
        if (StringUtils.containsIgnoreCase(url.getPath(), "/frame-thumb/")) {
            return true;
        } else {
            return false;
        }
    }

    @Override
    protected boolean looksLikeDownloadableContent(URLConnectionAdapter urlConnection) {
        return urlConnection != null && !looksLikeThumbnail(urlConnection.getURL()) && super.looksLikeDownloadableContent(urlConnection);
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception {
        requestFileInformation(link);
        // TODO: maybe add cache/reuse
        final String finalLink = findFinalLink(br, link);
        if (finalLink == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        if (isVideoLink(link.getPluginPatternMatcher())) {
            dl = jd.plugins.BrowserAdapter.openDownload(br, link, finalLink, true, 0);
            handleConnectionErrors(br, dl.getConnection());
        } else {
            /* Image */
            dl = jd.plugins.BrowserAdapter.openDownload(br, link, finalLink, false, 1);
            handleConnectionErrors(br, dl.getConnection());
        }
        controlSlot(+1);
        try {
            dl.startDownload();
        } finally {
            // remove download slot
            controlSlot(-1);
        }
    }

    @Override
    protected void handleConnectionErrors(final Browser br, final URLConnectionAdapter con) throws PluginException, IOException {
        final long contentLength = con.getCompleteContentLength();
        if (!looksLikeDownloadableContent(con)) {
            br.followConnection(true);
            if (br.getHttpConnection().getResponseCode() == 404) {
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            } else if (looksLikeThumbnail(br._getURL())) {
                throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Image broken or only thumbnail available?");
            } else {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
        } else if (contentLength != -1 && contentLength < 107) {
            br.followConnection(true);
            logger.info("File is very small -> Must be offline");
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
    }

    private void controlSlot(final int num) {
        synchronized (maxFreeDownloadsForSequentialMode) {
            final int was = maxFreeDownloadsForSequentialMode.get();
            maxFreeDownloadsForSequentialMode.set(was + num);
            logger.info("maxFree was = " + was + " && maxFree now = " + maxFreeDownloadsForSequentialMode.get());
        }
    }

    public static Request getRequest(final Plugin plugin, final Browser br, Request request) throws Exception {
        synchronized (LOCK) {
            br.getPage(request);
            if (br.getHttpConnection().getResponseCode() == 429) {
                /*
                 *
                 * 100 requests per 1 min 200 requests per 5 min 1000 requests per 1 hour
                 */
                /* 2020-09-22: Most likely they will allow a retry after one hour. */
                final String waitSecondsStr = br.getRequest().getResponseHeader("Retry-After");
                if (waitSecondsStr != null && waitSecondsStr.matches("^\\s*\\d+\\s*$")) {
                    throw new PluginException(LinkStatus.ERROR_IP_BLOCKED, "Error 429 rate limit reached", Integer.parseInt(waitSecondsStr.trim()) * 1000l);
                } else {
                    throw new PluginException(LinkStatus.ERROR_IP_BLOCKED, "Error 429 rate limit reached", 5 * 60 * 1000l);
                }
            } else if (isCaptchaRateLimited(br)) {
                /*
                 * 2020-10-14: Captcha required. Solving it will remove the rate limit FOR THIS BROWSER SESSION! All other browser sessions
                 * (including new sessions) with the current IP will still be rate-limited until one captcha is solved.
                 */
                if (plugin.getPluginConfig().getBooleanProperty(FORCE_RECONNECT_ON_RATELIMIT, defaultFORCE_RECONNECT_ON_RATELIMIT)) {
                    throw new PluginException(LinkStatus.ERROR_IP_BLOCKED, "Rate limit reached user prefers reconnect over captcha solving", 5 * 60 * 1000l);
                }
                Form captchaform = null;
                for (final Form form : br.getForms()) {
                    if (CaptchaHelperCrawlerPluginRecaptchaV2.containsRecaptchaV2Class(form) || !form.hasInputFieldByName("captcha")) {
                        captchaform = form;
                        break;
                    }
                }
                final String captchaurl = br.getRegex("(/captcha\\.php|/captcha)").getMatch(0);
                if (captchaform == null) {
                    throw new PluginException(LinkStatus.ERROR_IP_BLOCKED, "Rate limit reached and failed to handle captcha", 5 * 60 * 1000l);
                }
                if (captchaurl != null) {
                    /* Simple text captcha */
                    final String code;
                    try {
                        if (plugin instanceof PluginForDecrypt) {
                            final PluginForDecrypt pluginForDecrypt = (PluginForDecrypt) plugin;
                            code = ReflectionUtils.invoke(plugin.getClass(), "getCaptchaCode", plugin, String.class, captchaurl, pluginForDecrypt.getCurrentLink());
                        } else {
                            final PluginForHost pluginForHost = (PluginForHost) plugin;
                            code = ReflectionUtils.invoke(plugin.getClass(), "getCaptchaCode", plugin, String.class, captchaurl, pluginForHost.getDownloadLink());
                        }
                    } catch (final InvocationTargetException e) {
                        if (e.getTargetException() instanceof Exception) {
                            throw (Exception) e.getTargetException();
                        } else {
                            throw e;
                        }
                    }
                    captchaform.put("captcha", Encoding.urlEncode(code));
                } else {
                    /* reCaptchaV2 */
                    final String recaptchaV2Response;
                    if (plugin instanceof PluginForDecrypt) {
                        final PluginForDecrypt pluginForDecrypt = (PluginForDecrypt) plugin;
                        recaptchaV2Response = new CaptchaHelperCrawlerPluginRecaptchaV2(pluginForDecrypt, br).getToken();
                    } else {
                        final PluginForHost pluginForHost = (PluginForHost) plugin;
                        recaptchaV2Response = new CaptchaHelperHostPluginRecaptchaV2(pluginForHost, br).getToken();
                    }
                    captchaform.put("g-recaptcha-response", Encoding.urlEncode(recaptchaV2Response));
                }
                captchaform.setMethod(MethodType.POST);
                br.submitForm(captchaform);
                br.followRedirect(true);
                if (isCaptchaRateLimited(br)) {
                    throw new PluginException(LinkStatus.ERROR_IP_BLOCKED, "Rate limit reached and remained after captcha", 5 * 60 * 1000l);
                }
                plugin.getLogger().info("Successfully handled rate-limit");
                synchronized (sessionCookies) {
                    sessionCookies.put(br.getHost(), br.getCookies(br.getHost()));
                }
            }
            return br.getRequest();
        }
    }

    public static boolean isCaptchaRateLimited(final Browser br) {
        if (StringUtils.containsIgnoreCase(br.getURL(), "rl_captcha.php") || StringUtils.containsIgnoreCase(br.getURL(), "/human-verification")) {
            return true;
        } else {
            return false;
        }
    }

    /** Returns either the original server filename or one that is very similar to the original */
    @SuppressWarnings("deprecation")
    public static String getFormattedFilename(Plugin plugin, final DownloadLink link) throws ParseException {
        final SubConfiguration cfg = plugin.getPluginConfig();
        final String username = link.getStringProperty(PROPERTY_USERNAME, "-");
        String originalFilename = link.getStringProperty(PROPERTY_ORIGINAL_FILENAME);
        if (originalFilename == null) {
            originalFilename = link.getStringProperty(PROPERTY_INCOMPLETE_FILENAME, "unknown");
        }
        final String galleryname = link.getStringProperty(PROPERTY_PHOTO_GALLERY_TITLE, "");
        final String orderid = link.getStringProperty(PROPERTY_ORDER_ID, "-");
        final long galleryID = link.getLongProperty(PROPERTY_ALBUM_ID, -1);
        final long photoID = link.getLongProperty(PROPERTY_PHOTO_ID, -1);
        /* Date: Maybe add this in the future, if requested by a user. */
        // final long date = getLongProperty(downloadLink, "originaldate", 0l);
        // String formattedDate = null;
        // /* Get correctly formatted date */
        // String dateFormat = "yyyy-MM-dd";
        // SimpleDateFormat formatter = new SimpleDateFormat("dd.MM.yyyy");
        // Date theDate = new Date(date);
        // try {
        // formatter = new SimpleDateFormat(dateFormat);
        // formattedDate = formatter.format(theDate);
        // } catch (Exception e) {
        // /* prevent user error killing plugin */
        // formattedDate = "";
        // }
        // /* Get correctly formatted time */
        // dateFormat = "HHmm";
        // String time = "0000";
        // try {
        // formatter = new SimpleDateFormat(dateFormat);
        // time = formatter.format(theDate);
        // } catch (Exception e) {
        // /* prevent user error killing plugin */
        // time = "0000";
        // }
        String formattedFilename = cfg.getStringProperty(CUSTOM_FILENAME, defaultCustomFilename);
        if (!formattedFilename.contains("*username*") && !formattedFilename.contains("*title*") && !formattedFilename.contains("*galleryname*")) {
            formattedFilename = defaultCustomFilename;
        }
        formattedFilename = formattedFilename.replace("*orderid*", orderid);
        formattedFilename = formattedFilename.replace("*username*", username);
        formattedFilename = formattedFilename.replace("*galleryID*", galleryID == -1 ? "" : String.valueOf(galleryID));
        formattedFilename = formattedFilename.replace("*photoID*", photoID == -1 ? "" : String.valueOf(photoID));
        formattedFilename = formattedFilename.replace("*galleryname*", galleryname);
        formattedFilename = formattedFilename.replace("*title*", originalFilename);
        return formattedFilename;
    }

    private HashMap<String, String> phrasesEN = new HashMap<String, String>() {
                                                  {
                                                      put("SETTING_FORCE_RECONNECT_ON_RATELIMIT", "Reconnect or wait if rate limit is reached and captcha is required?");
                                                      put("LABEL_FILENAME", "Define custom filename for pictures:");
                                                      put("SETTING_TAGS", "Explanation of the available tags:\r\n*username* = Name of the user who posted the content\r\n*title* = Original title of the picture including file extension\r\n*galleryname* = Name of the gallery in which the picture is listed\r\n*orderid* = Position of the picture in a gallery e.g. '0001'\r\n*photoID* = id of the image\r\n*galleryID* = id of the gallery");
                                                      put("SETTING_LABEL_ADVANCED_SETTINGS", "Advanced Settings");
                                                      put("SETTING_REQUEST_LIMIT_MILLISECONDS", "[Requires JD restart] Request limit for 'imagefap.com' in milliseconds");
                                                      put("SETTING_ENABLE_START_DOWNLOADS_SEQUENTIALLY", "Start downloads sequentially?");
                                                  }
                                              };
    private HashMap<String, String> phrasesDE = new HashMap<String, String>() {
                                                  {
                                                      put("SETTING_FORCE_RECONNECT_ON_RATELIMIT", "Warte oder führe einen Reconnect durch, wenn das Rate-Limit erreicht ist und ein Captcha benötigt wird?");
                                                      put("LABEL_FILENAME", "Gib das Muster des benutzerdefinierten Dateinamens für Bilder an:");
                                                      put("SETTING_TAGS", "Erklärung der verfügbaren Tags:\r\n*username* = Name des Benutzers, der den Inhalt veröffentlicht hat \r\n*title* = Originaler Dateiname mitsamt Dateiendung\r\n*galleryname* = Name der Gallerie, in der sich das Bild befand\r\n*orderid* = Position des Bildes in einer Gallerie z.B. '0001'\r\n*photoID* = id des Bildes\r\n*galleryID* = id der Gallery");
                                                      put("SETTING_LABEL_ADVANCED_SETTINGS", "Erweiterte Einstellungen");
                                                      put("SETTING_REQUEST_LIMIT_MILLISECONDS", "[JD Neustart benötigt] Request Limit für 'imagefap.com' in Millisekunden");
                                                      put("SETTING_ENABLE_START_DOWNLOADS_SEQUENTIALLY", "Downloads nacheinander starten?");
                                                  }
                                              };

    /**
     * Returns a German/English translation of a phrase. We don't use the JDownloader translation framework since we need only German and
     * English.
     *
     * @param key
     * @return
     */
    private String getPhrase(String key) {
        if ("de".equals(System.getProperty("user.language")) && phrasesDE.containsKey(key)) {
            return phrasesDE.get(key);
        } else if (phrasesEN.containsKey(key)) {
            return phrasesEN.get(key);
        } else {
            return "Translation not found!";
        }
    }

    @Override
    public String getDescription() {
        return "JDownloader's imagefap.com plugin helps downloading videos and images from ImageFap. JDownloader provides settings for custom filenames.";
    }

    private static final String  defaultCustomFilename                              = "*username* - *galleryname* - *orderid* - *title*";
    private static final boolean defaultFORCE_RECONNECT_ON_RATELIMIT                = false;
    private static final int     defaultSETTING_REQUEST_LIMIT_MILLISECONDS          = 750;
    private static final boolean defaultSETTING_ENABLE_START_DOWNLOADS_SEQUENTIALLY = true;

    private void setConfigElements() {
        getConfig().addEntry(new ConfigEntry(ConfigContainer.TYPE_CHECKBOX, getPluginConfig(), FORCE_RECONNECT_ON_RATELIMIT, getPhrase("SETTING_FORCE_RECONNECT_ON_RATELIMIT")).setDefaultValue(defaultFORCE_RECONNECT_ON_RATELIMIT));
        getConfig().addEntry(new ConfigEntry(ConfigContainer.TYPE_TEXTFIELD, getPluginConfig(), CUSTOM_FILENAME, getPhrase("LABEL_FILENAME")).setDefaultValue(defaultCustomFilename));
        getConfig().addEntry(new ConfigEntry(ConfigContainer.TYPE_LABEL, getPhrase("SETTING_TAGS")));
        getConfig().addEntry(new ConfigEntry(ConfigContainer.TYPE_SEPARATOR));
        getConfig().addEntry(new ConfigEntry(ConfigContainer.TYPE_LABEL, getPhrase("SETTING_LABEL_ADVANCED_SETTINGS")));
        getConfig().addEntry(new ConfigEntry(ConfigContainer.TYPE_SPINNER, getPluginConfig(), SETTING_REQUEST_LIMIT_MILLISECONDS, getPhrase("SETTING_REQUEST_LIMIT_MILLISECONDS"), 0, 2000, 50).setDefaultValue(defaultSETTING_REQUEST_LIMIT_MILLISECONDS));
        getConfig().addEntry(new ConfigEntry(ConfigContainer.TYPE_CHECKBOX, getPluginConfig(), SETTING_ENABLE_START_DOWNLOADS_SEQUENTIALLY, getPhrase("SETTING_ENABLE_START_DOWNLOADS_SEQUENTIALLY")).setDefaultValue(defaultSETTING_ENABLE_START_DOWNLOADS_SEQUENTIALLY));
    }

    @Override
    public boolean hasCaptcha(DownloadLink link, jd.plugins.Account acc) {
        return true;
    }

    @Override
    public void reset() {
    }

    @Override
    public void resetDownloadlink(final DownloadLink link) {
    }

    @Override
    public void resetPluginGlobals() {
    }
}