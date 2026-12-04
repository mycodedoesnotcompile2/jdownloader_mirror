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

import java.io.IOException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Set;
import java.util.regex.Pattern;

import org.appwork.storage.TypeRef;
import org.appwork.utils.StringUtils;
import org.appwork.utils.Time;
import org.appwork.utils.formatter.SizeFormatter;
import org.jdownloader.plugins.components.config.EpornerComConfig;
import org.jdownloader.plugins.components.config.EpornerComConfig.PreferredStreamQuality;
import org.jdownloader.plugins.components.config.EpornerComConfig.PreferredVideoCodec;
import org.jdownloader.plugins.controller.LazyPlugin;
import org.jdownloader.scripting.JavaScriptEngineFactory;

import jd.PluginWrapper;
import jd.controlling.AccountController;
import jd.http.Browser;
import jd.http.Browser.BrowserException;
import jd.http.Cookies;
import jd.http.Request;
import jd.http.URLConnectionAdapter;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.parser.html.Form;
import jd.parser.html.Form.MethodType;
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
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;

@HostPlugin(revision = "$Revision: 54227 $", interfaceVersion = 3, names = {}, urls = {})
public class EPornerCom extends PluginForHost {
    public EPornerCom(PluginWrapper wrapper) {
        super(wrapper);
        this.enablePremium("https://www." + getHost() + "/");
    }

    public static final Pattern PATTERN_VIDEO           = Pattern.compile("/(?:hd\\-porn/|video-)(\\w+)(/([^/]+))?", Pattern.CASE_INSENSITIVE);
    public static final Pattern PATTERN_VIDEO_EMBED     = Pattern.compile("/embed/([A-Za-z0-9]+)(/([\\w\\-]+)/?)?", Pattern.CASE_INSENSITIVE);
    public static final Pattern PATTERN_VIDEO_URL       = Pattern.compile("/dload/(\\w+)/(\\d+)/(\\d+)-(\\d+)p(-av1)?\\.mp4", Pattern.CASE_INSENSITIVE);
    public static final Pattern PATTERN_PHOTO           = Pattern.compile("/photo/([A-Za-z0-9]+)(/([\\w\\-]+)/)?", Pattern.CASE_INSENSITIVE);
    public static final String  PROPERTY_DIRECTURL      = "directurl";
    public static final String  PROPERTY_LAST_DIRECTURL = "directurl";

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        br.setAllowedResponseCodes(410);
        br.setCookie(this.getHost(), "ageverif_accepted", "T");
        br.setCookie(this.getHost(), "epcolor", "black");
        return br;
    }

    @Override
    public void init() {
        super.init();
        Browser.setRequestIntervalLimitGlobal(getHost(), 250);
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.XXX };
    }

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "eporner.com" });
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
            ret.add("https?://(?:\\w+\\.)?" + buildHostsPatternPart(domains) + "(" + PATTERN_VIDEO.pattern() + "|" + PATTERN_VIDEO_EMBED.pattern() + "|" + PATTERN_VIDEO_URL.pattern() + "|" + PATTERN_PHOTO.pattern() + ")");
        }
        return ret.toArray(new String[0]);
    }

    @Override
    public String getAGBLink() {
        return "https://www." + getHost() + "/terms/";
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return Integer.MAX_VALUE;
    }

    @Override
    public String getLinkID(final DownloadLink link) {
        final String fid = getFID(link);
        if (fid != null) {
            return this.getHost() + "://" + fid;
        } else {
            return super.getLinkID(link);
        }
    }

    @Override
    public String getMirrorID(DownloadLink link) {
        final String fid = getFID(link);
        if (fid != null) {
            return fid;
        } else {
            return super.getMirrorID(link);
        }
    }

    private String getFID(final DownloadLink link) {
        final String url = link.getPluginPatternMatcher();
        Regex regex = new Regex(url, PATTERN_VIDEO);
        if (regex.patternFind()) {
            return regex.getMatch(0);
        }
        regex = new Regex(url, PATTERN_VIDEO_EMBED);
        if (regex.patternFind()) {
            return regex.getMatch(0);
        }
        regex = new Regex(url, PATTERN_VIDEO_URL);
        if (regex.patternFind()) {
            return regex.getMatch(0);
        }
        regex = new Regex(url, PATTERN_PHOTO);
        return regex.getMatch(0);
    }

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws Exception {
        final Account account = AccountController.getInstance().getValidAccount(this);
        return requestFileInformation(link, account, PluginEnvironment.DOWNLOAD.isCurrentPluginEnvironment());
    }

    private Object[] getDownloadURL(final Browser br, final Account account, final DownloadLink link) throws Exception {
        long filesize = -1;
        String dllink = null;
        long filesizeBestH264 = 0;
        long filesizeSelectedH264 = 0;
        String dllinkBestH264 = null;
        String dllinkSelectedH264 = null;
        long filesizeBestAV1 = 0;
        long filesizeSelectedAV1 = -1;
        String dllinkBestAV1 = null;
        String dllinkSelectedAV1 = null;
        final String vq = getPreferredStreamQuality(account, link);
        final Set<String> blockedVq = new HashSet<String>();
        boolean skippedVq = false;
        if (account == null) {
            // require being logged in
            blockedVq.add("2160p");
            blockedVq.add("1440p");
            blockedVq.add("1080p");
        }
        final PreferredVideoCodec codec = getPreferredVideoCodec(link);
        /* Official downloadurls */
        final String[][] dloadinfo = br.getRegex("href=\"(/dload/[^<>\"]+)\"[^>]*>[^<]* MP4 \\((\\d+)p, ([^<>\"\\)]+)\\)</a>").getMatches();
        if (dloadinfo != null && dloadinfo.length != 0) {
            nextDownload: for (final String[] dlinfo : dloadinfo) {
                final String directurl = dlinfo[0];
                for (String block : blockedVq) {
                    if (directurl.contains(block)) {
                        skippedVq = true;
                        logger.info("skip download(missing account:" + Arrays.toString(dlinfo));
                        continue nextDownload;
                    }
                }
                // final String heightStr = dlinfo[1];
                final String filesizeStr = dlinfo[2];
                final long tempsize = SizeFormatter.getSize(filesizeStr);
                if (StringUtils.containsIgnoreCase(directurl, "av1")) {
                    if (dllinkBestAV1 == null || tempsize > filesizeBestAV1) {
                        filesizeBestAV1 = tempsize;
                        dllinkBestAV1 = directurl;
                    }
                    if (vq != null && directurl.contains(vq)) {
                        dllinkSelectedAV1 = directurl;
                        filesizeSelectedAV1 = tempsize;
                    }
                } else {
                    if (dllinkBestH264 == null || tempsize > filesizeBestH264) {
                        filesizeBestH264 = tempsize;
                        dllinkBestH264 = directurl;
                    }
                    if (vq != null && directurl.contains(vq)) {
                        dllinkSelectedH264 = directurl;
                        filesizeSelectedH264 = tempsize;
                    }
                }
            }
        }
        switch (codec.getActualPreferredVideoCodec()) {
        case AV1:
            if (dllinkSelectedAV1 != null) {
                // wished codec + wished resolution
                dllink = dllinkSelectedAV1;
                filesize = filesizeSelectedAV1;
            } else if (dllinkSelectedH264 != null) {
                // still wished resolution
                dllink = dllinkSelectedH264;
                filesize = filesizeSelectedH264;
            } else if (dllinkBestAV1 != null) {
                /* Fallback / best wished AV1 */
                dllink = dllinkBestAV1;
                filesize = filesizeBestAV1;
            } else if (dllinkBestH264 != null) {
                /* Fallback / best H264 */
                dllink = dllinkBestH264;
                filesize = filesizeBestH264;
            }
            break;
        case H264:
            if (dllinkSelectedH264 != null) {
                // wished codec + wished resolution
                dllink = dllinkSelectedH264;
                filesize = filesizeSelectedH264;
            } else if (dllinkSelectedAV1 != null) {
                // still wished resolution
                dllink = dllinkSelectedAV1;
                filesize = filesizeSelectedAV1;
            } else if (dllinkBestH264 != null) {
                /* Fallback / best wished H264 */
                dllink = dllinkBestH264;
                filesize = filesizeBestH264;
            } else if (dllinkBestAV1 != null) {
                /* Fallback / best AV1 */
                dllink = dllinkBestAV1;
                filesize = filesizeBestAV1;
            }
            break;
        }
        return new Object[] { vq, dllink, filesize, skippedVq };
    }

    private Object[] getStreamURL(final Browser br, final Account account, final DownloadLink link) throws Exception {
        final String vid = br.getRegex("EP\\.video\\.player\\.vid\\s*=\\s*'(.*?)'").getMatch(0);
        final String hash = br.getRegex("EP\\.video\\.player\\.hash\\s*=\\s*'(.*?)'").getMatch(0);
        if (!StringUtils.isAllNotEmpty(vid, hash)) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final Browser brc = br.cloneBrowser();
        brc.getPage("/xhr/video/" + vid + "?hash=" + convertHash(hash) + "&domain=" + brc.getHost(true) + "&pixelRatio=1.0526315789473684&playerWidth=0&playerHeight=0&fallback=false&embed=false&supportedFormats=hls,dash,h265,vp9,av1,mp4&_=" + Time.now());
        final PreferredVideoCodec codec = getPreferredVideoCodec(link);
        final Map<String, Object> response = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
        Map<String, Object> sources = null;
        switch (codec) {
        case H264:
            sources = (Map<String, Object>) JavaScriptEngineFactory.walkJson(response, "sources/mp4");
            if (sources == null) {
                sources = (Map<String, Object>) JavaScriptEngineFactory.walkJson(response, "sources/av1");
            }
            break;
        case AV1:
            sources = (Map<String, Object>) JavaScriptEngineFactory.walkJson(response, "sources/av1");
            if (sources == null) {
                sources = (Map<String, Object>) JavaScriptEngineFactory.walkJson(response, "sources/mp4");
            }
            break;
        }
        if (sources == null) {
            return null;
        }
        final String vq = getPreferredStreamQuality(account, link);
        String bestURL = null;
        int bestQ = -1;
        for (Entry<String, Object> source : sources.entrySet()) {
            final String id = source.getKey();
            final Map<String, Object> value = (Map<String, Object>) source.getValue();
            final String src = (String) value.get("src");
            final String q = new Regex((String) value.get("labelShort"), "(\\d+)").getMatch(0);
            if (q == null) {
                continue;
            }
            if (bestURL == null || Integer.parseInt(q) > bestQ) {
                bestURL = src;
                bestQ = Integer.parseInt(q);
            }
            if (vq != null && src.contains(vq)) {
                bestURL = src;
                break;
            }
        }
        return new Object[] { vq, bestURL, null, false };
    }

    private String convertHash(String r) throws Exception {
        // Validierung: Nicht null und genau 32 Zeichen lang
        if (r == null || r.length() != 32) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        // Die vier Blöcke parsen und in Base36 konvertieren
        return Long.toString(Long.parseLong(r.substring(0, 8), 16), 36) + Long.toString(Long.parseLong(r.substring(8, 16), 16), 36) + Long.toString(Long.parseLong(r.substring(16, 24), 16), 36) + Long.toString(Long.parseLong(r.substring(24, 32), 16), 36);
    }

    public AvailableStatus requestFileInformation(final DownloadLink link, final Account account, final boolean isDownload) throws Exception {
        final String extDefault;
        final boolean isVideo;
        Regex videoRegex = null;
        String titleByURL = null;
        if ((videoRegex = new Regex(link.getPluginPatternMatcher(), PATTERN_VIDEO)).patternFind()) {
            extDefault = ".mp4";
            isVideo = true;
            titleByURL = videoRegex.getMatch(2);
        } else if ((videoRegex = new Regex(link.getPluginPatternMatcher(), PATTERN_VIDEO_URL)).patternFind()) {
            extDefault = ".mp4";
            isVideo = true;
            titleByURL = null;
        } else if ((videoRegex = new Regex(link.getPluginPatternMatcher(), PATTERN_VIDEO_EMBED)).patternFind()) {
            extDefault = ".mp4";
            isVideo = true;
            titleByURL = videoRegex.getMatch(2);
        } else {
            extDefault = ".jpg";
            isVideo = false;
            titleByURL = new Regex(link.getPluginPatternMatcher(), PATTERN_PHOTO).getMatch(2);
        }
        String fallbackFilename;
        if (titleByURL != null) {
            fallbackFilename = titleByURL.replace("-", " ").trim() + extDefault;
        } else {
            fallbackFilename = this.getFID(link) + extDefault;
        }
        if (!link.isNameSet()) {
            link.setName(fallbackFilename);
        }
        if (account != null) {
            this.login(account, false);
        }
        br.getPage(getPluginContentURL(link));
        if (this.br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (this.br.getHttpConnection().getResponseCode() == 410) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (br.containsHTML("id=\"deletedfile\"")) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (!this.br.getURL().contains(this.getFID(link))) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        boolean isAgeVerificationBlocked = isAgeVerificationBlocked(br);
        if (isAgeVerificationBlocked && new Regex(br._getURL().getPath(), PATTERN_VIDEO).patternFind()) {
            logger.info("Trying to avoid age verification");
            /* 2025-07-28: Use video embed page to avoid the need of age verification. */
            br.getPage(br.getURL().replaceFirst("/video-", "/embed/"));
            isAgeVerificationBlocked = isAgeVerificationBlocked(br);
        }
        if (isAgeVerificationBlocked) {
            throw new PluginException(LinkStatus.ERROR_HOSTER_TEMPORARILY_UNAVAILABLE, "Age verification required! Change your IP or add a verified eporner account.");
        }
        String title = br.getRegex("<title>\\s*([^<]+)\\s*</title>").getMatch(0);
        String pic[] = null;
        Number downloadSize = null;
        String downloadURL = null;
        if (isVideo) {
            final String betterTitleByURL = new Regex(br.getURL(), PATTERN_VIDEO).getMatch(2);
            if (betterTitleByURL != null) {
                fallbackFilename = betterTitleByURL.replace("-", " ").trim() + extDefault;
            }
            findURL: {
                final boolean streamFallbackEnabled = get(getConfigInterface()).isFallbackStreamDownloadEnabled();
                String vq = null;
                final Object[] download = getDownloadURL(br, account, link);
                if (download != null) {
                    vq = (String) download[0];
                    downloadURL = (String) download[1];
                    downloadSize = (Number) download[2];
                    if (vq != null && downloadURL.contains(vq)) {
                        if (!isDownload) {
                            break findURL;
                        }
                        try {
                            probeDownloadURL(br.cloneBrowser(), link, account, downloadURL);
                            break findURL;
                        } catch (AccountRequiredException e) {
                            if (account == null && streamFallbackEnabled) {
                                logger.log(e);
                                logger.info("try fallback to stream download");
                            } else {
                                throw e;
                            }
                        }
                    } else if (vq == null && account != null) {
                        // we assume with account we can find/download best
                        break findURL;
                    }
                }
                if (streamFallbackEnabled) {
                    final Object[] stream = getStreamURL(br, account, link);
                    if (stream != null) {
                        vq = (String) stream[0];
                        downloadURL = (String) stream[1];
                        downloadSize = null;
                    }
                }
            }
            if (downloadURL == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
        } else {
            /* Photo */
            pic = br.getRegex(">\\s*Pic\\s*(\\d+)\\s*of\\s*(\\d+)\\s*see").getRow(0);
            downloadURL = br.getRegex("src=\"(https?://[^\"]+)\" autoplay ").getMatch(0); // gifs -> mp4
            if (downloadURL == null) {
                downloadURL = br.getRegex("\"contentUrl\"\\s*:\\s*\"(.*?\\.(jpe?g|png))\"").getMatch(0);
                if (downloadURL == null) {
                    downloadURL = br.getRegex("class=\"mainphoto\" src=\"(https?://[^\"]+)").getMatch(0); // normal image -> jpg
                }
            }
            final String[] jsons = br.getRegex("<script type=\"application/ld\\+json\">([^<]+)</script>").getColumn(0);
            String betterPhotoTitle = null;
            if (jsons != null && jsons.length > 0) {
                for (final String json : jsons) {
                    final Map<String, Object> entries = restoreFromString(json, TypeRef.MAP);
                    betterPhotoTitle = (String) entries.get("name");
                    if (betterPhotoTitle != null) {
                        break;
                    }
                }
            }
            if (betterPhotoTitle == null) {
                logger.warning("Failed to find betterPhotoTitle");
            } else {
                title = betterPhotoTitle;
            }
        }
        String ext = null;
        if (downloadURL != null) {
            ext = Plugin.getFileNameExtensionFromURL(downloadURL);
        }
        if (ext == null) {
            ext = extDefault;
        }
        if (title != null) {
            title = Encoding.htmlDecode(title).trim();
            title = title.replaceFirst("(?i)\\s*Porn Pic - EPORNER\\s*", "");
            title = title.replaceFirst("\\s*\\- EPORNER Free HD Porn Tube\\s*", "");
            title = title.replaceFirst("\\s*- EPORNER\\s*", "");
            if (pic != null) {
                final int padLength = StringUtils.getPadLength(Integer.parseInt(pic[1]));
                title = StringUtils.formatByPadLength(padLength, Integer.parseInt(pic[0])) + "_" + title;
            }
            link.setFinalFileName(title + ext);
        } else {
            link.setFinalFileName(fallbackFilename);
        }
        if (downloadURL != null && !isBadDirecturl(downloadURL)) {
            final String completeURL = br.getURL(downloadURL).toExternalForm();
            link.setProperty(PROPERTY_DIRECTURL, completeURL);
            link.setProperty(PROPERTY_LAST_DIRECTURL, completeURL);
        }
        /*
         * 2020-05-26: Checking their downloadlink counts towards their daily downloadlimit so only check them if the filesize has not been
         * found already!
         */
        if (downloadSize != null) {
            link.setDownloadSize(downloadSize.longValue());
        } else if (link.getView().getBytesTotal() <= 0 && downloadURL != null && !isBadDirecturl(downloadURL)) {
            /* Only get filesize from url if we were not able to find it in html --> Saves us time! */
            probeDownloadURL(br.cloneBrowser(), link, account, downloadURL);
        }
        return AvailableStatus.TRUE;
    }

    protected void probeDownloadURL(final Browser br, final DownloadLink link, final Account account, final String downloadURL) throws Exception {
        br.setFollowRedirects(true);
        // In case the link redirects to the finallink
        URLConnectionAdapter con = null;
        try {
            con = br.openGetConnection(downloadURL);
            connectionErrorhandling(con, link, account);
            if (con.getCompleteContentLength() > 0) {
                if (con.isContentDecoded()) {
                    link.setDownloadSize(con.getCompleteContentLength());
                } else {
                    link.setVerifiedFileSize(con.getCompleteContentLength());
                }
            }
        } finally {
            try {
                con.disconnect();
            } catch (Throwable e) {
            }
        }
    }

    public static boolean isAgeVerificationBlocked(final Browser br) {
        if (br.containsHTML("id\\s*=\\s*\"agegate-title\"")) {
            return true;
        } else if (br.containsHTML("<title>\\s*Altersverifizierung")) {
            return true;
        } else if (br.containsHTML("<title>\\s*Eporner Age Verification")) {
            /* 2025-07-28: French users need to verify. Checking links or downloading is not possible in this state. */
            return true;
        } else {
            return false;
        }
    }

    private PreferredVideoCodec getPreferredVideoCodec(DownloadLink link) {
        final Regex videoUrlRegex = new Regex(link.getProperty(PROPERTY_LAST_DIRECTURL, link.getPluginPatternMatcher()), PATTERN_VIDEO_URL);
        if (videoUrlRegex.patternFind()) {
            if ("-av1".equalsIgnoreCase(videoUrlRegex.getMatch(4))) {
                return PreferredVideoCodec.AV1;
            } else {
                return PreferredVideoCodec.H264;
            }
        }
        final EpornerComConfig cfg = get(getConfigInterface());
        final PreferredVideoCodec ret = cfg.getPreferredVideoCodec();
        if (ret == PreferredVideoCodec.DEFAULT) {
            return PreferredVideoCodec.H264;
        }
        return ret;
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception {
        requestFileInformation(link);
        handleDownload(link, null);
    }

    @Override
    public String getPluginContentURL(final DownloadLink link) {
        final String url = link.getPluginPatternMatcher();
        if (new Regex(url, PATTERN_VIDEO_URL).patternFind() || new Regex(url, PATTERN_VIDEO_EMBED).patternFind()) {
            return "https://www.eporner.com/video-" + this.getFID(link) + "/";
        } else {
            return url;
        }
    }

    public void handleDownload(final DownloadLink link, final Account account) throws Exception {
        final String storedDirecturl = link.getStringProperty(PROPERTY_DIRECTURL);
        final String directurl;
        if (storedDirecturl != null) {
            if (account != null) {
                // required for higher quality downloads
                this.login(account, false);
            }
            directurl = storedDirecturl;
        } else {
            requestFileInformation(link, account, true);
            directurl = link.getStringProperty(PROPERTY_DIRECTURL);
            if (directurl == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            } else if (isBadDirecturl(directurl)) {
                errorBrokenVideo();
            }
        }
        try {
            link.setProperty(PROPERTY_LAST_DIRECTURL, directurl);
            dl = jd.plugins.BrowserAdapter.openDownload(br, link, directurl, true, 0);
            connectionErrorhandling(dl.getConnection(), link, account);
        } catch (final Exception e) {
            if (e instanceof PluginException) {
                switch (((PluginException) e).getLinkStatus()) {
                case LinkStatus.ERROR_IP_BLOCKED:
                case LinkStatus.ERROR_PREMIUM:
                    throw e;
                default:
                    break;
                }
            }
            if (storedDirecturl != null) {
                link.removeProperty(PROPERTY_DIRECTURL);
                throw new PluginException(LinkStatus.ERROR_RETRY, "Stored directurl expired", e);
            } else {
                throw e;
            }
        }
        dl.startDownload();
    }

    private void connectionErrorhandling(final URLConnectionAdapter con, final DownloadLink link, final Account account) throws PluginException, IOException {
        /* E.g. https://static.eporner.com/na.mp4 */
        if (isBadDirecturl(con.getURL().toExternalForm())) {
            errorBrokenVideo();
        }
        /* Double-check for broken/bad/dummy-video */
        final String etag = con.getRequest().getResponseHeader("etag");
        if (StringUtils.equalsIgnoreCase(etag, "\"52ee70df-9cdc1\"")) {
            errorBrokenVideo();
        }
        if (!this.looksLikeDownloadableContent(con)) {
            final Browser br = con.getRequest().getBrowser();
            br.followConnection(true);
            /* 2020-05-26: Limit = 100 videos per day for unregistered users, no limit for registered users */
            if (br.containsHTML(">\\s*You have downloaded more than|>\\s*Please try again tomorrow or register for free to unlock unlimited")) {
                if (account != null) {
                    /* 2020-05-26: This should never happen in account mode */
                    throw new AccountUnavailableException("Daily download limit reached or session error", 10 * 60 * 1000l);
                } else {
                    throw new PluginException(LinkStatus.ERROR_IP_BLOCKED, "Daily download limit reached", 60 * 60 * 1000l);
                }
            } else if (br.containsHTML(">\\s*Login & create account") || StringUtils.containsIgnoreCase(br.getURL(), "/login/")) {
                throw new AccountRequiredException("Account required for download in this resolution");
            } else {
                errorBrokenVideo();
            }
        }
    }

    private boolean isBadDirecturl(final String url) {
        if (url != null && url.matches("(?i)https?://[^/]+/na\\.(flv|mp4).*")) {
            return true;
        } else {
            return false;
        }
    }

    private void errorBrokenVideo() throws PluginException {
        throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Broken video?", 5 * 60 * 1000l);
    }

    private String getPreferredStreamQuality(final Account account, final DownloadLink link) {
        final Regex videoUrlRegex = new Regex(link.getProperty(PROPERTY_LAST_DIRECTURL, link.getPluginPatternMatcher()), PATTERN_VIDEO_URL);
        if (videoUrlRegex.patternFind()) {
            return videoUrlRegex.getMatch(1) + "p";
        }
        final EpornerComConfig cfg = get(getConfigInterface());
        final PreferredStreamQuality quality = cfg.getPreferredStreamQuality();
        switch (quality) {
        case Q2160P:
            return "2160p";
        case Q1440P:
            return "1440p";
        case Q1080P:
            return "1080p";
        case Q720P:
            return "720p";
        case Q480P:
            return "480p";
        case Q360P:
            return "360p";
        case Q240P:
            return "240p";
        case BEST:
        default:
            return null;
        }
    }

    public boolean login(final Account account, final boolean force) throws Exception {
        synchronized (account) {
            br.setCookiesExclusive(true);
            final Cookies cookies = account.loadCookies("");
            if (cookies != null) {
                logger.info("Attempting cookie login");
                this.br.setCookies(this.getHost(), cookies);
                if (!force) {
                    /* Do not validate cookies. */
                    return false;
                }
                br.getPage("https://www." + this.getHost() + "/");
                if (this.isLoggedin()) {
                    logger.info("Cookie login successful");
                    /* Refresh cookie timestamp */
                    account.saveCookies(br.getCookies(br.getHost()), "");
                    return true;
                } else {
                    logger.info("Cookie login failed");
                    account.clearCookies("");
                }
            }
            logger.info("Performing full login");
            br.getPage("https://www." + getHost());
            final String csrfToken = br.getRegex("EP\\.user\\.csrfToken\\s*=\\s*'([a-f0-9]+)").getMatch(0);
            if (csrfToken == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            final Form loginform = new Form();
            loginform.setMethod(MethodType.POST);
            loginform.setAction("/xhr/login/");
            loginform.put("xhr", "1");
            loginform.put("act", "login");
            loginform.put("login", Encoding.urlEncode(account.getUser()));
            loginform.put("pass", Encoding.urlEncode(account.getPass()));
            loginform.put("googleToken", "");
            loginform.put("ref", "/");
            final Request request = br.createFormRequest(loginform);
            request.getHeaders().put("X-CSRF-TOKEN", csrfToken);
            br.getPage(request);
            // {"status":1,"url":"\/profile\/USERNAME\/","user_hash":"HASH","user_id":USERID,"user_verified":1,"user_agever":1}
            /* 2020-05-26: E.g. login failed: {"status":0,"msg_head":"Login failed.","msg_body":"Bad login\/password"} */
            final Map<String, Object> response = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
            if (((Number) response.get("status")).intValue() == 0) {
                throw new AccountInvalidException();
            } else if (response.get("user_id") == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            try {
                br.getPage("/");
                if (!isLoggedin()) {
                    throw new AccountInvalidException();
                }
            } catch (BrowserException e) {
                if (e.getRequest().getHttpConnection().getResponseCode() != 429) {
                    throw e;
                }
                logger.log(e);
            }
            account.saveCookies(br.getCookies(br.getHost()), "");
            return true;
        }
    }

    private boolean isLoggedin() {
        return br.containsHTML("/logout");
    }

    /** Free accounts do not have any downloadlimits. Anonymous users can download max. 100 files per day. */
    @Override
    public AccountInfo fetchAccountInfo(final Account account) throws Exception {
        final AccountInfo ai = new AccountInfo();
        login(account, true);
        ai.setUnlimitedTraffic();
        account.setType(AccountType.FREE);
        account.setConcurrentUsePossible(false);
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
    public Class<? extends EpornerComConfig> getConfigInterface() {
        return EpornerComConfig.class;
    }

    @Override
    public boolean hasCaptcha(final DownloadLink link, final jd.plugins.Account acc) {
        /* 2020-05-26: No captchas at all */
        return false;
    }

    @Override
    public void reset() {
    }

    @Override
    public void resetDownloadlink(DownloadLink link) {
        link.removeProperty(PROPERTY_LAST_DIRECTURL);
        link.removeProperty(PROPERTY_DIRECTURL);
    }
}