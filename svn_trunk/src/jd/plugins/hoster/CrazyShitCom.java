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

import java.text.SimpleDateFormat;
import java.util.ArrayList;
import java.util.Date;
import java.util.List;
import java.util.TimeZone;
import java.util.regex.Pattern;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.config.annotations.AboutConfig;
import org.appwork.storage.config.annotations.DefaultBooleanValue;
import org.appwork.storage.config.annotations.DescriptionForConfigEntry;
import org.appwork.utils.StringUtils;
import org.appwork.utils.formatter.TimeFormatter;
import org.jdownloader.plugins.config.Order;
import org.jdownloader.plugins.config.PluginConfigInterface;
import org.jdownloader.plugins.config.PluginHost;
import org.jdownloader.plugins.config.Type;
import org.jdownloader.plugins.controller.LazyPlugin;

import jd.PluginWrapper;
import jd.http.URLConnectionAdapter;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.plugins.Account;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;

@HostPlugin(revision = "$Revision: 54328 $", interfaceVersion = 2, names = {}, urls = {})
public class CrazyShitCom extends PluginForHost {
    public CrazyShitCom(PluginWrapper wrapper) {
        super(wrapper);
    }

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "crazyshit.com" });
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
        return buildAnnotationUrls(getPluginDomains());
    }

    private static final Pattern PATTERN_VIDEO    = Pattern.compile("/cnt/medias/(\\d+)(?:-([A-Za-z0-9_\\-]+))?", Pattern.CASE_INSENSITIVE);
    private static final Pattern PATTERN_PIC      = Pattern.compile("/cnt/pics/(\\d+)(?:-([A-Za-z0-9_\\-]+))?", Pattern.CASE_INSENSITIVE);
    /* Shitshow items are videos which are also available as memes with the same ID. */
    private static final Pattern PATTERN_SHITSHOW = Pattern.compile("/shitshow/(\\d+)-([A-Za-z0-9_\\-]*)", Pattern.CASE_INSENSITIVE);
    /* The slug of memes without title is empty but the hyphen is mandatory. */
    private static final Pattern PATTERN_MEME     = Pattern.compile("/memes/(\\d+)-([A-Za-z0-9_\\-]*)", Pattern.CASE_INSENSITIVE);

    public static String[] buildAnnotationUrls(final List<String[]> pluginDomains) {
        final List<String> ret = new ArrayList<String>();
        for (final String[] domains : pluginDomains) {
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "/(" + PATTERN_VIDEO.pattern().substring(1) + "|" + PATTERN_PIC.pattern().substring(1) + "|" + PATTERN_MEME.pattern().substring(1) + "|" + PATTERN_SHITSHOW.pattern().substring(1) + ")");
        }
        return ret.toArray(new String[0]);
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.XXX };
    }

    /* Connection stuff */
    private String              dllink                    = null;
    /* Value of the "Last-Modified" header of the media file in milliseconds. */
    private static final String PROPERTY_UPLOAD_TIMESTAMP = "upload_timestamp";

    @Override
    public String getAGBLink() {
        return "https://" + getHost() + "/terms/";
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

    private boolean isMeme(final DownloadLink link) {
        return new Regex(link.getPluginPatternMatcher(), PATTERN_MEME).patternFind();
    }

    private boolean isPic(final DownloadLink link) {
        return new Regex(link.getPluginPatternMatcher(), PATTERN_PIC).patternFind();
    }

    private boolean isShitshow(final DownloadLink link) {
        return new Regex(link.getPluginPatternMatcher(), PATTERN_SHITSHOW).patternFind();
    }

    public String getContentURL(final DownloadLink link) {
        if (isShitshow(link)) {
            /* The shitshow page loads its video via JavaScript while the meme page contains it in its HTML. */
            return link.getPluginPatternMatcher().replaceFirst("(?i)/shitshow/", "/memes/");
        }
        return link.getPluginPatternMatcher();
    }

    private Regex getURLRegex(final DownloadLink link) {
        final Pattern pattern;
        if (isMeme(link)) {
            pattern = PATTERN_MEME;
        } else if (isPic(link)) {
            pattern = PATTERN_PIC;
        } else if (isShitshow(link)) {
            pattern = PATTERN_SHITSHOW;
        } else {
            pattern = PATTERN_VIDEO;
        }
        return new Regex(link.getPluginPatternMatcher(), pattern);
    }

    private String getFID(final DownloadLink link) {
        return getURLRegex(link).getMatch(0);
    }

    /** Returns "id-slug" or just "id" if the URL does not contain a slug. */
    private String getNameFromURL(final DownloadLink link) {
        final String slug = getURLRegex(link).getMatch(1);
        if (StringUtils.isEmpty(slug)) {
            return getFID(link);
        }
        return getFID(link) + "-" + slug;
    }

    private String getDefaultExtension(final DownloadLink link) {
        if (isMeme(link)) {
            return ".jpg";
        } else if (isPic(link)) {
            /* Most of them are animated GIFs but there are also JPG and WEBM items. */
            return ".gif";
        }
        return ".mp4";
    }

    @Override
    protected String getDefaultFileName(final DownloadLink link) {
        return getNameFromURL(link) + getDefaultExtension(link);
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        return true;
    }

    public int getMaxChunks(final DownloadLink link, final Account account) {
        return -2;
    }

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws Exception {
        dllink = null;
        br.setFollowRedirects(true);
        br.getPage(getContentURL(link));
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (!this.canHandle(br.getURL())) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final boolean isMemePage = isMeme(link) || isShitshow(link);
        String title = null;
        if (isMemePage) {
            /* Non existing memes: Response code 200 with an empty container for the requested meme. */
            if (br.containsHTML("class=\"top-meme\">\\s*</div>")) {
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            }
            title = br.getRegex("<meta property=\"og:title\" content=\"CrazyShit\\.com \\| ([^\"]*)\"").getMatch(0);
            /* The page also lists other memes -> Only look into the container of the requested one. */
            final String memeHTML = br.getRegex("class=\"top-meme\">(.*?)class=\"meme-hardlink\"").getMatch(0);
            if (memeHTML != null) {
                /* Memes can be images or videos. */
                dllink = new Regex(memeHTML, "data-meme-gallery=\"(https://[^<>\"]+)\"").getMatch(0);
                if (dllink == null) {
                    dllink = new Regex(memeHTML, "<source\\s*src=\"(https://[^<>\"]+)\"").getMatch(0);
                }
            }
        } else if (isPic(link)) {
            title = br.getRegex("<h1\\s*class=\"title\">\\s*(.*?)\\s*</h1").getMatch(0);
            /* Images are embedded via img tag, WEBM items via video tag. */
            dllink = br.getRegex("<(?:img|video) src=\"(https://[^<>\"]+)\"[^>]*class=\"main_image\"").getMatch(0);
        } else {
            title = br.getRegex("<h1\\s*class=\"title\">\\s*(.*?)\\s*</h1").getMatch(0);
            dllink = br.getRegex("source\\s*src=\"(https[^<>\"]*?)\"\\s*type=\"video").getMatch(0);
        }
        if (dllink != null) {
            dllink = Encoding.htmlOnlyDecode(dllink);
        }
        final String defaultExtension = getDefaultExtension(link);
        final String ext = dllink != null ? getFileNameExtensionFromURL(dllink, defaultExtension) : defaultExtension;
        if (title != null) {
            title = Encoding.htmlDecode(title);
            title = title.trim();
            title = title.replaceAll("\\<[^>]*>", "");
            /* Memes without title are displayed with title "." */
            if (title.matches("[\\.\\s]*")) {
                title = null;
            }
        }
        link.setFinalFileName(applyFilenameExtension(title != null ? title : getNameFromURL(link), ext));
        final boolean isPrependDateEnabled = get(this.getConfigInterface()).isPrependDataTimestampEnabled();
        if (dllink != null) {
            final boolean isDateMissing = isPrependDateEnabled && !link.hasProperty(PROPERTY_UPLOAD_TIMESTAMP);
            final boolean isSizeMissing = !PluginEnvironment.DOWNLOAD.isCurrentPluginEnvironment() && !link.isSizeSet();
            if (isDateMissing || isSizeMissing) {
                final URLConnectionAdapter con = basicLinkCheck(br.cloneBrowser(), br.createHeadRequest(dllink), link, link.getFinalFileName(), ext);
                final Date lastModified = TimeFormatter.parseDateString(con.getHeaderField(HTTPConstants.HEADER_RESPONSE_LAST_MODFIED));
                if (lastModified != null) {
                    link.setProperty(PROPERTY_UPLOAD_TIMESTAMP, lastModified.getTime());
                }
            }
        }
        if (isPrependDateEnabled && link.hasProperty(PROPERTY_UPLOAD_TIMESTAMP)) {
            final Date uploadDate = new Date(link.getLongProperty(PROPERTY_UPLOAD_TIMESTAMP, -1));
            final SimpleDateFormat dateFormat = new SimpleDateFormat("yyyyMMdd");
            dateFormat.setTimeZone(TimeZone.getTimeZone("UTC"));
            final String datePrefix = dateFormat.format(uploadDate);
            link.setFinalFileName(datePrefix + "_" + link.getFinalFileName());
        }
        return AvailableStatus.TRUE;
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception {
        requestFileInformation(link);
        if (dllink == null) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        dl = jd.plugins.BrowserAdapter.openDownload(br, link, dllink, this.isResumeable(link, null), this.getMaxChunks(link, null));
        handleConnectionErrors(br, dl.getConnection());
        dl.startDownload();
    }

    @Override
    protected boolean looksLikeDownloadableContent(final URLConnectionAdapter con) {
        final String etag = con.getHeaderField(HTTPConstants.HEADER_ETAG);
        if (StringUtils.equalsIgnoreCase(etag, "\"637be5da-11d2b\"") || StringUtils.equalsIgnoreCase(etag, "\"63a05f27-11d2b\"") || StringUtils.equalsIgnoreCase(etag, "\"5a56b09d-1485eb\"")) {
            /* Dummy video containing text "Video removed" */
            return false;
        } else if (con.getCompleteContentLength() == 73003) {
            /* 2022-12-19: Dummy video containing text "Video removed" */
            return false;
        }
        return super.looksLikeDownloadableContent(con);
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return Integer.MAX_VALUE;
    }

    @Override
    public Class<CrazyShitConfigInterface> getConfigInterface() {
        return CrazyShitConfigInterface.class;
    }

    @PluginHost(host = "crazyshit.com", type = Type.HOSTER)
    public interface CrazyShitConfigInterface extends PluginConfigInterface {
        public static final CrazyShitConfigInterface.CrazyShitConfigInterfaceTranslation TRANSLATION = new CrazyShitConfigInterfaceTranslation();

        public static class CrazyShitConfigInterfaceTranslation {
            public String getPrependDataTimestampEnabled_label() {
                return "Prepend upload date (UTC) to file name?";
            }
        }

        @AboutConfig
        @DefaultBooleanValue(false)
        @Order(10)
        @DescriptionForConfigEntry("Many items have the same title. In order to distinguish them in a consistent manner this option makes JDownloader prepend the year, month and day ['YYYYMMDD_'] of the upload [in UTC] to the file name. The date is taken from the 'Last-Modified' header of the media file.")
        boolean isPrependDataTimestampEnabled();

        void setPrependDataTimestampEnabled(boolean b);
    }
}
