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

import java.time.Instant;
import java.time.LocalDateTime;
import java.time.ZoneId;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.config.annotations.AboutConfig;
import org.appwork.storage.config.annotations.DefaultBooleanValue;
import org.appwork.storage.config.annotations.DescriptionForConfigEntry;
import org.appwork.utils.StringUtils;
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

@HostPlugin(revision = "$Revision: 54246 $", interfaceVersion = 2, names = { "crazyshit.com" }, urls = { "https://(?:www\\.)?crazyshit\\.com/cnt/medias/(\\d+[A-Za-z0-9_\\-]+)" })
public class CrazyShitCom extends PluginForHost {
    public CrazyShitCom(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.XXX };
    }

    /* Connection stuff */
    private String dllink = null;

    @Override
    public String getAGBLink() {
        return "https://crazyshit.com/terms/";
    }

    private final String PATTERN_1 = "(?i)https://(?:www\\.)?crazyshit\\.com/cnt/medias/(\\\\d+[A-Za-z0-9_\\\\-]+)";

    @Override
    public String getLinkID(final DownloadLink link) {
        final String fid = getFID(link);
        if (fid != null) {
            return this.getHost() + "://" + fid;
        } else {
            return super.getLinkID(link);
        }
    }

    private String getFID(final DownloadLink link) {
        final String fid = new Regex(link.getPluginPatternMatcher(), PATTERN_1).getMatch(0);
        return fid;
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
        final String expectedExt = ".mp4";
        br.setFollowRedirects(true);
        br.getPage(link.getPluginPatternMatcher());
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (!this.canHandle(br.getURL())) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        // Find the title in HTML.
        String title = br.getRegex("<h1\\s*class=\"title\">\\s*(.*?)\\s*</h1").getMatch(0);
        // Find the timestamp in HTML.
        String timestampFormatted = null;
        final CrazyShitConfigInterface pluginConfig = get(this.getConfigInterface());
        if (pluginConfig.isPrependDataTimestampEnabled()) {
            final String timestampString = br.getRegex("<span\\s+class=\"timestamp\".*data-timestamp=\"(\\d+)\"").getMatch(0);
            // Convert unix timestampString to year, month and day.
            Long timestampValue = null;
            try {
                timestampValue = Long.parseLong(timestampString);
            } catch (NumberFormatException e) {
                // timestampValue = null;
            }
            if (null != timestampValue) {
                Instant instant = Instant.ofEpochSecond(timestampValue);
                final LocalDateTime ldt = LocalDateTime.ofInstant(instant, ZoneId.of("UTC"));
                final long year = ldt.getYear();
                final long month = ldt.getMonthValue();
                final long day = ldt.getDayOfMonth();
                timestampFormatted = String.format("%04d%02d%02d", year, month, day);
            }
        }
        // Find the video URL in HTML.
        dllink = br.getRegex("source\\s*src=\"(https[^<>\"]*?)\"\\s*type=\"video").getMatch(0);
        // Set properties.
        if (title != null) {
            title = Encoding.htmlDecode(title);
            title = title.trim();
            title = title.replaceAll("\\<[^>]*>", "");
            if (null != timestampFormatted) {
                title = timestampFormatted + "_" + title;
            }
            link.setFinalFileName(applyFilenameExtension(title, expectedExt));
        }
        if (dllink != null) {
            dllink = Encoding.htmlOnlyDecode(dllink);
            if (!PluginEnvironment.DOWNLOAD.isCurrentPluginEnvironment()) {
                basicLinkCheck(br.cloneBrowser(), br.createHeadRequest(dllink), link, link.getFinalFileName(), expectedExt);
            }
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
    protected boolean looksLikeDownloadableContent(URLConnectionAdapter con) {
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
    public void reset() {
    }

    @Override
    public void resetPluginGlobals() {
    }

    @Override
    public void resetDownloadlink(DownloadLink link) {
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
                return "Append UTC data-timestamp to file name?";
            }
        }

        @AboutConfig
        @DefaultBooleanValue(false)
        @Order(10)
        @DescriptionForConfigEntry("A lot of videos have the same title. In order to distinguish them in a consistent manner this option makes JDownloader prepend the year, month and day ['YYYYMMDD_'] as per the HTML tag attribute 'data-timestamp' [in UTC] to the title for the filename.")
        boolean isPrependDataTimestampEnabled();

        void setPrependDataTimestampEnabled(boolean b);
    }
}
