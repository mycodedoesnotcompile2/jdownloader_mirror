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
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.TypeRef;
import org.appwork.utils.StringUtils;
import org.appwork.utils.parser.UrlQuery;
import org.jdownloader.downloader.hls.HLSDownloader;
import org.jdownloader.downloader.hls.M3U8Playlist;
import org.jdownloader.plugins.controller.LazyPlugin;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.plugins.Account;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;

@HostPlugin(revision = "$Revision: 54278 $", interfaceVersion = 10, names = {}, urls = {})
public class Upload18To extends PluginForHost {
    public Upload18To(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.VIDEO_STREAMING, LazyPlugin.FEATURE.XXX };
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    @Override
    public String getAGBLink() {
        return "https://" + getHost() + "/page/terms";
    }

    private static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "upload18.to", "upload18.com", "upload18.org", "playrandom.click", "playfree.cyou", "playfree.sbs" });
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
            /* The player is served from random subdomains. */
            ret.add("https?://(?:[a-z0-9\\-]+\\.)?" + buildHostsPatternPart(domains) + "/play/index/([a-z0-9]{12})");
        }
        return ret.toArray(new String[0]);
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

    private String getFID(final DownloadLink link) {
        return new Regex(link.getPluginPatternMatcher(), this.getSupportedLinks()).getMatch(0);
    }

    @Override
    protected String getDefaultFileName(final DownloadLink link) {
        return this.getFID(link) + ".mp4";
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        return true;
    }

    public int getMaxChunks(final DownloadLink link, final Account account) {
        return 0;
    }

    private String hlsMaster = null;

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws IOException, PluginException {
        this.hlsMaster = null;
        final String fid = this.getFID(link);
        this.setBrowserExclusive();
        /*
         * The embed page is a wrapper around the real player. Without the headers of an embedded request it redirects to the login page or
         * runs into a Cloudflare challenge.
         */
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_SEC_FETCH_DEST, "iframe");
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_REFERER, StringUtils.firstNotEmpty(link.getReferrerUrl(), "https://" + getHost() + "/"));
        br.getPage("https://" + getHost() + "/play/index/" + fid);
        checkOffline();
        String playerURL = br.getRegex("<iframe[^>]*id=\"u18f\"[^>]*src=\"(https?://[^\"]+)\"").getMatch(0);
        if (playerURL == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        /* The URL of the player is signed and only valid for a short time. */
        playerURL = Encoding.htmlOnlyDecode(playerURL);
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_REFERER, "https://" + br.getHost(true) + "/");
        br.getPage(playerURL);
        checkOffline();
        final String json = br.getRegex("window\\.PLAYER_CONFIG\\s*=\\s*(\\{[^\r\n]*\\});").getMatch(0);
        if (json == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final Map<String, Object> config = restoreFromString(json, TypeRef.MAP);
        this.hlsMaster = config.get("m3u8").toString();
        String title = br.getRegex("<title>([^<]*)</title>").getMatch(0);
        if (title != null) {
            title = Encoding.htmlOnlyDecode(title).trim();
        }
        link.setFinalFileName(this.applyFilenameExtension(StringUtils.firstNotEmpty(title, fid), ".mp4"));
        return AvailableStatus.TRUE;
    }

    private void checkOffline() throws PluginException {
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception, PluginException {
        requestFileInformation(link);
        final String playerOrigin = "https://" + br.getHost(true);
        /*
         * Playlist and segments need the headers of an XHR request of the website player. With the headers of a page request the server
         * responds with error 404.
         */
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_ACCEPT, "*/*");
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_SEC_FETCH_DEST, "empty");
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_SEC_FETCH_MODE, "cors");
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_SEC_FETCH_SITE, "cross-site");
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_REFERER, playerOrigin + "/");
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_ORIGIN, playerOrigin);
        /* Just like the website player we add "tm=1" which makes the server deliver the playlist in the "U18E" format. */
        br.setKeepResponseContentBytes(true);
        br.getPage(this.hlsMaster + "&tm=1");
        br.setKeepResponseContentBytes(false);
        if (br.getHttpConnection().getResponseCode() != 200) {
            throw new PluginException(LinkStatus.ERROR_HOSTER_TEMPORARILY_UNAVAILABLE, "Failed to load HLS playlist: error " + br.getHttpConnection().getResponseCode());
        }
        final UrlQuery query = UrlQuery.parse(this.hlsMaster);
        final String playlist = decodePlaylist(br.getRequest().getResponseBytes(), query.get("k"), query.get("s"));
        br.getRequest().setHtmlCode(playlist);
        final List<M3U8Playlist> playlists = M3U8Playlist.parseM3U8(br);
        checkFFmpeg(link, "Download a HLS Stream");
        dl = new HLSDownloader(link, br, br.getURL(), playlists) {
            @Override
            protected Browser getRequestBrowser() {
                /*
                 * A referer header set on a browser instance is only used for its next request. Without the referer of the player the
                 * segment requests are answered with error 403.
                 */
                final Browser ret = super.getRequestBrowser();
                ret.getHeaders().put(HTTPConstants.HEADER_REQUEST_REFERER, playerOrigin + "/");
                return ret;
            }
        };
        dl.startDownload();
    }

    /**
     * Decodes the "U18E" envelope in which the server delivers the HLS playlist: All bytes after the header of 8 bytes are substituted via a
     * table which is derived from the URL parameters "k" and "s" of the playlist URL.
     */
    private String decodePlaylist(final byte[] data, final String key, final String sessionID) throws PluginException {
        /* Header: "U18E", version, flags, 2 unused bytes */
        if (data.length < 8 || !new String(data, 0, 4, StandardCharsets.ISO_8859_1).equals("U18E") || data[4] != 1) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Unsupported playlist format");
        }
        /* The seed of the random generator is the FNV-1a hash of both parameters. */
        int seed = 0x811c9dc5;
        for (final byte b : ("u18e1|" + key + "|" + sessionID).getBytes(StandardCharsets.UTF_8)) {
            seed ^= b & 0xff;
            seed *= 16777619;
        }
        /* Shuffle all byte values with the "mulberry32" random generator. */
        final int[] permutation = new int[256];
        for (int i = 0; i < 256; i++) {
            permutation[i] = i;
        }
        for (int i = 255; i > 0; i--) {
            seed += 0x6D2B79F5;
            int random = (seed ^ (seed >>> 15)) * (seed | 1);
            random = (random + (random ^ (random >>> 7)) * (random | 61)) ^ random;
            random ^= random >>> 14;
            final int j = (int) ((random & 0xffffffffL) % (i + 1));
            final int swap = permutation[i];
            permutation[i] = permutation[j];
            permutation[j] = swap;
        }
        final byte[] substitution = new byte[256];
        for (int i = 0; i < 256; i++) {
            substitution[permutation[i]] = (byte) i;
        }
        final byte[] decoded = new byte[data.length - 8];
        for (int i = 0; i < decoded.length; i++) {
            decoded[i] = substitution[data[i + 8] & 0xff];
        }
        final String text = new String(decoded, StandardCharsets.UTF_8);
        if ((data[5] & 1) == 0) {
            return text;
        }
        /*
         * Compact format: The first line contains the repeating parts of the segment URLs which are replaced by control characters in the
         * rest of the playlist.
         */
        final String[] header = new Regex(text, "^#U18C1 B=(\\S*) E=(\\S*) Q=([^\n]*)\n").getRow(0);
        if (header == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Unsupported playlist header");
        }
        return text.substring(text.indexOf('\n') + 1).replace("\3", "&" + header[2]).replace("\2", "?e=" + header[1] + "&h=").replace("\1", header[0]);
    }

    @Override
    public boolean hasCaptcha(final DownloadLink link, final Account account) {
        return false;
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return Integer.MAX_VALUE;
    }
}
