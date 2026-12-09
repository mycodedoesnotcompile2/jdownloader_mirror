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
import java.net.MalformedURLException;
import java.net.URL;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.http.requests.PostRequest;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.plugins.Account;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;

import org.appwork.storage.TypeRef;
import org.appwork.utils.StringUtils;
import org.appwork.utils.net.URLHelper;
import org.jdownloader.downloader.hls.HLSDownloader;
import org.jdownloader.plugins.components.hls.HlsContainer;
import org.jdownloader.plugins.controller.LazyPlugin;

@HostPlugin(revision = "$Revision: 54292 $", interfaceVersion = 3, names = {}, urls = {})
public class VidaraTo extends PluginForHost {
    public VidaraTo(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.VIDEO_STREAMING };
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    @Override
    public String getAGBLink() {
        return "https://" + getHost() + "/tos";
    }

    private static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "vidara.to", "vidara.so", "vidaraa.cc", "streamix.so", "streamix.so", "stmix.io", "oisauh.co", "vabiou.com", "czzbgnw.com", "gasobni.com" });
        return ret;
    }

    protected List<String> getDeadDomains() {
        final ArrayList<String> deadDomains = new ArrayList<String>();
        deadDomains.add("stmix.io");
        deadDomains.add("streamix.so");
        return deadDomains;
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
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "/(?:e|v)/([A-Za-z0-9]{12,})");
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
    protected String getDefaultFileName(DownloadLink link) {
        return this.getFID(link) + ".mp4";
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        return true;
    }

    public int getMaxChunks(final DownloadLink link, final Account account) {
        return 0;
    }

    private String               hls_master                  = null;
    /* Matches everything which is neither a letter nor a number */
    private static final Pattern PATTERN_NO_LETTER_OR_NUMBER = Pattern.compile("[^\\p{L}\\p{N}]+");

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws IOException, PluginException {
        this.hls_master = null;
        final String fid = this.getFID(link);
        this.setBrowserExclusive();
        final Map<String, Object> json = new HashMap<String, Object>();
        json.put("device", "web");
        json.put("filecode", fid);
        final PostRequest request = br.createJSonPostRequest("https://" + getHost() + "/api/stream", json);
        br.getPage(request);
        if (br.getHttpConnection().getResponseCode() == 404) {
            /* {"error":"Video not found"} */
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final Map<String, Object> entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
        if (link.getFinalFileName() == null) {
            /*
             * Use the title of the API. If it does not contain a single letter or number (e.g. only symbols or emojis or empty/null), fall
             * back to the title of the HTML page and if that one is unusable too, use the file ID.
             */
            String filename = entries.get("title").toString();
            if (StringUtils.isEmpty(PATTERN_NO_LETTER_OR_NUMBER.matcher(filename).replaceAll(""))) {
                logger.info("Title from API is invalid -> Trying to find better title in html code");
                final Browser brc = createNewBrowserInstance();
                brc.getPage(link.getPluginPatternMatcher());
                filename = brc.getRegex("<title>\\s*(?:Watch)?\\s*(.*?)\\s*<").getMatch(0);
                if (filename != null) {
                    filename = Encoding.htmlDecode(filename);
                    if (StringUtils.isEmpty(PATTERN_NO_LETTER_OR_NUMBER.matcher(filename).replaceAll(""))) {
                        filename = null;
                    }
                }
                filename = StringUtils.firstNotEmpty(filename, fid);
                filename = Encoding.htmlOnlyDecode(filename);
            }
            filename = this.applyFilenameExtension(filename, ".mp4");
            link.setFinalFileName(filename);
        }
        this.hls_master = entries.get("streaming_url").toString();
        return AvailableStatus.TRUE;
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception, PluginException {
        handleDownload(link);
    }

    private void handleDownload(final DownloadLink link) throws Exception, PluginException {
        requestFileInformation(link);
        if (StringUtils.isEmpty(this.hls_master)) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        br.getPage(this.hls_master);
        final HlsContainer hlsbest = HlsContainer.findBestVideoByBandwidth(HlsContainer.getHlsQualities(this.br));
        if (hlsbest == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        checkFFmpeg(link, "Download a HLS Stream");
        final String url_hls = hlsbest.getDownloadurl();
        dl = new HLSDownloader(link, br, url_hls) {
            @Override
            protected String buildDownloadUrl(String url) {
                try {
                    /*
                     * server cache doesn't check for requested range and responds with last cached range response, which can be a small
                     * range or total different range, enforce cache miss with random timestamp
                     */
                    url = URLHelper.parseLocation(new URL(url), "&_=" + System.currentTimeMillis());
                } catch (MalformedURLException e) {
                    VidaraTo.this.getLogger().log(e);
                }
                return super.buildDownloadUrl(url);
            }
        };
        dl.startDownload();
    }

    @Override
    public boolean hasCaptcha(DownloadLink link, jd.plugins.Account acc) {
        return false;
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return Integer.MAX_VALUE;
    }
}