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
package jd.plugins.decrypter;

import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.JSonStorage;
import org.appwork.storage.TypeRef;
import org.appwork.storage.config.annotations.AboutConfig;
import org.appwork.storage.config.annotations.DefaultBooleanValue;
import org.appwork.storage.config.annotations.DescriptionForConfigEntry;
import org.appwork.utils.StringUtils;
import org.jdownloader.plugins.components.hls.HlsContainer;
import org.jdownloader.plugins.config.Order;
import org.jdownloader.plugins.config.PluginConfigInterface;
import org.jdownloader.plugins.config.PluginHost;
import org.jdownloader.plugins.config.Type;

import jd.PluginWrapper;
import jd.controlling.ProgressController;
import jd.http.requests.GetRequest;
import jd.parser.Regex;
import jd.plugins.CryptedLink;
import jd.plugins.DecrypterPlugin;
import jd.plugins.DecrypterRetryException;
import jd.plugins.DecrypterRetryException.RetryReason;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForDecrypt;
import jd.plugins.hoster.GenericM3u8;

/**
 * ceskatelevize.cz (iVysilani / porady)
 *
 * The site is a Next.js app; the actual player is a separate React app on player.ceskatelevize.cz which asks a JSON API for a time-limited
 * CDN URL. That API only answers CORS requests coming from the player, which is what the x-device/x-geoip-country headers below reproduce.
 *
 * JDownloader has no DASH downloader (only HDS/HLS), so we request streamType=hls and feed the master playlist into GenericM3u8. ČT offers
 * the same qualities over HLS as over DASH (up to 1080p), so nothing is lost.
 */
@DecrypterPlugin(revision = "$Revision: 54220 $", interfaceVersion = 3, names = { "ceskatelevize.cz" }, urls = { "https?://(?:www\\.)?ceskatelevize\\.cz/(?:porady|ivysilani)/.+" })
public class CeskaTelevize extends PluginForDecrypt {
    private static final String API_STREAMDATA = "https://api.ceskatelevize.cz/video/v1/playlist-vod/v1/stream-data/media/external/";

    public CeskaTelevize(final PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, final ProgressController progress) throws Exception {
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final String contenturl = param.getCryptedUrl();
        br.setFollowRedirects(true);
        final String idec = new Regex(contenturl, "/(\\d{12,15})(?:-[^/]*)?/?(?:[?#].*)?$").getMatch(0);
        if (idec == null) {
            /* Show/series page -> crawl the episode URLs and let this plugin handle them. */
            br.getPage(contenturl);
            final HashSet<String> dupes = new HashSet<String>();
            final String[] episodeURLs = br.getRegex("(?:https?://(?:www\\.)?ceskatelevize\\.cz)?(/porady/[a-z0-9\\-]+/\\d{12,15}(?:-[^\"'<>\\s/]+)?/?)").getColumn(0);
            for (final String episodeURL : episodeURLs) {
                if (!dupes.add(episodeURL)) {
                    continue;
                }
                final DownloadLink dl = this.createDownloadlink("https://www.ceskatelevize.cz" + episodeURL);
                dl.setContentUrl(contenturl);
                ret.add(dl);
            }
            return ret;
        }
        final GetRequest request = br.createGetRequest(API_STREAMDATA + idec + "?canPlayDrm=false&quality=web&streamType=hls&origin=ivysilani&client=ivysilaniweb&clientVersion=0.37.6");
        request.getHeaders().put("x-device", "web");
        request.getHeaders().put("x-geoip-country", "cz");
        request.getHeaders().put(HTTPConstants.HEADER_REQUEST_ORIGIN, "https://player.ceskatelevize.cz");
        request.getHeaders().put(HTTPConstants.HEADER_REQUEST_REFERER, "https://player.ceskatelevize.cz/");
        br.getPage(request);
        final Map<String, Object> root;
        try {
            root = JSonStorage.restoreFromString(br.toString(), TypeRef.MAP);
        } catch (final Exception e) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, null, e);
        }
        final List<Map<String, Object>> streams = (List<Map<String, Object>>) root.get("streams");
        if (streams == null || streams.isEmpty()) {
            /*
             * No streams at all: the API answered with a playabilityError instead. Distinguish geo (retryable, the usual case outside CZ)
             * from DRM or an expired episode (fatal, retrying will not help).
             */
            final String playabilityError = (String) root.get("playabilityError");
            logger.info("No streams for IDEC " + idec + " -> " + playabilityError);
            final String errorText = playabilityError == null ? "" : playabilityError.toLowerCase(Locale.ROOT);
            if (errorText.contains("geo")) {
                throw new DecrypterRetryException(RetryReason.GEO, "CESKATELEVIZE_" + idec);
            } else if (errorText.contains("drm")) {
                throw new DecrypterRetryException(RetryReason.UNSUPPORTED_DRM, "DRM protected content is not supported by JDownloader");
            }
            throw new PluginException(LinkStatus.ERROR_FATAL, "Not playable" + (playabilityError == null ? "" : ": " + playabilityError));
        }
        final Map<String, Object> stream = streams.get(0);
        String title = (String) root.get("title");
        if (StringUtils.isEmpty(title)) {
            title = "ceskatelevize_" + idec;
        }
        title = title.replaceAll("[\\\\/:*?\"<>|]", "-").trim();
        final FilePackage fp = FilePackage.getInstance();
        fp.setName(title);
        /* Subtitles are not part of the HLS manifest; they are separate files in the JSON. */
        final List<Map<String, Object>> subtitles = (List<Map<String, Object>>) stream.get("subtitles");
        if (subtitles != null) {
            for (final Map<String, Object> subtitle : subtitles) {
                final List<Map<String, Object>> files = (List<Map<String, Object>>) subtitle.get("files");
                if (files == null) {
                    continue;
                }
                for (final Map<String, Object> file : files) {
                    if (!"vtt".equals(file.get("format"))) {
                        continue;
                    }
                    final String subURL = (String) file.get("url");
                    if (StringUtils.isEmpty(subURL)) {
                        continue;
                    }
                    final DownloadLink sub = this.createDownloadlink(subURL);
                    final String language = StringUtils.isEmpty((String) subtitle.get("language")) ? "cs" : (String) subtitle.get("language");
                    sub.setProperty(GenericM3u8.PROPERTY_CUSTOM_HOST, getHost());
                    sub.setName(title + "." + language + ".vtt");
                    sub.setFinalFileName(title + "." + language + ".vtt");
                    sub.setAvailable(true);
                    sub.setContentUrl(contenturl);
                    sub._setFilePackage(fp);
                    ret.add(sub);
                    break;
                }
            }
        }
        final String hlsMaster = (String) stream.get("url");
        if (StringUtils.isEmpty(hlsMaster)) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        /*
         * ČT marks DRM-only streams in the signed URL (drmOnly=true, sometimes encryption=wv). JDownloader cannot decrypt
         * Widevine/SAMPLE-AES, so reject those here with a clear message instead of handing HLSDownloader a stream that would only fail
         * later with "Encrypted HLS is not supported". Every free catalogue item tested so far is drmOnly=false, so this branch is
         * defensive rather than exercised.
         */
        if (hlsMaster.contains("drmOnly=true") || hlsMaster.contains("encryption=")) {
            logger.info("DRM protected content, refusing: " + hlsMaster);
            throw new DecrypterRetryException(RetryReason.UNSUPPORTED_DRM, "DRM protected content is not supported by JDownloader");
        }
        br.getPage(hlsMaster);
        final List<HlsContainer> qualities = HlsContainer.getHlsQualities(br);
        if (qualities == null || qualities.isEmpty()) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final CeskaTelevizeConfigInterface cfg = get(getConfigInterface());
        /* Highest bandwidth first: "best quality only" is the first element after sorting. */
        final List<HlsContainer> sorted = new ArrayList<HlsContainer>(qualities);
        Collections.sort(sorted, new Comparator<HlsContainer>() {
            @Override
            public int compare(final HlsContainer a, final HlsContainer b) {
                return Integer.compare(b.getBandwidth(), a.getBandwidth());
            }
        });
        final List<HlsContainer> selected = new ArrayList<HlsContainer>();
        final HashSet<String> dupes = new HashSet<String>();
        for (final HlsContainer quality : sorted) {
            if (!dupes.add(quality.getDownloadurl())) {
                continue;
            }
            if (cfg.isGrabBestQualityOnlyEnabled()) {
                if (selected.isEmpty()) {
                    selected.add(quality);
                }
                continue;
            }
            if (isQualityEnabled(cfg, bandwidthToHeight(quality.getBandwidth()))) {
                selected.add(quality);
            }
        }
        if (selected.isEmpty()) {
            /* Everything disabled in the settings -> fall back to the best quality instead of returning nothing. */
            selected.add(sorted.get(0));
        }
        for (final HlsContainer quality : selected) {
            final DownloadLink dl = this.createDownloadlink(GenericM3u8.createURLForThisPlugin(quality.getStreamURL()));
            /*
             * ČT's HLS master playlist has no RESOLUTION attribute, so HlsContainer.getHeight() is always -1 and the height can only be
             * derived from the bandwidth of the variant.
             */
            dl.setFinalFileName(title + "_hls_" + bandwidthToHeight(quality.getBandwidth()) + "p.mp4");
            quality.setPropertiesOnDownloadLink(dl);
            dl.setProperty(GenericM3u8.PROPERTY_CUSTOM_HOST, getHost());
            dl.setAvailable(true);
            dl.setContentUrl(contenturl);
            dl._setFilePackage(fp);
            ret.add(dl);
        }
        return ret;
    }

    @Override
    public Class<CeskaTelevizeConfigInterface> getConfigInterface() {
        return CeskaTelevizeConfigInterface.class;
    }

    /*
     * JDownloader discovers plugin settings via Plugin#getConfigInterface(), which only looks at nested classes of the plugin, so this
     * interface has to live here rather than in org.jdownloader.plugins.components.config. Values end up in
     * cfg/plugins/CRAWLER/ceskatelevize.cz/ and the panel appears under Settings -> Plugins -> ceskatelevize.cz.
     */
    @PluginHost(host = "ceskatelevize.cz", type = Type.CRAWLER)
    public static interface CeskaTelevizeConfigInterface extends PluginConfigInterface {
        @AboutConfig
        @DefaultBooleanValue(false)
        @DescriptionForConfigEntry("Enable to add only the best available quality (usually 1080p) = one video link per episode. Disabled by default, so the qualities selected below are added.")
        @Order(10)
        boolean isGrabBestQualityOnlyEnabled();

        void setGrabBestQualityOnlyEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(true)
        @DescriptionForConfigEntry("1080p (~6272 kbps)")
        @Order(20)
        boolean isGrab1080pEnabled();

        void setGrab1080pEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(true)
        @DescriptionForConfigEntry("720p (~3712 kbps)")
        @Order(30)
        boolean isGrab720pEnabled();

        void setGrab720pEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(false)
        @DescriptionForConfigEntry("576p (~2176 kbps)")
        @Order(40)
        boolean isGrab576pEnabled();

        void setGrab576pEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(false)
        @DescriptionForConfigEntry("404p (~1160 kbps)")
        @Order(50)
        boolean isGrab404pEnabled();

        void setGrab404pEnabled(boolean b);

        @AboutConfig
        @DefaultBooleanValue(false)
        @DescriptionForConfigEntry("288p (~628 kbps)")
        @Order(60)
        boolean isGrab288pEnabled();

        void setGrab288pEnabled(boolean b);
    }

    /** ČT's HLS master has no RESOLUTION attribute, so the quality tier is derived from the variant bandwidth. */
    private static int bandwidthToHeight(final int bandwidth) {
        if (bandwidth >= 5000000) {
            return 1080;
        } else if (bandwidth >= 3000000) {
            return 720;
        } else if (bandwidth >= 1800000) {
            return 576;
        } else if (bandwidth >= 900000) {
            return 404;
        } else {
            return 288;
        }
    }

    private static boolean isQualityEnabled(final CeskaTelevizeConfigInterface cfg, final int height) {
        switch (height) {
        case 1080:
            return cfg.isGrab1080pEnabled();
        case 720:
            return cfg.isGrab720pEnabled();
        case 576:
            return cfg.isGrab576pEnabled();
        case 404:
            return cfg.isGrab404pEnabled();
        default:
            return cfg.isGrab288pEnabled();
        }
    }
}
