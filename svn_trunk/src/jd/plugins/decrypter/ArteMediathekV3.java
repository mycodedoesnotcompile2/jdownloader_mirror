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

import java.net.URL;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.regex.Pattern;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.TypeRef;
import org.appwork.utils.DebugMode;
import org.appwork.utils.Regex;
import org.appwork.utils.StringUtils;
import org.jdownloader.downloader.hls.M3U8Playlist;
import org.jdownloader.plugins.components.config.ArteMediathekConfig;
import org.jdownloader.plugins.components.config.ArteMediathekConfig.FilenameSchemeType;
import org.jdownloader.plugins.components.config.ArteMediathekConfig.LANGUAGE;
import org.jdownloader.plugins.components.config.ArteMediathekConfig.LanguageSelectionMode;
import org.jdownloader.plugins.components.config.ArteMediathekConfig.PackagenameSchemeType;
import org.jdownloader.plugins.components.config.ArteMediathekConfig.QualitySelectionFallbackMode;
import org.jdownloader.plugins.components.config.ArteMediathekConfig.QualitySelectionMode;
import org.jdownloader.plugins.components.config.ArteMediathekConfig.ThumbnailFilenameMode;
import org.jdownloader.plugins.components.hls.HlsContainer;
import org.jdownloader.plugins.components.hls.HlsContainer.CODEC_TYPE;
import org.jdownloader.plugins.components.hls.HlsContainer.StreamCodec;
import org.jdownloader.plugins.components.hls.HlsContainerStorable;
import org.jdownloader.plugins.controller.LazyPlugin;
import org.jdownloader.scripting.JavaScriptEngineFactory;

import jd.PluginWrapper;
import jd.controlling.ProgressController;
import jd.http.Browser;
import jd.plugins.Account;
import jd.plugins.CryptedLink;
import jd.plugins.DecrypterPlugin;
import jd.plugins.DecrypterRetryException;
import jd.plugins.DecrypterRetryException.RetryReason;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;
import jd.plugins.LinkStatus;
import jd.plugins.Plugin;
import jd.plugins.PluginException;
import jd.plugins.PluginForDecrypt;
import jd.plugins.hoster.ArteTv;
import jd.plugins.hoster.DirectHTTP;

@DecrypterPlugin(revision = "$Revision: 54242 $", interfaceVersion = 4, names = {}, urls = {})
public class ArteMediathekV3 extends PluginForDecrypt {
    public ArteMediathekV3(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        prepBRAPI(br);
        return br;
    }

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForDecrypt, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "arte.tv", "arte.fr" });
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

    public static String[] buildAnnotationUrls(final List<String[]> pluginDomains) {
        final List<String> ret = new ArrayList<String>();
        for (final String[] domains : pluginDomains) {
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "(?:" + PATTERN_VIDEO.pattern() + "|" + PATTERN_COLLECTION.pattern() + ")");
        }
        return ret.toArray(new String[0]);
    }

    private static final Pattern PATTERN_VIDEO                    = Pattern.compile("/([a-z]{2}/videos/\\d+-\\d+-[A-Z]+(/([a-z0-9\\-]+)/?)?|embeds/[a-z]{2}/\\d+-\\d+-[A-Z]+)");
    /* Collection/series e.g. /fr/videos/RC-028300/blood/ */
    private static final Pattern PATTERN_COLLECTION               = Pattern.compile("/[a-z]{2}/videos/RC-\\d+(?:/[a-z0-9\\-]+/?)?");
    private static final String  API_PLAYER_BASE                  = "https://api.arte.tv/api/player/v2";
    private static final String  API_EMAC_BASE                    = "https://api.arte.tv/api/emac/v3";
    private static final String  API_BASE                         = "https://api.arte.tv/api/opa/v3";
    private final String         PROPERTY_VIDEO_ID                = "video_id";
    private final String         PROPERTY_TITLE                   = "title";
    private final String         PROPERTY_SUBTITLE                = "subtitle";
    private final String         PROPERTY_TITLE_AND_SUBTITLE      = "title_and_subtitle";
    private final String         PROPERTY_DATE                    = "date";
    private final String         PROPERTY_ORIGINAL_FILENAME       = "original_filename";
    private final String         PROPERTY_ORIGINAL_AUDIO_LANGUAGE = "original_audio_language";
    private final String         PROPERTY_AUDIO_CODE              = "audio_code";
    // ex
    // versionCode
    // e.g.
    // VF,
    // VF-STA,
    // VA
    private final String         PROPERTY_AUDIO_SHORT_LABEL       = "audioShortLabel";
    // e.g.
    // DE,
    // FR
    private final String         PROPERTY_AUDIO_LABEL             = "audioLabel";
    // e.g.
    // Deutsch,
    // Französisch
    private final String         PROPERTY_WIDTH                   = "width";
    private final String         PROPERTY_HEIGHT                  = "height";
    private final String         PROPERTY_BITRATE                 = "bitrate";
    private final String         PROPERTY_VIDEO_CODEC             = "video_codec";
    private final String         PROPERTY_PLATFORM                = "platform";
    private final String         PROPERTY_TYPE                    = "type";
    private final String         TYPE_NORMAL                      = "https?://[^/]+/([a-z]{2})/videos/(\\d+-\\d+-[A-Z]+)(/([a-z0-9\\-]+)/?)?";
    private final String         TYPE_EMBED                       = "https?://[^/]+/embeds/([a-z]{2})/(\\d+-\\d+-[A-Z]+)";

    private static Browser prepBRAPI(final Browser br) {
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_AUTHORIZATION, "Bearer Nzc1Yjc1ZjJkYjk1NWFhN2I2MWEwMmRlMzAzNjI5NmU3NWU3ODg4ODJjOWMxNTMxYzEzZGRjYjg2ZGE4MmIwOA");
        return br;
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.BUBBLE_NOTIFICATION };
    }

    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, ProgressController progress) throws Exception {
        if (new Regex(param.getCryptedUrl(), PATTERN_COLLECTION).patternFind()) {
            final Regex urlinfo = new Regex(param.getCryptedUrl(), "/([a-z]{2})/videos/(RC-\\d+)");
            return crawlCollection(urlinfo.getMatch(0), urlinfo.getMatch(1));
        }
        return crawlPrograms(param);
    }

    /**
     * Crawls all episodes/videos of a collection ("series"). Each season is a sub-collection which has its own playlist. The episode URLs
     * are returned as new links which will be processed by this plugin again (single video handling).
     *
     * @param urlLanguageParam
     *            Language code from the URL, e.g. "fr". Can be null: Fallback is French if the OS default language is French, otherwise
     *            German.
     * @param collectionID
     *            Collection ID, e.g. "RC-028300". Must not be null.
     * @throws IllegalArgumentException
     *             if collectionID is null
     */
    private ArrayList<DownloadLink> crawlCollection(final String urlLanguageParam, final String collectionID) throws Exception {
        if (collectionID == null) {
            throw new IllegalArgumentException("collectionID must not be null");
        }
        final String urlLanguage;
        if (urlLanguageParam != null) {
            urlLanguage = urlLanguageParam;
        } else if (Locale.FRENCH.getLanguage().equals(Locale.getDefault().getLanguage())) {
            urlLanguage = "fr";
        } else {
            urlLanguage = "de";
        }
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        /* The public player API does not need the bearer token. */
        final Browser brc = createNewBrowserInstance();
        brc.getHeaders().remove(HTTPConstants.HEADER_REQUEST_AUTHORIZATION);
        brc.getPage(API_EMAC_BASE + "/" + urlLanguage + "/web/collections/" + collectionID + "/");
        if (brc.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final Map<String, Object> collection = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
        /* Each season is a sub-collection zone with ID "<collectionID>_<seasonID>". */
        final List<String> playlistIDs = new ArrayList<String>();
        final List<Map<String, Object>> zones = (List<Map<String, Object>>) collection.get("zones");
        for (final Map<String, Object> zone : zones) {
            if (!"collection_subcollection".equals(zone.get("name"))) {
                continue;
            }
            final String seasonID = new Regex(zone.get("id").toString(), "_(RC-\\d+)$").getMatch(0);
            if (seasonID != null && !playlistIDs.contains(seasonID)) {
                playlistIDs.add(seasonID);
            }
        }
        if (playlistIDs.isEmpty()) {
            /* No seasons -> The collection itself is the playlist. */
            playlistIDs.add(collectionID);
        }
        final String collectionTitle = (String) collection.get("title");
        /* Playlists may contain the same episode multiple times. */
        final HashSet<String> dupes = new HashSet<String>();
        for (final String playlistID : playlistIDs) {
            brc.getPage(API_PLAYER_BASE + "/playlist/" + urlLanguage + "/" + playlistID);
            final Map<String, Object> playlist = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
            final Map<String, Object> attributes = (Map<String, Object>) JavaScriptEngineFactory.walkJson(playlist, "data/attributes");
            final List<Map<String, Object>> items = (List<Map<String, Object>>) attributes.get("items");
            final String seasonTitle = (String) JavaScriptEngineFactory.walkJson(attributes, "metadata/title");
            final FilePackage fp = FilePackage.getInstance();
            fp.setName(seasonTitle != null ? seasonTitle : collectionTitle);
            for (final Map<String, Object> item : items) {
                final String providerId = item.get("providerId").toString();
                if (!dupes.add(providerId)) {
                    continue;
                }
                final String episodeURL = (String) JavaScriptEngineFactory.walkJson(item, "link/url");
                final DownloadLink episode = createDownloadlink(episodeURL);
                episode._setFilePackage(fp);
                ret.add(episode);
                distribute(episode);
            }
        }
        if (ret.isEmpty()) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        return ret;
    }

    private ArrayList<DownloadLink> crawlPrograms(final CryptedLink param) throws Exception {
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final ArteMediathekConfig cfg = get(this.getConfigInterface());
        final List<Integer> selectedQualitiesHeight = getSelectedHTTPQualities();
        /* Mode BEST does not depend on the selected qualities so an empty selection is irrelevant there. */
        switch (cfg.getQualitySelectionMode()) {
        case BEST:
            break;
        default:
            if (selectedQualitiesHeight.isEmpty() && cfg.getQualitySelectionFallbackMode() == QualitySelectionFallbackMode.NONE) {
                logger.info("User has deselected all qualities and set QualitySelectionFallbackMode to QualitySelectionFallbackMode.NONE --> Doing nothing");
                return ret;
            }
            break;
        }
        final String contenturl = param.getCryptedUrl();
        final String urlLanguage = getUrlLanguage(contenturl);
        final String contentID = gerUrlContentID(contenturl);
        prepBRAPI(br);
        /* API will return all results in german or french depending on 'urlLanguage'! */
        br.getPage(API_BASE + "/programs/" + urlLanguage + "/" + contentID);
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final Map<String, Object> entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
        final Object errorsO = entries.get("errors");
        if (errorsO != null) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final List<Map<String, Object>> programs = (List<Map<String, Object>>) entries.get("programs");
        PluginException lastException = null;
        for (final Map<String, Object> program : programs) {
            try {
                ret.addAll(this.crawlProgram(param, program));
            } catch (final PluginException ex) {
                lastException = ex;
            }
        }
        if (ret.isEmpty() && lastException != null) {
            throw lastException;
        }
        return ret;
    }

    private String getUrlLanguage(final String url) {
        if (url.matches(TYPE_NORMAL)) {
            return new Regex(url, TYPE_NORMAL).getMatch(0);
        } else {
            return new Regex(url, TYPE_EMBED).getMatch(0);
        }
    }

    private String gerUrlContentID(final String url) {
        if (url.matches(TYPE_NORMAL)) {
            return new Regex(url, TYPE_NORMAL).getMatch(1);
        } else {
            return new Regex(url, TYPE_EMBED).getMatch(1);
        }
    }

    private ArrayList<DownloadLink> crawlProgram(final CryptedLink param, final Map<String, Object> program) throws Exception {
        final Map<String, Object> availability = (Map<String, Object>) program.get("availability");
        if (availability == null) {
            /* Message in browser should be "No video available" */
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final Boolean hasVideoStreams = (Boolean) availability.get("hasVideoStreams");
        // final Object broadcastBegin = availability.get("broadcastBegin");
        // broadcastBegin can be null even for available videos
        if (!Boolean.TRUE.equals(hasVideoStreams)) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final Map<String, Object> vid = (Map<String, Object>) program.get("mainVideo");
        return crawlVideo(param, vid);
    }

    private ArrayList<DownloadLink> crawlVideo(final CryptedLink param, final Map<String, Object> vid) throws Exception {
        final String contenturl = param.getCryptedUrl();
        final String kind = vid.get("kind").toString();
        if (kind.equalsIgnoreCase("LIVE")) {
            logger.info("Livestreams are not supported");
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (!kind.matches("(?i)(BONUS|PROGRAMM|SHOW)")) {
            logger.info("Unknown kind Label: " + kind);
        }
        final ArteTv hosterplugin = (ArteTv) this.getNewPluginForHostInstance(this.getHost());
        final String programId = vid.get("programId").toString();
        final String title = vid.get("title").toString();
        final String date;
        final Object firstBroadcastDateO = vid.get("firstBroadcastDate");
        if (firstBroadcastDateO != null) {
            date = firstBroadcastDateO.toString();
        } else {
            date = vid.get("creationDate").toString();
        }
        final String language = vid.get("language").toString();
        final String dateFormatted = new Regex(date, "^(\\d{4}-\\d{2}-\\d{2})").getMatch(0);
        final String shortDescription = (String) vid.get("shortDescription");
        final String platform = vid.get("platform").toString();
        final String videoStreamsAPIV3URL = (String) JavaScriptEngineFactory.walkJson(vid, "links/videoStreams/web/href");
        /*
         * The APIv3 request cannot be used anymore since 2024-09 since the auth has changed(?) More information:
         * https://board.jdownloader.org/showthread.php?t=96449
         */
        final boolean allowUseAPIV3 = true;
        final boolean allowUseHbbTV2 = false;
        final List<Map<String, Object>> videoStreams = new ArrayList<Map<String, Object>>();
        if (!StringUtils.isEmpty(videoStreamsAPIV3URL) && allowUseAPIV3) {
            prepBRAPI(br);
            br.getPage(videoStreamsAPIV3URL);
            final Map<String, Object> entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
            List<Map<String, Object>> responseVideoStreams = (List<Map<String, Object>>) entries.get("videoStreams");
            if (responseVideoStreams == null || responseVideoStreams.isEmpty()) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            videoStreams.addAll(responseVideoStreams);
        } else if (allowUseHbbTV2) {
            /* APIv2: This gives us only progressive streams and only up to 720p */
            /* disabled/offline due to php security issue */
            final String videoStreamsAPIV2URL = String.format("https://www.arte.tv/hbbtvv2/services/web/index.php/OPA/v3/streams/%s/%s/%s", programId, kind.toUpperCase(Locale.ENGLISH), language);
            br.getPage(videoStreamsAPIV2URL);
            final Map<String, Object> entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
            List<Map<String, Object>> responseVideoStreams = (List<Map<String, Object>>) entries.get("videoStreams");
            if (responseVideoStreams == null || responseVideoStreams.isEmpty()) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            videoStreams.addAll(responseVideoStreams);
        }
        final ArteMediathekConfig cfg = get(this.getConfigInterface());
        final Browser brc = createNewBrowserInstance();
        brc.getHeaders().remove(HTTPConstants.HEADER_REQUEST_AUTHORIZATION);
        final String playerConfigURL = String.format("https://api.arte.tv/api/player/v2/config/%s/%s", language, programId);
        brc.getPage(playerConfigURL);
        final Map<String, Object> player = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
        String originalVersionAudioLanguage = null;
        boolean drmNotificationDisplayed = false;
        final List<Map<String, Object>> streams = (List<Map<String, Object>>) JavaScriptEngineFactory.walkJson(player, "data/attributes/streams");
        final Map<String, Object> error = (Map<String, Object>) JavaScriptEngineFactory.walkJson(player, "data/attributes/error");
        if (streams.isEmpty() && error != null && error.containsKey("code")) {
            final Object errorCode = error.get("code");
            final String msg = (StringUtils.valueOrEmpty(StringUtils.valueOfOrNull(error.get("title"))) + " " + StringUtils.valueOrEmpty(StringUtils.valueOfOrNull(error.get("message")))).trim();
            if ("ERROR_GEOLOCATION".equals(errorCode)) {
                throw new DecrypterRetryException(RetryReason.GEO, msg);
            } else if ("ERROR_AGE_RESTRICTION_16".equals(errorCode)) {
                throw new DecrypterRetryException(RetryReason.AGE_VERIFICATION_REQUIRED, msg);
            }
            logger.info("Cannot crawl HLS:" + errorCode + "|" + msg);
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, StringUtils.valueOfOrNull(errorCode));
        }
        boolean settingsFiltered = false;
        Boolean DRM_checked = null;
        for (final Map<String, Object> stream : streams) {
            final List<Map<String, Object>> versions = (List<Map<String, Object>>) stream.get("versions");
            originalVersionAudioLanguage: if (versions != null && originalVersionAudioLanguage == null) {
                // find audio language for Original version
                for (final Map<String, Object> version : versions) {
                    if (VersionType.parse(StringUtils.valueOfOrNull(version.get("code"))) == VersionType.ORIGINAL) {
                        originalVersionAudioLanguage = StringUtils.toUpperCaseOrNull((String) version.get("audioLanguage"), Locale.ROOT);
                        break originalVersionAudioLanguage;
                    }
                }
            }
            final String url = stream.get("url").toString();
            final Browser hls = brc.cloneBrowser();
            hls.getPage(url);
            final List<HlsContainer> qualities = HlsContainer.getHlsQualities(hls);
            hlsQualities: for (HlsContainer quality : qualities) {
                if (DRM_checked == null) {
                    final Browser check = hls.cloneBrowser();
                    check.getPage(quality.getStreamURL());
                    final List<M3U8Playlist> m3u8 = M3U8Playlist.parseM3U8(check);
                    if (m3u8.get(0).isEncrypted()) {
                        DRM_checked = Boolean.TRUE;
                        logger.info("skip HLS due to DRM protection:" + m3u8.get(0).getEncryptionMethod());
                        if (!drmNotificationDisplayed) {
                            /* Display information message to user (only once per video) */
                            drmNotificationDisplayed = true;
                            this.displayBubbleNotification("DRM protected content", title + "\r\nSome or all streams of this video cannot be downloaded because they are DRM protected!");
                        }
                        break hlsQualities;
                    }
                    DRM_checked = Boolean.FALSE;
                }
                final StreamCodec streamCodec = quality.getCodecType(CODEC_TYPE.VIDEO);
                if (streamCodec == null) {
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
                switch (streamCodec.getCodec()) {
                case AVC:
                    if (!cfg.getCodecSelection().contains(ArteMediathekConfig.Codec.H264)) {
                        settingsFiltered = true;
                        continue;
                    }
                    break;
                case HEVC:
                    if (!cfg.getCodecSelection().contains(ArteMediathekConfig.Codec.H265)) {
                        settingsFiltered = true;
                        continue;
                    }
                    break;
                default:
                    continue;
                }
                for (HlsContainer.MEDIA media : quality.getMedia()) {
                    if (!HlsContainer.MEDIA.TYPE.AUDIO.equals(media._getType())) {
                        continue;
                    }
                    if (media.getCharacteristics() == null) {
                        /* Skip this audio track instead of failing the whole video. */
                        logger.info("Skipping audio track without characteristics: " + media.getName());
                        continue;
                    }
                    final Map<String, Object> videoStream = new HashMap<String, Object>();
                    videoStream.put("programID", programId);
                    videoStream.put("url", url);
                    switch (streamCodec.getCodec()) {
                    case AVC:
                        videoStream.put(PROPERTY_VIDEO_CODEC, "H264");
                        break;
                    case HEVC:
                        videoStream.put(PROPERTY_VIDEO_CODEC, "H265");
                        break;
                    default:
                        continue;
                    }
                    videoStream.put("width", quality.getWidth() != -1 ? quality.getWidth() : "");
                    videoStream.put("height", quality.getHeight() != -1 ? quality.getHeight() : "");
                    videoStream.put("audioLabel", media.getName());
                    final int bandwidth = Math.max(quality.getBandwidth(), quality.getAverageBandwidth());
                    if (bandwidth > 0) {
                        videoStream.put("bitrate", bandwidth);
                    }
                    if (url.contains("XQ+")) {
                        // this is NOT depending on resolution but a quality indicator
                        videoStream.put("quality", "XQ");
                    } else {
                        // TODO
                        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Unknown quality:" + url);
                    }
                    // TODO: no subtitles yet
                    String audioCode = null;
                    String audioShortLabel = null;
                    boolean enhances_speech_intelligibility = false;
                    for (String characteristic : media.getCharacteristics()) {
                        if (characteristic.startsWith("public.accessibility.enhances-speech-intelligibility")) {
                            enhances_speech_intelligibility = true;
                        } else if (characteristic.startsWith("tv.arte.audio.version.")) {
                            final String version = characteristic.substring("tv.arte.audio.version.".length());
                            final VersionType versionType = VersionType.parse(version);
                            switch (versionType) {
                            case UNKNOWN:
                                if (DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
                                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Unsupported:" + version);
                                }
                                break;
                            default:
                                audioCode = new Regex(version, "^([A-Z]+)").getMatch(0).toUpperCase(Locale.ROOT);
                                audioShortLabel = new Regex(version, "-([A-Z]+)").getMatch(0);
                                if (audioShortLabel != null) {
                                    audioShortLabel = audioShortLabel.toUpperCase(Locale.ROOT);
                                }
                                if (StringUtils.containsIgnoreCase(audioCode, "AUD") && audioShortLabel != null) {
                                    audioShortLabel = "AD (" + audioShortLabel.toLowerCase(Locale.ROOT) + ".)";
                                }
                                break;
                            }
                        }
                    }
                    if (audioCode == null) {
                        if (DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
                            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                        } else {
                            continue;
                        }
                    }
                    if (enhances_speech_intelligibility) {
                        audioCode = audioCode + "-CLR";
                    }
                    videoStream.put("audioCode", audioCode);
                    videoStream.put("audioShortLabel", audioShortLabel);
                    videoStream.put("hlsRef", quality);
                    videoStream.put("mediaRef", media);
                    videoStreams.add(videoStream);
                    for (HlsContainer.MEDIA subtitleMedia : quality.getMedia()) {
                        if (!HlsContainer.MEDIA.TYPE.SUBTITLES.equals(subtitleMedia._getType())) {
                            continue;
                        }
                        final boolean transcribesSpokenDialog = subtitleMedia.hasCharacteristics("public.accessibility.transcribes-spoken-dialog");
                        final boolean describesMusicAndSound = subtitleMedia.hasCharacteristics("public.accessibility.describes-music-and-sound");
                        final Map<String, Object> videoStreamWithSubtitle = new HashMap<String, Object>(videoStream);
                        final LANGUAGE lng = iso6391CodeToLanguageEnum(subtitleMedia.getLanguage());
                        String audioCodeWithSubtitle = audioCode;
                        String subtitleType = "STE";
                        if (transcribesSpokenDialog && describesMusicAndSound) {
                            subtitleType = "STM";
                        }
                        switch (lng) {
                        case ENGLISH:
                            audioCodeWithSubtitle += "-" + subtitleType + "[ANG]";
                            break;
                        case GERMAN:
                            audioCodeWithSubtitle += "-" + subtitleType + "[DEU]";
                            break;
                        case FRENCH:
                            audioCodeWithSubtitle += "-" + subtitleType + "[FRA]";
                            break;
                        case HUNGARIAN:
                            audioCodeWithSubtitle += "-" + subtitleType + "[HUN]";
                            break;
                        case ITALIAN:
                            audioCodeWithSubtitle += "-" + subtitleType + "[ITA]";
                            break;
                        case POLISH:
                            audioCodeWithSubtitle += "-" + subtitleType + "[POL]";
                            break;
                        case ROMANIAN:
                            audioCodeWithSubtitle += "-" + subtitleType + "[ROU]";
                            break;
                        case SPANISH:
                            audioCodeWithSubtitle += "-" + subtitleType + "[ESP]";
                            break;
                        case OTHER:
                            if (DebugMode.TRUE_IN_IDE_ELSE_FALSE) {
                                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                            } else {
                                continue;
                            }
                        }
                        videoStreamWithSubtitle.put("mediaRefSub", subtitleMedia);
                        videoStreamWithSubtitle.put("audioCode", audioCodeWithSubtitle);
                        videoStreams.add(videoStreamWithSubtitle);
                    }
                }
            }
        }
        if (videoStreams.size() == 0) {
            if (Boolean.TRUE.equals(DRM_checked)) {
                throw new DecrypterRetryException(RetryReason.UNSUPPORTED_DRM, title, "Some or all streams of this video are DRM protected and cannot be downloaded.");
            } else if (settingsFiltered) {
                throw new DecrypterRetryException(RetryReason.PLUGIN_SETTINGS);
            }
        }
        if (streams.size() == 0 && videoStreams.size() == 0) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        /* First put each language + audio version in separate lists. */
        final Map<String, List<Map<String, Object>>> languagePacks = new HashMap<String, List<Map<String, Object>>>();
        for (final Map<String, Object> videoStream : videoStreams) {
            final String audioCode = videoStream.get("audioCode").toString();
            List<Map<String, Object>> languagePack = languagePacks.get(audioCode);
            if (languagePack == null) {
                languagePack = new ArrayList<Map<String, Object>>();
                languagePacks.put(audioCode, languagePack);
            }
            languagePack.add(videoStream);
        }
        logger.info("Original version has audio language:" + originalVersionAudioLanguage);
        /* Build package name */
        final PackagenameSchemeType schemeType = cfg.getPackagenameSchemeType();
        final String customPackagenameScheme = cfg.getPackagenameScheme();
        String packageName;
        if (schemeType == PackagenameSchemeType.CUSTOM && !StringUtils.isEmpty(customPackagenameScheme)) {
            packageName = customPackagenameScheme;
        } else if (schemeType == PackagenameSchemeType.LEGACY) {
            packageName = "*date*_arte_*title_and_subtitle*";
        } else {
            /* PackagenameSchemeType.DEFAULT or fallback */
            packageName = "*title_and_subtitle*";
        }
        packageName = packageName.replace("*date*", dateFormatted);
        packageName = packageName.replace("*platform*", platform);
        packageName = packageName.replace("*video_id*", programId);
        packageName = packageName.replace("*title*", title);
        packageName = packageName.replace("*subtitle*", "");
        packageName = packageName.replace("*title_and_subtitle*", title);
        final FilePackage fp = FilePackage.getInstance();
        fp.setCleanupPackageName(false);
        fp.setName(packageName);
        if (!StringUtils.isEmpty(shortDescription)) {
            fp.setComment(shortDescription);
        }
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final QualitySelectionMode mode = cfg.getQualitySelectionMode();
        /* Crawl video streams */
        /* Collect list of user desired/allowed qualities */
        final List<Integer> selectedQualitiesHeight = getSelectedHTTPQualities();
        final String langFromURLStr = getUrlLanguage(contenturl);
        if (langFromURLStr == null) {
            /* Developer mistake */
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final LANGUAGE langFromURL = iso6391CodeToLanguageEnum(langFromURLStr);
        final List<LANGUAGE> selectedLanguages = new ArrayList<LANGUAGE>();
        if (cfg.getLanguageSelectionMode() == LanguageSelectionMode.ALL_SELECTED) {
            selectedLanguages.addAll(cfg.getCrawlLanguages());
            if (selectedLanguages.isEmpty()) {
                selectedLanguages.addAll(Arrays.asList(LANGUAGE.values()));
            }
        } else {
            /* Language by URL */
            selectedLanguages.add(langFromURL);
        }
        final Number durationSecondsO = (Number) vid.get("durationSeconds");
        final HashSet<LANGUAGE> existingLanguages = new HashSet<LANGUAGE>();
        /* Look ahead and collect existing languages */
        for (final List<Map<String, Object>> videoStreamsByLanguage : languagePacks.values()) {
            for (final Map<String, Object> videoStream : videoStreamsByLanguage) {
                final String audioCode = videoStream.get("audioCode").toString();
                final VersionInfo versionInfo = parseVersionInfo(audioCode, originalVersionAudioLanguage);
                existingLanguages.add(versionInfo.getAudioLanguage());
            }
        }
        final QualitySelectionFallbackMode qualitySelectionFallbackMode = cfg.getQualitySelectionFallbackMode();
        /*
         * Now filter by language, user selected qualities and so on. User can e.g. select multiple languages and best video quality of each
         * combined with subtitle preferences.
         */
        final ArrayList<DownloadLink> allResults = new ArrayList<DownloadLink>();
        final ArrayList<DownloadLink> allBestResults = new ArrayList<DownloadLink>();
        for (final List<Map<String, Object>> videoStreamsByLanguage : languagePacks.values()) {
            final ArrayList<DownloadLink> userSelected = new ArrayList<DownloadLink>();
            long bestFilesize = 0;
            DownloadLink best = null;
            long bestAllowedFilesize = 0;
            DownloadLink bestAllowed = null;
            long bestOfUserSelectedFilesize = 0;
            DownloadLink bestOfUserSelected = null;
            for (final Map<String, Object> videoStream : videoStreamsByLanguage) {
                final String streamURL = videoStream.get("url").toString();
                final String videoStreamId = (String) videoStream.get("videoStreamId");
                final int height = ((Number) videoStream.get("height")).intValue();
                int bitrate = -1;
                /* Extract bitrate from URL */
                final String bitrateFromURLStr = new Regex(streamURL, "MP4-(\\d+)").getMatch(0);
                if (bitrateFromURLStr != null) {
                    bitrate = Integer.parseInt(bitrateFromURLStr);
                }
                if (bitrate == -1 && videoStream.get("bitrate") != null) {
                    bitrate = ((Number) videoStream.get("bitrate")).intValue();
                }
                final String audioCode = videoStream.get("audioCode").toString(); // e.g. VF, VF-STA, VA, ...
                final String originalFilename;
                if (videoStream.get("filename") != null) {
                    originalFilename = videoStream.get("filename").toString();
                } else {
                    originalFilename = Plugin.getFileNameFromURL(new URL(streamURL));
                }
                final DownloadLink link = new DownloadLink(hosterplugin, hosterplugin.getHost(), streamURL, true);
                final HlsContainer hlsRef = (HlsContainer) videoStream.get("hlsRef");
                String titleAndSubtitle = null;
                if (hlsRef != null) {
                    final HlsContainer.MEDIA mediaRef = (HlsContainer.MEDIA) videoStream.get("mediaRef");
                    final HlsContainer.MEDIA mediaRefSub = (HlsContainer.MEDIA) videoStream.get("mediaRefSub");
                    hlsRef.setPropertiesOnDownloadLink(link, mediaRef, mediaRefSub);
                    if (mediaRefSub != null) {
                        titleAndSubtitle = title + "_" + mediaRefSub.getName();
                        link.setProperty(PROPERTY_SUBTITLE, mediaRefSub.getName());
                    }
                }
                link.setProperty(PROPERTY_TYPE, "video");
                /* Set properties which we later need for custom filenames. */
                link.setProperty(PROPERTY_VIDEO_ID, programId);
                link.setProperty(PROPERTY_TITLE, title);
                link.setProperty(PROPERTY_DATE, dateFormatted);
                link.setProperty(PROPERTY_WIDTH, videoStream.get("width"));
                link.setProperty(PROPERTY_HEIGHT, height);
                link.setProperty(PROPERTY_BITRATE, bitrate);
                final Object videoCodec = videoStream.get(PROPERTY_VIDEO_CODEC);
                if (videoCodec != null) {
                    link.setProperty(PROPERTY_VIDEO_CODEC, videoCodec);
                }
                link.setProperty(PROPERTY_AUDIO_CODE, audioCode);
                link.setProperty(PROPERTY_AUDIO_SHORT_LABEL, videoStream.get("audioShortLabel"));
                link.setProperty(PROPERTY_AUDIO_LABEL, videoStream.get("audioLabel"));
                link.setProperty(PROPERTY_PLATFORM, platform);
                link.setProperty(PROPERTY_ORIGINAL_FILENAME, originalFilename);
                final VersionInfo versionInfo = parseVersionInfo(audioCode, originalVersionAudioLanguage);
                if (versionInfo.getVersionType() == VersionType.ORIGINAL) {
                    link.setProperty(PROPERTY_ORIGINAL_AUDIO_LANGUAGE, originalVersionAudioLanguage);
                }
                if (titleAndSubtitle == null && versionInfo.hasAnySubtitle()) {
                    link.setProperty(PROPERTY_SUBTITLE, versionInfo.getSubtitleLanguage());
                    titleAndSubtitle = title + "_" + versionInfo.getSubtitleLanguage();
                }
                link.setProperty(PROPERTY_TITLE_AND_SUBTITLE, titleAndSubtitle);
                /* Do not modify those linkIDs to try to keep backward compatibility! remove the -[A-Z] to be same as old vpi */
                link.setContentUrl(contenturl);
                link.setProperty(DirectHTTP.PROPERTY_CUSTOM_HOST, getHost());
                link.setLinkID(getHost() + "://" + new Regex(programId, "(\\d+-\\d+)").getMatch(0) + "/" + versionInfo.toString() + "/" + (hlsRef != null ? "HLS_" + videoCodec.toString() : "http") + "_" + bitrate);
                /* Get filename according to users' settings. */
                final String filename = this.getAndSetFilename(link);
                /* Make sure that our directHTTP plugin will never change this filename. */
                link.setProperty(DirectHTTP.FIXNAME, filename);
                link.setAvailable(true);
                /* Calculate rough filesize by bitrate */
                if (durationSecondsO != null && bitrate != -1) {
                    if (hlsRef != null) {
                        // from HLS, bitrate
                        link.setDownloadSize(bitrate / 8 * durationSecondsO.longValue());
                    } else {
                        // from URL, without 1024 multiplier
                        link.setDownloadSize(bitrate / 8 * 1024 * durationSecondsO.longValue());
                    }
                }
                link._setFilePackage(fp);
                if (DebugMode.TRUE_IN_IDE_ELSE_FALSE && !StringUtils.isEmpty(videoStreamId)) {
                    link.setComment(videoStreamId.toString());
                }
                allResults.add(link);
                /* Try to find the best version regardless of user settings. */
                if (link.getView().getBytesTotal() > bestFilesize || best == null) {
                    best = link;
                    bestFilesize = link.getView().getBytesTotal();
                }
                /* Now go through all other skip conditions based on user settings except video resolution */
                /*
                 * Skip subtitled versions if not wished by user. This needs to happen before BEST selection otherwise subtitled versions
                 * would still be incorperated in BEST selection which would be wrong.
                 */
                if (videoStreamsByLanguage.size() > 1) {
                    /* Only even allow to skip items if there are more than two versions */
                    if (versionInfo.hasAnySubtitle()) {
                        if (AudioType.AUDIO_DESCRIPTION.equals(versionInfo.getAudioType()) && !cfg.isCrawlSubtitledBurnedInVersionsAudioDescription()) {
                            continue;
                        } else if (versionInfo.hasSubtitleFull() && !cfg.isCrawlSubtitledBurnedInVersionsFull()) {
                            continue;
                        } else if (versionInfo.hasSubtitlePartial() && !cfg.isCrawlSubtitledBurnedInVersionsPartial()) {
                            continue;
                        } else if (versionInfo.hasSubtitleForHearingImpaired() && !cfg.isCrawlSubtitledBurnedInVersionsHearingImpaired()) {
                            continue;
                        }
                    }
                    if (cfg.getLanguageSelectionMode() == LanguageSelectionMode.ALL_SELECTED) {
                        /* Allow only selected languages, skip the rest */
                        if (!selectedLanguages.contains(versionInfo.getAudioLanguage())) {
                            /* Skip unwanted languages */
                            logger.info("Skipping videoStreamId because of unselected language: " + versionInfo.getAudioLanguage() + " | videoStreamId: " + videoStreamId + " | URL: " + streamURL);
                            continue;
                        }
                    } else {
                        /* Allow only language by URL and original version, skip the rest */
                        if (existingLanguages.size() > 1 && versionInfo.getAudioLanguage() != langFromURL) {
                            /* Multiple languages available --> Allow "stupid" filtering by language / skip unwanted languages */
                            logger.info("Skipping videoStreamId because of unselected language: " + versionInfo.getAudioLanguage() + " | videoStreamId: " + videoStreamId + " | URL: " + streamURL);
                            continue;
                        } else if (versionInfo.getAudioLanguage() != langFromURL && !versionInfo.isOriginalVersion()) {
                            /* Skip unwanted languages */
                            logger.info("Skipping videoStreamId: " + videoStreamId + " | URL: " + streamURL);
                            continue;
                        }
                    }
                }
                /* Collect best quality (regardless of user preferred video resolution config) */
                if (link.getView().getBytesTotal() > bestAllowedFilesize || bestAllowed == null) {
                    bestAllowed = link;
                    bestAllowedFilesize = link.getView().getBytesTotal();
                }
                /* Check if user wants this video resolution. */
                final int heightForQualitySelection = getHeightForQualitySelection(height);
                if (selectedQualitiesHeight.contains(heightForQualitySelection) || (!knownQualitiesHeight.contains(heightForQualitySelection) && cfg.isCrawlUnknownHTTPVideoQualities())) {
                    userSelected.add(link);
                    if (link.getView().getBytesTotal() > bestOfUserSelectedFilesize || bestOfUserSelected == null) {
                        bestOfUserSelected = link;
                        bestOfUserSelectedFilesize = link.getView().getBytesTotal();
                    }
                }
            }
            /* Collect current best result as we might need this for fallback later. */
            allBestResults.add(best);
            /* Decide what to add based on users' settings. */
            final ArrayList<DownloadLink> finalSelection = new ArrayList<DownloadLink>();
            if (mode == QualitySelectionMode.BEST) {
                if (bestAllowed != null) {
                    finalSelection.add(bestAllowed);
                } else {
                    logger.info("Failed to find bestAllowed -> User might have bad plugin settings");
                }
            } else if (mode == QualitySelectionMode.BEST_OF_SELECTED) {
                /*
                 * Can be null if user has bad settings e.g. deselected all qualities or only selected qualities which are not available for
                 * currently processed video.
                 */
                if (bestOfUserSelected != null) {
                    finalSelection.add(bestOfUserSelected);
                } else {
                    logger.info("Failed to find bestOfUserSelected -> User might have bad plugin settings");
                }
            } else {
                // ALL_SELECTED
                finalSelection.addAll(userSelected);
            }
            ret.addAll(finalSelection);
        }
        if (ret.isEmpty()) {
            /* No results based on user selection --> Fallback */
            logger.info("Found no results based on user selection --> Using fallback");
            if (qualitySelectionFallbackMode == QualitySelectionFallbackMode.BEST && !allBestResults.isEmpty()) {
                ret.addAll(allBestResults);
            } else if (qualitySelectionFallbackMode == QualitySelectionFallbackMode.ALL) {
                ret.addAll(allResults);
            } else if (qualitySelectionFallbackMode == QualitySelectionFallbackMode.NONE) {
                // Return nothing
            } else {
                // Developer mistake
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
        }
        logger.info("Adding video results " + ret.size() + "/" + allResults.size());
        /* Crawl thumbnail if wished by user */
        if (cfg.isCrawlThumbnail()) {
            final Map<String, Object> mainImage = (Map<String, Object>) vid.get("mainImage");
            final String imageCaption = (String) mainImage.get("caption");
            final DownloadLink thumbnail = new DownloadLink(hosterplugin, hosterplugin.getHost(), mainImage.get("url").toString(), true);
            thumbnail.setProperty(PROPERTY_TYPE, "thumbnail");
            thumbnail.setContentUrl(contenturl);
            thumbnail.setProperty(DirectHTTP.PROPERTY_CUSTOM_HOST, getHost());
            final String extension = mainImage.get("extension").toString();
            final ThumbnailFilenameMode thumbnailFilenameMode = cfg.getThumbnailFilenameMode();
            if (ret.size() == 1 && thumbnailFilenameMode == ThumbnailFilenameMode.AUTO) {
                /* Only one video result --> Use same filename as that result for thumbnail. */
                final String filenameOfTheOnlyAddedVideo = ret.get(0).getFinalFileName();
                thumbnail.setFinalFileName(filenameOfTheOnlyAddedVideo.substring(0, filenameOfTheOnlyAddedVideo.lastIndexOf(".")) + "." + extension);
            } else {
                final FilenameSchemeType filenameSchemeType = cfg.getFilenameSchemeTypeV2();
                if (filenameSchemeType == FilenameSchemeType.ORIGINAL) {
                    thumbnail.setFinalFileName(mainImage.get("name").toString());
                } else {
                    thumbnail.setFinalFileName(packageName + "." + extension);
                }
                if (!StringUtils.isEmpty(imageCaption)) {
                    thumbnail.setComment(imageCaption);
                }
            }
            thumbnail.setAvailable(true);
            thumbnail._setFilePackage(fp);
            ret.add(thumbnail);
            distribute(thumbnail);
        }
        if (ret.isEmpty()) {
            /* This should never happen! */
            logger.warning("Failed to find any results");
        } else {
            for (final DownloadLink result : ret) {
                distribute(result);
            }
        }
        if (drmNotificationDisplayed) {
            /* Add dummy link so that the user gets feedback in the linkgrabber about the skipped DRM protected streams. */
            final DownloadLink drmRetryLink = createLinkCrawlerRetry(getCurrentLink(), new DecrypterRetryException(RetryReason.UNSUPPORTED_DRM, title, "Some or all streams of this video are DRM protected and cannot be downloaded."));
            if (drmRetryLink != null) {
                drmRetryLink._setFilePackage(fp);
                ret.add(drmRetryLink);
                distribute(drmRetryLink);
            }
        }
        return ret;
    }

    private String getAndSetFilename(final DownloadLink link) {
        String filename;
        final ArteMediathekConfig cfg = get(this.getConfigInterface());
        final FilenameSchemeType schemeType = cfg.getFilenameSchemeTypeV2();
        String customFilenameScheme = cfg.getFilenameScheme();
        if (schemeType == FilenameSchemeType.CUSTOM && !StringUtils.isEmpty(customFilenameScheme)) {
            /* User customized filename scheme */
            /* Legacy compatibility for old arte config/crawler version 46182 */
            customFilenameScheme = customFilenameScheme.replace("*vpi*__*language*", "*vpi*_*language*"); // fix old mistake: one
            // underscore too much
            customFilenameScheme = customFilenameScheme.replace("*vpi*", "*video_id*"); // update changed tag name
            customFilenameScheme = customFilenameScheme.replace("*title*", "*title_and_subtitle*"); // update changed tag name
            filename = customFilenameScheme;
        } else if (schemeType == FilenameSchemeType.ORIGINAL) {
            filename = "*original_filename*";
        } else if (schemeType == FilenameSchemeType.LEGACY) {
            filename = "*date*_arte_*title_and_subtitle*_*video_id*_*language*_*shortlanguage*_*resolution*_*bitrate**ext*";
        } else {
            /* FilenameSchemeType.DEFAULT and fallback */
            filename = "*date*_*platform*_*title_and_subtitle*_*video_id*_*language*_*shortlanguage*_*resolution*_*bitrate**ext*";
        }
        final String width = link.getStringProperty(PROPERTY_WIDTH);
        final String height = link.getStringProperty(PROPERTY_HEIGHT);
        filename = filename.replace("*video_id*", link.getStringProperty(PROPERTY_VIDEO_ID));
        filename = filename.replace("*platform*", link.getStringProperty(PROPERTY_PLATFORM));
        filename = filename.replace("*date*", link.getStringProperty(PROPERTY_DATE));
        final String shortLanguage = link.getStringProperty(PROPERTY_ORIGINAL_AUDIO_LANGUAGE, link.getStringProperty(PROPERTY_AUDIO_SHORT_LABEL, ""));
        filename = filename.replace("*shortlanguage*", shortLanguage);
        filename = filename.replace("*language*", link.getStringProperty(PROPERTY_AUDIO_LABEL));
        filename = filename.replace("*width*", width);
        filename = filename.replace("*height*", height);
        filename = filename.replace("*resolution*", width + "x" + height);
        final Object bitRate = link.getProperty(PROPERTY_BITRATE);
        if (bitRate instanceof Number) {
            if (link.hasCompressedProperty(HlsContainerStorable.DOWNLOADLINK_PROPERTY)) {
                filename = filename.replace("*bitrate*", String.valueOf(((Number) bitRate).intValue() / 1024));
            } else {
                filename = filename.replace("*bitrate*", bitRate.toString());
            }
        } else {
            filename = filename.replace("*bitrate*", "");
        }
        filename = filename.replace("*video_codec*", link.getStringProperty(PROPERTY_VIDEO_CODEC, ""));
        filename = filename.replace("*stream_type*", link.hasCompressedProperty(HlsContainerStorable.DOWNLOADLINK_PROPERTY) ? "HLS" : "MP4");
        filename = filename.replace("*original_filename*", link.getStringProperty(PROPERTY_ORIGINAL_FILENAME));
        filename = filename.replace("*ext*", ".mp4");
        filename = filename.replace("*title*", link.getStringProperty(PROPERTY_TITLE));
        filename = filename.replace("*subtitle*", link.getStringProperty(PROPERTY_SUBTITLE, ""));
        filename = filename.replace("*title_and_subtitle*", link.getStringProperty(PROPERTY_TITLE_AND_SUBTITLE, link.getStringProperty(PROPERTY_TITLE)));
        link.setFinalFileName(filename);
        return filename;
    }

    private final List<Integer> knownQualitiesHeight = Arrays.asList(new Integer[] { 1080, 720, 480, 360, 240 });

    private List<Integer> getSelectedHTTPQualities() {
        final ArteMediathekConfig cfg = get(this.getConfigInterface());
        final List<Integer> selectedQualitiesHeight = new ArrayList<Integer>();
        if (cfg.isCrawlHTTP1080p()) {
            selectedQualitiesHeight.add(knownQualitiesHeight.get(0));
        }
        if (cfg.isCrawlHTTP720p()) {
            selectedQualitiesHeight.add(knownQualitiesHeight.get(1));
        }
        if (cfg.isCrawlHTTP480p()) {
            selectedQualitiesHeight.add(knownQualitiesHeight.get(2));
        }
        if (cfg.isCrawlHTTP360p()) {
            selectedQualitiesHeight.add(knownQualitiesHeight.get(3));
        }
        if (cfg.isCrawlHTTP240p()) {
            selectedQualitiesHeight.add(knownQualitiesHeight.get(4));
        }
        return selectedQualitiesHeight;
    }

    /*
     * Height of ARTE videos may vary but we only got a fixed quality selection for our users e.g. they can have 364x216 -> We'd consider
     * this to be 240p for quality selection handling.
     */
    int getHeightForQualitySelection(final int height) {
        if (height > 180 && height <= 300) {
            return 240;
        } else if (height > 300 && height <= 400) {
            return 360;
        } else if (height > 400 && height <= 600) {
            return 480;
        } else if (height > 600 && height <= 900) {
            return 720;
        } else if (height > 900 && height <= 1200) {
            return 1080;
        } else {
            /* No fitting pre given height --> Return input */
            return height;
        }
    }

    private static LANGUAGE iso6391CodeToLanguageEnum(final String iso6391Code) {
        return LANGUAGE.iso6391CodeToLanguage(iso6391Code);
    }

    private static LANGUAGE parseAudioLanguage(final String apiosCode) {
        final String euLanguage = new Regex(apiosCode, "^(VOEU\\[[A-Z]+\\])").getMatch(0);
        if (euLanguage != null) {
            // uses same identifier
            return parseSubtitleLanguage(euLanguage);
        }
        final String languageChar = new Regex(apiosCode, "^VO?([A-Z])").getMatch(0);
        if (languageChar != null && !apiosCode.equals("VO")) {
            if ("F".equals(languageChar)) {
                return LANGUAGE.FRENCH;
            } else if ("A".equals(languageChar)) {
                return LANGUAGE.GERMAN;
            } else {
                /**
                 * .g. VOEU -> Original version which usually comes with foreign subtitle -> It's okay to return LANGUAGE.OTHER for such
                 * items!
                 */
                return LANGUAGE.OTHER;
            }
        }
        return LANGUAGE.OTHER;
    }

    private static LANGUAGE parseSubtitleLanguage(final String apiosCode) {
        final String subtitleLanguage = new Regex(apiosCode, "-STM?(A|F)").getMatch(0);
        if (subtitleLanguage != null) {
            if ("F".equals(subtitleLanguage)) {
                return LANGUAGE.FRENCH;
            } else if ("A".equals(subtitleLanguage)) {
                return LANGUAGE.GERMAN;
            } else {
                return LANGUAGE.OTHER;
            }
        } else if (apiosCode.endsWith("[DEU]") || apiosCode.endsWith("[GER]")) {
            return LANGUAGE.GERMAN;
        } else if (apiosCode.endsWith("[FRA]") || apiosCode.endsWith("[FRE]")) {
            return LANGUAGE.FRENCH;
        } else if (apiosCode.endsWith("[ANG]") || apiosCode.endsWith("[ENG]")) {
            return LANGUAGE.ENGLISH;
        } else if (apiosCode.endsWith("[ESP]") || apiosCode.endsWith("[SPA]")) {
            return LANGUAGE.SPANISH;
        } else if (apiosCode.endsWith("[ITA]")) {
            return LANGUAGE.ITALIAN;
        } else if (apiosCode.endsWith("[POL]")) {
            return LANGUAGE.POLISH;
        } else if (apiosCode.endsWith("[ROU]")) {
            return LANGUAGE.ROMANIAN;
        } else if (apiosCode.endsWith("[HUN]")) {
            return LANGUAGE.HUNGARIAN;
        } else {
            return LANGUAGE.OTHER;
        }
    }

    private static enum AudioType {
        NORMAL,
        CLEAR,
        AUDIO_DESCRIPTION;

        private static AudioType parse(final String apiosCode) {
            if (apiosCode.matches(".*?AUD.*?")) {
                return AUDIO_DESCRIPTION;
            } else if (apiosCode.matches(".*?CLR.*?")) {
                return CLEAR;
            } else {
                return AudioType.NORMAL;
            }
        }
    }

    private static enum SubtitleType {
        NONE,
        FULL,
        PARTIAL,
        HEARING_IMPAIRED;

        private static SubtitleType parse(final String apiosCode) {
            if (apiosCode.matches(".*-ST(A|F)")) {
                /* with partial subtitles in German | French */
                return PARTIAL;
            } else if (apiosCode.matches(".*-STM(A|F)?.*?")) {
                /* with German | French subtitles for the deaf and hard-of-hearing */
                return HEARING_IMPAIRED;
            } else if (apiosCode.matches(".*-STE?.*?")) {
                /* Normal subtitles */
                return FULL;
            } else {
                /* No subtitles */
                return NONE;
            }
        }
    }

    private static enum VersionType {
        ORIGINAL,
        ORIGINAL_EUROPEAN,
        ORIGINAL_FRANCAIS,
        ORIGINAL_GERMAN,
        NON_ORIGINAL_FRANCAIS,
        NON_ORIGINAL_GERMAN,
        FOREIGN,
        UNKNOWN;

        private static VersionType parse(final String apiosCode) {
            if (StringUtils.equalsIgnoreCase(apiosCode, "VO")) {
                // Original version neither in French nor German, without subtitles
                return ORIGINAL;
            } else if (StringUtils.startsWithCaseInsensitive(apiosCode, "VO-")) {
                // Original version neither in French nor German, with subtitles
                return ORIGINAL;
            }
            if (StringUtils.equalsIgnoreCase(apiosCode, "VOEU")) {
                // Original european version
                return ORIGINAL_EUROPEAN;
            } else if (StringUtils.startsWithCaseInsensitive(apiosCode, "VOEU-")) {
                // Original european version, with subtitles
                return ORIGINAL_EUROPEAN;
            }
            if (StringUtils.equalsIgnoreCase(apiosCode, "VOF")) {
                // Original version in French, without subtitles.
                return ORIGINAL_FRANCAIS;
            } else if (StringUtils.startsWithCaseInsensitive(apiosCode, "VOF-")) {
                // Original version in French, with subtitles.
                return ORIGINAL_FRANCAIS;
            }
            if (StringUtils.equalsIgnoreCase(apiosCode, "VOA")) {
                // Original version in German, without subtitles
                return ORIGINAL_GERMAN;
            } else if (StringUtils.startsWithCaseInsensitive(apiosCode, "VOA-")) {
                // Original version in German, with subtitles
                return ORIGINAL_GERMAN;
            }
            if (StringUtils.equalsIgnoreCase(apiosCode, "VF")) {
                // Non-original French version (Post-Synchro and/or Voice Over), without subtitles
                return NON_ORIGINAL_FRANCAIS;
            } else if (StringUtils.startsWithCaseInsensitive(apiosCode, "VF-")) {
                // Non-original French version (Post-Synchro and/or Voice Over), with subtitles
                return NON_ORIGINAL_FRANCAIS;
            }
            if (StringUtils.equalsIgnoreCase(apiosCode, "VFAUD")) {
                // French version, with audio description
                return NON_ORIGINAL_FRANCAIS;
            } else if (StringUtils.startsWithCaseInsensitive(apiosCode, "VFAUD-")) {
                // French version, with audio description, with subtitles
                return NON_ORIGINAL_FRANCAIS;
            }
            if (StringUtils.equalsIgnoreCase(apiosCode, "VA")) {
                // Non-original German version (Post-Synchro and/or Voice Over),without subtitles
                return NON_ORIGINAL_GERMAN;
            } else if (StringUtils.startsWithCaseInsensitive(apiosCode, "VA-")) {
                // Non-original German version (Post-Synchro and/or Voice Over),with subtitles
                return NON_ORIGINAL_GERMAN;
            }
            if (StringUtils.equalsIgnoreCase(apiosCode, "VAAUD")) {
                // German version, with audio description
                return NON_ORIGINAL_GERMAN;
            } else if (StringUtils.startsWithCaseInsensitive(apiosCode, "VAAUD-")) {
                // German version, with audio description, with subtitles
                return NON_ORIGINAL_GERMAN;
            } else if (StringUtils.equalsIgnoreCase(apiosCode, "VE")) {
                // Foreign version, dubbed in a third language, neither in French nor German, without subtitles
                return FOREIGN;
            } else if (StringUtils.startsWithCaseInsensitive(apiosCode, "VE-")) {
                // Foreign version, dubbed in a third language, neither in French nor German, with subtitles
                return FOREIGN;
            }
            return UNKNOWN;
        }
    }

    public static interface VersionInfo {
        VersionType getVersionType();

        LANGUAGE getAudioLanguage();

        LANGUAGE getAudioLanguageByVersionType();

        LANGUAGE getSubtitleLanguage();

        SubtitleType getSubtitleType();

        AudioType getAudioType();

        boolean hasAnySubtitle();

        boolean hasSubtitleFull();

        boolean hasSubtitlePartial();

        boolean hasSubtitleForHearingImpaired();

        boolean isOriginalVersion();
    }

    public static VersionInfo parseVersionInfo(final String apiosCode, final String originalVersionAudioLanguage) {
        final SubtitleType subtitleType = SubtitleType.parse(apiosCode);
        final LANGUAGE audioLanguage = parseAudioLanguage(apiosCode);
        final AudioType audioType = AudioType.parse(apiosCode);
        final LANGUAGE subtitleLanguage = parseSubtitleLanguage(apiosCode);
        final VersionType versionType = VersionType.parse(apiosCode);
        final LANGUAGE originalAudioLanguageFromapiosCode;
        if (versionType == VersionType.ORIGINAL_FRANCAIS) {
            originalAudioLanguageFromapiosCode = LANGUAGE.FRENCH;
        } else if (versionType == VersionType.ORIGINAL_GERMAN) {
            originalAudioLanguageFromapiosCode = LANGUAGE.GERMAN;
        } else {
            originalAudioLanguageFromapiosCode = null;
        }
        final LANGUAGE originalAudioLanguage = originalVersionAudioLanguage != null ? iso6391CodeToLanguageEnum(originalVersionAudioLanguage) : originalAudioLanguageFromapiosCode;
        return new VersionInfo() {
            @Override
            public SubtitleType getSubtitleType() {
                return subtitleType;
            }

            @Override
            public LANGUAGE getSubtitleLanguage() {
                return subtitleLanguage;
            }

            @Override
            public LANGUAGE getAudioLanguage() {
                if (audioLanguage == LANGUAGE.OTHER) {
                    /* Try to determine language by VersionType */
                    return getAudioLanguageByVersionType();
                } else {
                    return audioLanguage;
                }
            }

            @Override
            public LANGUAGE getAudioLanguageByVersionType() {
                if (versionType == VersionType.ORIGINAL_FRANCAIS) {
                    return LANGUAGE.FRENCH;
                } else if (versionType == VersionType.NON_ORIGINAL_FRANCAIS) {
                    return LANGUAGE.FRENCH;
                } else if (versionType == VersionType.ORIGINAL_GERMAN) {
                    return LANGUAGE.GERMAN;
                } else if (versionType == VersionType.NON_ORIGINAL_GERMAN) {
                    return LANGUAGE.GERMAN;
                } else if (versionType == VersionType.ORIGINAL && originalAudioLanguage != null) {
                    return originalAudioLanguage;
                } else {
                    return LANGUAGE.OTHER;
                }
            }

            @Override
            public VersionType getVersionType() {
                return versionType;
            }

            @Override
            public String toString() {
                final StringBuilder sb = new StringBuilder();
                sb.append(getVersionType());
                sb.append("_");
                sb.append(getAudioLanguage());
                switch (getAudioType()) {
                case AUDIO_DESCRIPTION:
                    sb.append("_AUD");
                    break;
                case CLEAR:
                    sb.append("_CLR");
                    break;
                default:
                    break;
                }
                if (hasAnySubtitle()) {
                    sb.append("_");
                    sb.append(getSubtitleType());
                    sb.append("_");
                    sb.append(getSubtitleLanguage());
                }
                return sb.toString();
            }

            @Override
            public boolean hasAnySubtitle() {
                if (SubtitleType.NONE.equals(getSubtitleType())) {
                    return false;
                } else {
                    return true;
                }
            }

            @Override
            public boolean hasSubtitleFull() {
                if (SubtitleType.FULL.equals(getSubtitleType())) {
                    return true;
                } else {
                    return false;
                }
            }

            @Override
            public boolean hasSubtitlePartial() {
                if (SubtitleType.PARTIAL.equals(getSubtitleType())) {
                    return true;
                } else {
                    return false;
                }
            }

            @Override
            public boolean hasSubtitleForHearingImpaired() {
                if (SubtitleType.HEARING_IMPAIRED.equals(getSubtitleType())) {
                    return true;
                } else {
                    return false;
                }
            }

            @Override
            public boolean isOriginalVersion() {
                if (versionType == null) {
                    return false;
                }
                switch (versionType) {
                case ORIGINAL:
                case ORIGINAL_EUROPEAN:
                case ORIGINAL_FRANCAIS:
                case ORIGINAL_GERMAN:
                    return true;
                default:
                    return false;
                }
            }

            @Override
            public AudioType getAudioType() {
                return audioType;
            }
        };
    }

    @Override
    public boolean hasCaptcha(final CryptedLink link, final Account acc) {
        return false;
    }

    @Override
    public Class<? extends ArteMediathekConfig> getConfigInterface() {
        return ArteMediathekConfig.class;
    }
}
