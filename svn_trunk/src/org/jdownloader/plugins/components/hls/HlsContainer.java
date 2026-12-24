package org.jdownloader.plugins.components.hls;

import java.io.IOException;
import java.net.URL;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

import org.appwork.exceptions.WTFException;
import org.appwork.utils.DebugMode;
import org.appwork.utils.Regex;
import org.appwork.utils.StringUtils;
import org.jdownloader.downloader.hls.M3U8Playlist;
import org.jdownloader.plugins.components.hls.HlsContainer.MEDIA.TYPE;

import jd.http.Browser;
import jd.plugins.DownloadLink;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.hoster.GenericM3u8;

public class HlsContainer {
    private final static int VERSION = 2;

    public static interface MEDIAInterface {
        public TYPE _getType();

        public URL _getAbsoluteURL() throws IOException;

        public String getGroupID();

        public String getLanguage();

        public String getName();

        public String getUri();

        public boolean hasCharacteristics(final String lookup);

        List<String> getCharacteristics();

        public int _getVersion();

        public boolean _isEmbedded();
    }

    public static class MEDIA implements MEDIAInterface {
        public static enum TYPE {
            VIDEO,
            AUDIO,
            SUBTITLES,
            CLOSEDCAPTIONS;

            public static TYPE parse(final String type) {
                if ("VIDEO".equals(type)) {
                    return TYPE.VIDEO;
                } else if ("AUDIO".equals(type)) {
                    return TYPE.AUDIO;
                } else if ("SUBTITLES".equals(type)) {
                    return TYPE.SUBTITLES;
                } else if ("CLOSED-CAPTIONS".equals(type)) {
                    return TYPE.CLOSEDCAPTIONS;
                } else {
                    return null;
                }
            }
        }

        protected final TYPE type;

        public TYPE _getType() {
            return type;
        }

        public String getGroupID() {
            return groupID;
        }

        public String getLanguage() {
            return language;
        }

        public String getName() {
            return name;
        }

        public Boolean getAutoSelect() {
            return autoSelect;
        }

        public Boolean getDefaultSelect() {
            return defaultSelect;
        }

        public Boolean getForced() {
            return forced;
        }

        public String getUri() {
            return uri;
        }

        protected final String       groupID;
        protected final String       language;
        protected final String       name;
        protected final Boolean      autoSelect;
        protected final Boolean      defaultSelect;
        protected final Boolean      forced;
        protected final String       uri;
        protected final List<String> characteristics;
        protected URL                absoluteURL = null;

        public URL _getAbsoluteURL() {
            return absoluteURL;
        }

        public void setAbsoluteURL(URL absoluteURL) {
            this.absoluteURL = absoluteURL;
        }

        public List<M3U8Playlist> loadM3U8(final Browser br) throws IOException {
            if (_isEmbedded()) {
                return null;
            }
            final URL url = _getAbsoluteURL();
            if (url == null) {
                // no url does mean the media is embedded into main stream
                return null;
            }
            return M3U8Playlist.loadM3U8(url.toExternalForm(), br);
        }

        public boolean _isEmbedded() {
            return getUri() == null;
        }

        public boolean hasCharacteristics(final String lookup) {
            return lookup != null && characteristics != null && characteristics.contains(lookup);
        }

        public MEDIA(TYPE type, String groupID, String language, String name, String characteristics, Boolean autoSelect, Boolean defaultSelect, Boolean forced, String uri) {
            super();
            this.type = type;
            this.groupID = groupID;
            this.language = language;
            this.name = name;
            this.autoSelect = autoSelect;
            this.defaultSelect = defaultSelect;
            this.forced = forced;
            this.uri = uri;
            this.characteristics = parseCharacteristics(characteristics);
        }

        protected List<String> parseCharacteristics(final String characteristics) {
            if (characteristics == null) {
                return null;
            }
            final String characteristicElem[] = characteristics.split(",");
            return Arrays.asList(characteristicElem);
        }

        public List<String> getCharacteristics() {
            return characteristics;
        }

        public String buildExtXMediaLine() {
            final StringBuilder sb = new StringBuilder();
            sb.append("#EXT-X-MEDIA:");
            switch (_getType()) {
            case AUDIO:
            case VIDEO:
            case SUBTITLES:
                sb.append("TYPE=").append(_getType().name());
                break;
            case CLOSEDCAPTIONS:
                sb.append("TYPE=CLOSED-CAPTIONS");
                break;
            default:
                sb.append("TYPE=FIXME:" + _getType().name());
                break;
            }
            sb.append(",GROUP-ID=\"").append(getGroupID()).append("\"");
            final String language = getLanguage();
            if (language != null) {
                sb.append(",LANGUAGE=\"").append(language).append("\"");
            }
            final String name = getName();
            if (name != null) {
                sb.append(",NAME=\"").append(name).append("\"");
            }
            sb.append(",AUTOSELECT=").append(Boolean.TRUE.equals(getAutoSelect()) ? "YES" : "NO");
            sb.append(",DEFAULT=").append(Boolean.TRUE.equals(getDefaultSelect()) ? "YES" : "NO");
            final List<String> characteristics = getCharacteristics();
            if (characteristics != null) {
                sb.append(",CHARACTERISTICS=\"").append(StringUtils.join(characteristics, ",")).append("\"");
            }
            final Boolean forced = getForced();
            if (forced != null) {
                sb.append(",FORCED=").append(Boolean.TRUE.equals(forced) ? "YES" : "NO");
            }
            final String uri = getUri();
            if (uri != null) {
                sb.append(",URI=\"").append(uri).append("\"");
            }
            return sb.toString();
        }

        @Override
        public String toString() {
            return buildExtXMediaLine();
        }

        @Override
        public int _getVersion() {
            return VERSION;
        }
    }

    public static List<HlsContainer> findBestVideosByBandwidth(final List<HlsContainer> media) {
        if (media == null || media.size() == 0) {
            return media;
        }
        final Map<String, List<HlsContainer>> hlsContainer = new HashMap<String, List<HlsContainer>>();
        List<HlsContainer> ret = null;
        Long bandwidth_highest = null;
        for (HlsContainer item : media) {
            final String id = item.buildExtXStreamInfLine();
            List<HlsContainer> list = hlsContainer.get(id);
            if (list == null) {
                list = new ArrayList<HlsContainer>();
                hlsContainer.put(id, list);
            }
            list.add(item);
            long bandwidth_temp = item.getBandwidth();
            if (bandwidth_temp == -1) {
                bandwidth_temp = item.getAverageBandwidth();
            }
            if (bandwidth_highest == null || bandwidth_temp > bandwidth_highest) {
                bandwidth_highest = bandwidth_temp;
                ret = list;
            }
        }
        return ret;
    }

    public static List<HlsContainer> collapseVideosByBandwidth(final List<HlsContainer> media) {
        if (media == null || media.size() == 0) {
            return media;
        }
        final List<HlsContainer> ret = new ArrayList<HlsContainer>();
        final Map<String, HlsContainer> map = new LinkedHashMap<String, HlsContainer>();
        for (HlsContainer item : media) {
            final String codecs = String.valueOf(item.getStreamCodecs());
            if (StringUtils.contains(codecs, "UNKNOWN")) {
                ret.add(item);
                continue;
            }
            final String itemID = item.getProgramID() + "_" + item.getResolution() + "_" + item.getFramerate() + "_" + codecs + "_" + item.getAudioGroupID() + "_" + item.getSubtitlesGroupID() + "_" + item.getClosedCaptionsGroupID();
            final HlsContainer existing = map.get(itemID);
            if (existing == null) {
                map.put(itemID, item);
            } else if (item.getBandwidth() > 0 && existing.getBandwidth() > 0 && item.getBandwidth() > existing.getBandwidth()) {
                map.put(itemID, item);
            } else if (item.getAverageBandwidth() > 0 && existing.getAverageBandwidth() > 0 && item.getAverageBandwidth() > existing.getAverageBandwidth()) {
                map.put(itemID, item);
            }
        }
        ret.addAll(map.values());
        Collections.sort(ret, new Comparator<HlsContainer>() {
            @Override
            public int compare(HlsContainer o1, HlsContainer o2) {
                return Integer.compare(o2.getHeight(), o1.getHeight());
            }
        });
        return ret;
    }

    public Map<String, List<MEDIA>> splitMediaByLanguage() {
        final Map<String, List<MEDIA>> ret = new LinkedHashMap<String, List<MEDIA>>();
        ret.put(null, new ArrayList<MEDIA>());
        final List<MEDIA> media = getMedia();
        if (media == null) {
            return ret;
        }
        for (final MEDIA mediaEntry : media) {
            final String language = mediaEntry.getLanguage();
            List<MEDIA> list = ret.get(language);
            if (list == null) {
                list = new ArrayList<HlsContainer.MEDIA>();
                ret.put(language, list);
            }
            list.add(mediaEntry);
        }
        return ret;
    }

    public static HlsContainer findBestTargetHeight(final List<HlsContainer> container, final int targetHeight) {
        if (container == null || container.size() == 0) {
            return null;
        }
        // Find next best quality >= targetHeight
        HlsContainer best = null;
        for (HlsContainer next : container) {
            if (next.getHeight() >= targetHeight) {
                if (best == null) {
                    // first quality >= tartgetHeight
                    best = next;
                } else if (Math.abs(next.getHeight() - targetHeight) < Math.abs(best.getHeight() - targetHeight)) {
                    // next has smaller distance to targetHeight than best
                    best = next;
                } else if (Math.abs(next.getHeight() - targetHeight) == Math.abs(best.getHeight() - targetHeight)) {
                    // next has same distance to targetHeight as best, now choose best bandwidth;
                    if (next.getBandwidth() > best.getBandwidth()) {
                        best = next;
                    } else if (next.getAverageBandwidth() > best.getAverageBandwidth()) {
                        best = next;
                    }
                }
            }
        }
        if (best != null) {
            return best;
        }
        // If no higher quality found, return the highest available (should be <targetHeight)
        /*
         * Possible bug: this returns the entry with the highest bandwidth, which is not necessarily the one with the highest resolution.
         */
        return HlsContainer.findBestVideoByBandwidth(container);
    }

    public static HlsContainer findBestVideoByBandwidth(final List<HlsContainer> media) {
        final List<HlsContainer> ret = findBestVideosByBandwidth(media);
        if (ret != null && ret.size() > 0) {
            return ret.get(0);
        } else {
            return null;
        }
    }

    public static HlsContainer find(final Browser br, final List<HlsContainer> hlsContainer, DownloadLink link) throws IOException, PluginException {
        final HlsContainerStorable searchFor = HlsContainerStorable.restoreFrom(link);
        if (searchFor == null) {
            return null;
        }
        return find(hlsContainer, searchFor);
    }

    protected int getVersion() {
        return VERSION;
    }

    public static HlsContainer find(final List<HlsContainer> hlsContainer, final HlsContainerStorable searchFor) throws IOException, PluginException {
        final List<HlsContainer> search = new ArrayList<HlsContainer>(hlsContainer);
        final Iterator<HlsContainer> it = search.iterator();
        nextContainer: while (it.hasNext()) {
            final HlsContainer next = it.next();
            final int programID = searchFor.getProgramID();
            if (programID != -1 && next.getProgramID() != programID) {
                /* different program ID */
                it.remove();
                continue nextContainer;
            }
            final int width = searchFor.getWidth();
            if (width != -1 && next.getWidth() != width) {
                /* different width */
                it.remove();
                continue nextContainer;
            }
            final int height = searchFor.getHeight();
            if (height != -1 && next.getHeight() != height) {
                /* different height */
                it.remove();
                continue nextContainer;
            }
            final int frameRate = searchFor.getFramerate();
            if (frameRate != -1 && next.getFramerate() != frameRate) {
                /* different framerate */
                it.remove();
                continue nextContainer;
            }
            final String codecs = searchFor.getCodecs();
            if (codecs != null && !StringUtils.equals(next.getCodecs(), codecs)) {
                /* different codecs */
                it.remove();
                continue nextContainer;
            }
            {
                for (TYPE type : MEDIA.TYPE.values()) {
                    final String groupID = searchFor._getGroupID(type);
                    if (groupID == null) {
                        continue;
                    }
                    if (!StringUtils.equals(groupID, next.getGroupID(type))) {
                        /* different group ID for media type */
                        it.remove();
                        continue nextContainer;
                    }
                    final List<HlsContainerMediaStorable> storableMedias = searchFor.getMedia(type, groupID);
                    final List<MEDIA> availableMedias = next.getMedia(type, groupID);
                    if (availableMedias.size() < storableMedias.size()) {
                        /* less media than we are searching for */
                        it.remove();
                        continue nextContainer;
                    }
                    storableMedia: for (final HlsContainerMediaStorable storableMedia : storableMedias) {
                        for (final MEDIA availableMedia : availableMedias) {
                            if (availableMedia._isEmbedded() != storableMedia._isEmbedded()) {
                                continue;
                            } else if (availableMedia.getUri() != null && StringUtils.equals(availableMedia.getUri(), storableMedia.getUri())) {
                                continue storableMedia;
                            } else if (!StringUtils.equals(availableMedia.getLanguage(), storableMedia.getLanguage())) {
                                continue;
                            } else if (!StringUtils.equals(availableMedia.getName(), storableMedia.getName())) {
                                continue;
                            } else {
                                continue storableMedia;
                            }
                        }
                        it.remove();
                        continue nextContainer;
                    }
                }
            }
        }
        if (search.size() == 0) {
            return null;
        } else if (search.size() == 1) {
            return search.get(0);
        } else {
            final List<HlsContainer> bestCandidate = new ArrayList<HlsContainer>();
            {
                for (final HlsContainer candidate : search) {
                    if (StringUtils.equals(candidate.getStreamURL(), searchFor.getStreamURL())) {
                        bestCandidate.add(candidate);
                    }
                }
                if (bestCandidate.size() == 1) {
                    return bestCandidate.get(0);
                }
            }
            final int bandwidth = searchFor.getBandwidth();
            if (bandwidth != -1) {
                bestCandidate.clear();
                for (final HlsContainer candidate : search) {
                    if (candidate.getBandwidth() == bandwidth) {
                        bestCandidate.add(candidate);
                    }
                }
                if (bestCandidate.size() == 1) {
                    return bestCandidate.get(0);
                }
            }
            final String name = searchFor.getName();
            if (name != null) {
                bestCandidate.clear();
                for (final HlsContainer candidate : search) {
                    if (name.equals(candidate.getName())) {
                        bestCandidate.add(candidate);
                    }
                }
                if (bestCandidate.size() == 1) {
                    return bestCandidate.get(0);
                }
            }
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
    }

    public static List<HlsContainer> getHlsQualities(final Browser br, final String m3u8) throws Exception {
        br.getHeaders().put("Accept", "*/*");
        br.getPage(m3u8);
        return getHlsQualities(br);
    }

    public static List<HlsContainer> getHlsQualities(final Browser br) throws Exception {
        return parseHlsQualities(br.toString(), br);
    }

    private static List<MEDIA> parseMedia(final String m3u8, final Browser br) throws Exception {
        final List<MEDIA> ret = new ArrayList<MEDIA>();
        final String[] extXMedia = new Regex(m3u8, "#EXT-X-MEDIA:([^\r\n]+)").getColumn(0);
        for (final String entry : extXMedia) {
            final String type = new Regex(entry, "(?:,|^)\\s*TYPE\\s*=\\s*(AUDIO|SUBTITLES)").getMatch(0);
            final TYPE mediaType = TYPE.parse(type);
            if (mediaType == null) {
                continue;
            } else if (TYPE.CLOSEDCAPTIONS.equals(mediaType)) {
                // unsupported
                continue;
            }
            final String groupID = new Regex(entry, "(?:,|^)\\s*GROUP-ID\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
            if (groupID == null) {
                throw new Exception("No GROUP-ID?:" + entry);
            }
            final String uri = new Regex(entry, "(?:,|^)\\s*URI\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
            if (uri == null) {
                // no uri does mean the media is embedded into main stream
            }
            final String language = new Regex(entry, "(?:,|^)\\s*LANGUAGE\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
            final String name = new Regex(entry, "(?:,|^)\\s*NAME\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
            final String characteristics = new Regex(entry, "(?:,|^)\\s*CHARACTERISTICS\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
            final String autoSelect = new Regex(entry, "(?:,|^)\\s*AUTOSELECT\\s*=\\s*(YES|NO)").getMatch(0);
            final String defaultSelect = new Regex(entry, "(?:,|^)\\s*DEFAULT\\s*=\\s*(YES|NO)").getMatch(0);
            final String forced = new Regex(entry, "(?:,|^)\\s*FORCED\\s*=\\s*(YES|NO)").getMatch(0);
            final MEDIA media = new MEDIA(mediaType, groupID, language, name, characteristics, (autoSelect == null ? null : "YES".equals(autoSelect)), (defaultSelect == null ? null : "YES".equals(defaultSelect)), (forced == null ? null : "YES".equals(forced)), uri);
            if (uri != null) {
                media.setAbsoluteURL(br.getURL(uri));
            }
            ret.add(media);
        }
        return ret;
    }

    public static <T extends MEDIAInterface> List<T> filterMedia(List<T> media, TYPE type, final String groupID) {
        final List<T> ret = new ArrayList<T>();
        if (media == null || media.size() == 0) {
            return ret;
        }
        for (T entry : media) {
            if (type != null && !type.equals(entry._getType())) {
                continue;
            }
            if (groupID != null && !groupID.equals(entry.getGroupID())) {
                continue;
            }
            ret.add(entry);
        }
        return ret;
    }

    public static List<HlsContainer> parseHlsQualities(final String m3u8, final Browser br) throws Exception {
        final ArrayList<HlsContainer> hlsqualities = new ArrayList<HlsContainer>();
        final List<MEDIA> media = parseMedia(m3u8, br);
        // TODO: update to support #EXT-X-SESSION-DATA:DATA-ID="com.example.title",LANGUAGE="en", VALUE="This is an example",see
        // GenericM3u8Decrypter
        // https://hlsbook.net/adding-session-data-to-a-playlist/
        final String[][] streams = new Regex(m3u8, "#EXT-X-STREAM-INF:?([^\r\n]+)[\r\n]+([^\r\n]+)").getMatches();
        if (streams != null) {
            for (final String stream[] : streams) {
                if (StringUtils.isNotEmpty(stream[1])) {
                    if (stream[1].startsWith("#")) {
                        DebugMode.debugger();
                        continue;
                    }
                    final String streamInfo = stream[0];
                    final String url = br.getURL(stream[1]).toString();
                    final String programID = new Regex(streamInfo, "(?:,|^)\\s*PROGRAM-ID\\s*=\\s*(\\d+)").getMatch(0);
                    final String bandwidth = new Regex(streamInfo, "(?:,|^)\\s*BANDWIDTH\\s*=\\s*(\\d+)").getMatch(0);
                    final String average_bandwidth = new Regex(streamInfo, "(?:,|^)\\s*AVERAGE-BANDWIDTH\\s*=\\s*(\\d+)").getMatch(0);
                    final String resolution = new Regex(streamInfo, "(?:,|^)\\s*RESOLUTION\\s*=\\s*(\\d+x\\d+)").getMatch(0);
                    /*
                     * TODO: decimal places of FRAME-RATE are cut off (59.94 becomes 59, 29.97 becomes 29).
                     */
                    final String framerate = new Regex(streamInfo, "(?:,|^)\\s*FRAME-RATE\\s*=\\s*(\\d+)").getMatch(0);
                    final String codecs = new Regex(streamInfo, "(?:,|^)\\s*CODECS\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
                    final String name = new Regex(streamInfo, "(?:,|^)\\s*NAME\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
                    // final String uri = new Regex(streamInfo, "(?:,|^)\\s*URI\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
                    // final String language = new Regex(streamInfo, "(?:,|^)\\s*LANGUAGE\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
                    // final String type = new Regex(streamInfo, "(?:,|^)\\s*TYPE\\s*=\\s*([^<>\"]+)").getMatch(0);
                    final HlsContainer hls = new HlsContainer();
                    if (programID != null) {
                        hls.programID = Integer.parseInt(programID);
                    }
                    if (bandwidth != null) {
                        hls.bandwidth = Integer.parseInt(bandwidth);
                    }
                    if (name != null) {
                        hls.name = name.trim();
                    }
                    if (average_bandwidth != null) {
                        hls.average_bandwidth = Integer.parseInt(average_bandwidth);
                    }
                    if (codecs != null) {
                        hls.codecs = codecs.trim();
                    }
                    hls.streamURL = url;
                    hls.m3u8URL = br.getURL();
                    if (resolution != null) {
                        final String[] resolution_info = resolution.split("x");
                        final String width = resolution_info[0];
                        final String height = resolution_info[1];
                        hls.width = Integer.parseInt(width);
                        hls.height = Integer.parseInt(height);
                    }
                    if (framerate != null) {
                        hls.framerate = Integer.parseInt(framerate);
                    }
                    final List<MEDIA> containerMedia = new ArrayList<MEDIA>();
                    if (false) {
                        final String videoID = new Regex(streamInfo, "(?:,|^)\\s*VIDEO\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
                    }
                    audio: {
                        final String audioID = new Regex(streamInfo, "(?:,|^)\\s*AUDIO\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
                        if (audioID == null) {
                            break audio;
                        }
                        hls.audioGroupID = audioID;
                        containerMedia.addAll(filterMedia(media, TYPE.AUDIO, audioID));
                    }
                    closedCaptions: {
                        final String closedCaptionsID = new Regex(streamInfo, "(?:,|^)\\s*CLOSED-CAPTIONS\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
                        if (closedCaptionsID == null) {
                            break closedCaptions;
                        }
                        hls.closedCaptionsGroupID = closedCaptionsID;
                        containerMedia.addAll(filterMedia(media, TYPE.CLOSEDCAPTIONS, closedCaptionsID));
                    }
                    subtitles: {
                        final String subtitlesID = new Regex(streamInfo, "(?:,|^)\\s*SUBTITLES\\s*=\\s*\"([^<>\"]+)\"").getMatch(0);
                        if (subtitlesID == null) {
                            break subtitles;
                        }
                        hls.subtitlesGroupID = subtitlesID;
                        containerMedia.addAll(filterMedia(media, TYPE.SUBTITLES, subtitlesID));
                    }
                    if (containerMedia.size() > 0) {
                        hls.setMedia(containerMedia);
                    }
                    hlsqualities.add(hls);
                }
            }
        }
        return hlsqualities;
    }

    private String codecs;
    private String streamURL;
    private String m3u8URL;

    public String getM3U8URL() {
        return m3u8URL;
    }

    private List<M3U8Playlist> m3u8List = null;
    private int                width    = -1;
    private List<MEDIA>        media    = new ArrayList<MEDIA>();

    public List<MEDIA> getMedia() {
        return media;
    }

    public MEDIA findMEDIA(final MEDIAInterface media) {
        final List<MEDIA> ret = getMedia(media._getType(), media.getGroupID());
        final Iterator<MEDIA> it = ret.iterator();
        while (it.hasNext()) {
            final MEDIA next = it.next();
            if (next == media) {
                /* same instance */
                return next;
            } else if (next.getUri() != null && StringUtils.equals(next.getUri(), media.getUri())) {
                /* same uri */
                return next;
            } else if (next._isEmbedded() != media._isEmbedded()) {
                /* different embedded */
                it.remove();
                continue;
            } else if (!StringUtils.equals(media.getLanguage(), next.getLanguage())) {
                /* different language */
                it.remove();
                continue;
            } else if (!StringUtils.equals(media.getName(), next.getName())) {
                /* different name */
                it.remove();
                continue;
            }
        }
        if (ret.size() == 0) {
            return null;
        } else if (ret.size() == 1) {
            return ret.get(0);
        } else {
            throw new WTFException();
        }
    }

    public List<MEDIA> getMedia(TYPE type) {
        if (type == null) {
            return getMedia(null, null);
        }
        return getMedia(type, getGroupID(type));
    }

    public List<MEDIA> getMedia(TYPE type, String groupID) {
        return filterMedia(getMedia(), type, groupID);
    }

    public void setMedia(List<MEDIA> media) {
        if (media == null) {
            this.media = new ArrayList<MEDIA>();
        } else {
            this.media = media;
        }
    }

    public void setAverageBandwidth(int average_bandwidth) {
        this.average_bandwidth = average_bandwidth;
    }

    public void setWidth(int width) {
        this.width = width;
    }

    public void setHeight(int height) {
        this.height = height;
    }

    public void setBandwidth(int bandwidth) {
        this.bandwidth = bandwidth;
    }

    private int    height            = -1;
    private int    bandwidth         = -1;
    private int    average_bandwidth = -1;
    private int    programID         = -1;
    private int    framerate         = -1;
    private String audioGroupID      = null;
    private String subtitlesGroupID  = null;

    public String getGroupID(TYPE type) {
        switch (type) {
        case AUDIO:
            return getAudioGroupID();
        case CLOSEDCAPTIONS:
            return getClosedCaptionsGroupID();
        case SUBTITLES:
            return getSubtitlesGroupID();
        default:
            return null;
        }
    }

    public String getSubtitlesGroupID() {
        return subtitlesGroupID;
    }

    public void setSubtitlesGroupID(String subtitlesGroupID) {
        this.subtitlesGroupID = subtitlesGroupID;
    }

    private String closedCaptionsGroupID = null;

    public String getClosedCaptionsGroupID() {
        return closedCaptionsGroupID;
    }

    public void setClosedCaptionsGroupID(String closedCaptionsGroupID) {
        this.closedCaptionsGroupID = closedCaptionsGroupID;
    }

    public String getAudioGroupID() {
        return audioGroupID;
    }

    public void setAudioGroupID(String audioGroupID) {
        this.audioGroupID = audioGroupID;
    }

    public void setFramerate(int framerate) {
        this.framerate = framerate;
    }

    private String name = null;

    public String getName() {
        return name;
    }

    protected List<M3U8Playlist> loadM3U8(Browser br) throws IOException {
        final Browser br2 = br.cloneBrowser();
        return M3U8Playlist.loadM3U8(getStreamURL(), br2);
    }

    public void setM3U8(List<M3U8Playlist> m3u8List) {
        this.m3u8List = m3u8List;
    }

    public String buildExtXStreamInfLine() {
        final StringBuilder sb = new StringBuilder();
        sb.append("#EXT-X-STREAM-INF:");
        boolean sep = false;
        if (getProgramID() != -1) {
            sb.append("PROGRAM-ID=" + getProgramID());
            sep = true;
        }
        if (getBandwidth() != -1) {
            if (sep) {
                sb.append(",");
            }
            sb.append("BANDWIDTH=" + getBandwidth());
            sep = true;
        }
        if (getAverageBandwidth() != -1) {
            if (sep) {
                sb.append(",");
            }
            sb.append("AVERAGE-BANDWIDTH=" + getAverageBandwidth());
            sep = true;
        }
        if (getCodecs() != null) {
            if (sep) {
                sb.append(",");
            }
            sb.append("CODECS=\"" + getCodecs() + "\"");
            sep = true;
        }
        if (getResolution() != null) {
            if (sep) {
                sb.append(",");
            }
            sb.append("RESOLUTION=" + getResolution());
            sep = true;
        }
        if (getFramerate() != -1) {
            if (sep) {
                sb.append(",");
            }
            sb.append("FRAME-RATE=" + getFramerate());
            sep = true;
        }
        if (getName() != null) {
            if (sep) {
                sb.append(",");
            }
            sb.append("NAME=\"" + getName() + "\"");
            sep = true;
        }
        if (getAudioGroupID() != null) {
            if (sep) {
                sb.append(",");
            }
            sb.append("AUDIO=\"" + getAudioGroupID() + "\"");
            sep = true;
        }
        if (getSubtitlesGroupID() != null) {
            if (sep) {
                sb.append(",");
            }
            sb.append("SUBTITLES=\"" + getSubtitlesGroupID() + "\"");
            sep = true;
        }
        if (getClosedCaptionsGroupID() != null) {
            if (sep) {
                sb.append(",");
            }
            sb.append("CLOSED-CAPTIONS=\"" + getClosedCaptionsGroupID() + "\"");
            sep = true;
        }
        return sb.toString();
    }

    public List<M3U8Playlist> getM3U8(final Browser br) throws IOException {
        if (m3u8List == null) {
            setM3U8(loadM3U8(br));
            int bandwidth = getAverageBandwidth();
            if (bandwidth < 0) {
                bandwidth = getBandwidth();
            }
            if (m3u8List != null && bandwidth > 0) {
                for (final M3U8Playlist m3u8 : m3u8List) {
                    m3u8.setAverageBandwidth(bandwidth);
                }
            }
        }
        return m3u8List;
    }

    public int getProgramID() {
        return programID;
    }

    public static enum CODEC_TYPE {
        VIDEO,
        AUDIO,
        UNKNOWN
    }

    public static enum CODEC {
        // http://mp4ra.org/#/codecs
        // https://wiki.multimedia.cx/index.php/MPEG-4_Audio#Audio_Object_Types
        // https://developer.apple.com/documentation/http_live_streaming/http_live_streaming_hls_authoring_specification_for_apple_devices/hls_authoring_specification_for_apple_devices_appendixes
        // https://www.loc.gov/preservation/digital/formats/fdd/fdd000105.shtml
        MP3(CODEC_TYPE.AUDIO, "mp3", "mp3", "(mp4a\\.40\\.34|mp4a\\.6B|mp4a\\.69|mp3)"),
        // unofficial mpeg-1/mpeg-2 audio layer 2, https://www.loc.gov/preservation/digital/formats/fdd/fdd000338.shtml
        MP2(CODEC_TYPE.AUDIO, "mp2", "mp2", "mp2"),
        ALAC(CODEC_TYPE.AUDIO, "alac", "mp4", "alac"),
        DTS(CODEC_TYPE.AUDIO, "dts", "dts", "(dtsc|dtse|dtsh|dtsx)"),
        AAC(CODEC_TYPE.AUDIO, "aac", "m4a", "(mp4a\\.40|aac)"),
        AC3(CODEC_TYPE.AUDIO, "ac3", "ac3", "(ac-3|ac3|mp4a\\.a5)"), // AC-3 (Dolby Digital), up to 5.1
        EC3(CODEC_TYPE.AUDIO, "ec3", "ec3", "(ec-3|ec3|mp4a\\.a6)"), // EC-3 (Dolby Digital Plus) up to 15.1
        FLAC(CODEC_TYPE.AUDIO, "flac", "flac", "fLaC"),
        OPUS(CODEC_TYPE.AUDIO, "opus", "mp4", "opus"),
        AVC(CODEC_TYPE.VIDEO, "avc", "mp4", "(avc1|avc3|h264)"),
        HEVC(CODEC_TYPE.VIDEO, "hevc", "mp4", "(hev1|hvc1|h265)"),
        VP8(CODEC_TYPE.VIDEO, "vp8", "webm", "vp8"),
        VP9(CODEC_TYPE.VIDEO, "vp9", "webm", "vp9"),
        AV1(CODEC_TYPE.VIDEO, "av1", "mp4", "(av1|av01)"), // Alliance for Open Media AV1
        VVC(CODEC_TYPE.VIDEO, "vvc", "mp4", "(vvi1|vvc1)"),
        UNKNOWN(CODEC_TYPE.UNKNOWN, null, null, null);

        private final CODEC_TYPE type;

        public CODEC_TYPE getType() {
            return type;
        }

        public String getDefaultExtension() {
            return defaultExtension;
        }

        public Pattern getPattern() {
            return pattern;
        }

        private final String  defaultExtension;
        private final Pattern pattern;
        private final String  codecName;

        public String getCodecName() {
            return codecName;
        }

        private CODEC(CODEC_TYPE type, final String codecName, final String defaultExtension, final String pattern) {
            this.type = type;
            this.codecName = codecName;
            this.defaultExtension = defaultExtension;
            this.pattern = pattern != null ? Pattern.compile(pattern) : null;
        }

        public static CODEC parse(final String raw) {
            if (StringUtils.isNotEmpty(raw)) {
                for (CODEC codec : values()) {
                    if (codec.getPattern() != null && new Regex(raw, codec.getPattern()).patternFind()) {
                        return codec;
                    }
                }
            }
            return UNKNOWN;
        }
    }

    public static class StreamCodec {
        private final CODEC codec;

        public CODEC getCodec() {
            return codec;
        }

        public String getRaw() {
            return raw;
        }

        @Override
        public String toString() {
            return getCodec().name();
        }

        private final String raw;

        private StreamCodec(final String raw) {
            this.raw = raw;
            this.codec = CODEC.parse(raw);
        }

        public static List<StreamCodec> parse(final String raw) {
            final String[] codecs = raw != null ? raw.split(",") : null;
            if (codecs != null) {
                final List<StreamCodec> ret = new ArrayList<StreamCodec>();
                for (final String codec : codecs) {
                    ret.add(new StreamCodec(codec));
                }
                return ret;
            } else {
                return null;
            }
        }
    }

    public List<StreamCodec> getStreamCodecs() {
        return StreamCodec.parse(getCodecs());
    }

    public StreamCodec getCodecType(CODEC_TYPE type) {
        final List<StreamCodec> ret = getStreamCodecs();
        if (ret != null) {
            for (final StreamCodec streamCodec : ret) {
                if (streamCodec.getCodec().getType().equals(type)) {
                    return streamCodec;
                }
            }
        }
        return null;
    }

    public StreamCodec getCodec(CODEC codec) {
        final List<StreamCodec> ret = getStreamCodecs();
        if (ret != null) {
            for (final StreamCodec streamCodec : ret) {
                if (streamCodec.getCodec().equals(codec)) {
                    return streamCodec;
                }
            }
        }
        return null;
    }

    /** Returns un-parsed codecs string. */
    public String getCodecs() {
        return this.codecs;
    }

    @Deprecated
    public void setStreamURL(final String url) {
        if (StringUtils.equals(streamURL, url)) {
            return;
        }
        this.streamURL = url;
        setM3U8(null);
    }

    @Deprecated
    public String getDownloadurl() {
        return getStreamURL();
    }

    public String getStreamURL() {
        return streamURL;
    }

    public boolean isVideo() {
        if (getCodecType(CODEC_TYPE.VIDEO) != null) {
            return true;
        } else if (this.width == -1 && this.height == -1) {
            /* Audio/subtitle */
            return false;
        } else {
            return true;
        }
    }

    public int getWidth() {
        return this.width;
    }

    public int getHeight() {
        return this.height;
    }

    public int getFramerate() {
        return framerate;
    }

    /**
     * @param fallback
     *            : Value to be returned if framerate is unknown - usually this will be 25.
     */
    public int getFramerate(final int fallback) {
        if (framerate == -1) {
            return fallback;
        } else {
            return framerate;
        }
    }

    /** Returns video resolution as string <width>x<height> e.g. 1920x1080. */
    public String getResolution() {
        final int width = getWidth();
        final int height = getHeight();
        if (width == -1 && height == -1) {
            return null;
        }
        return width + "x" + height;
    }

    public int getBandwidth() {
        return this.bandwidth;
    }

    public int getAverageBandwidth() {
        return this.average_bandwidth;
    }

    public HlsContainer() {
    }

    @Override
    public String toString() {
        return buildExtXStreamInfLine();
    }

    public String getStandardFilename() {
        String filename = "";
        if (width != -1 && height != -1) {
            filename += getResolution();
        }
        if (codecs != null) {
            filename += "_" + codecs;
        }
        filename += getFileExtension();
        return filename;
    }

    public String getFileExtension(final String fallback) {
        final StreamCodec video = getCodecType(CODEC_TYPE.VIDEO);
        final StreamCodec audio = getCodecType(CODEC_TYPE.AUDIO);
        if (video != null) {
            return "." + video.getCodec().getDefaultExtension();
        } else if (audio != null) {
            return "." + audio.getCodec().getDefaultExtension();
        } else {
            // fallback
            return fallback;
        }
    }

    @Deprecated
    public String getFileExtension() {
        return getFileExtension(".mp4");
    }

    public void setPropertiesOnDownloadLink(final DownloadLink link) throws IOException {
        setPropertiesOnDownloadLink(link, getMedia());
    }

    public void setPropertiesOnDownloadLink(final DownloadLink link, final List<? extends HlsContainer.MEDIAInterface> mediaList) throws IOException {
        if (mediaList != null) {
            setPropertiesOnDownloadLink(link, mediaList.toArray(new HlsContainer.MEDIAInterface[0]));
        } else {
            setPropertiesOnDownloadLink(link, new HlsContainer.MEDIAInterface[0]);
        }
    }

    public void setPropertiesOnDownloadLink(final DownloadLink link, final HlsContainer.MEDIAInterface... mediaList) throws IOException {
        oldVariant: {// old variant to store information
            if (this.getWidth() > 0) {
                link.setProperty(GenericM3u8.PROPERTY_WIDTH, this.getWidth());
            } else {
                link.removeProperty(GenericM3u8.PROPERTY_WIDTH);
            }
            if (this.getHeight() > 0) {
                link.setProperty(GenericM3u8.PROPERTY_HEIGHT, this.getHeight());
            } else {
                link.removeProperty(GenericM3u8.PROPERTY_HEIGHT);
            }
            if (this.getFramerate() > 0) {
                link.setProperty(GenericM3u8.PROPERTY_FRAME_RATE, this.getFramerate());
            } else {
                link.removeProperty(GenericM3u8.PROPERTY_FRAME_RATE);
            }
            if (this.getBandwidth() > 0) {
                link.setProperty(GenericM3u8.PROPERTY_BANDWIDTH, this.getBandwidth());
            } else {
                link.removeProperty(GenericM3u8.PROPERTY_BANDWIDTH);
            }
            if (this.getAverageBandwidth() > 0) {
                link.setProperty(GenericM3u8.PROPERTY_BANDWIDTH_AVERAGE, this.getAverageBandwidth());
            } else {
                link.removeProperty(GenericM3u8.PROPERTY_BANDWIDTH_AVERAGE);
            }
            link.setProperty(GenericM3u8.PROPERTY_M3U8_NAME, this.getName());
            link.setProperty(GenericM3u8.PROPERTY_M3U8_CODECS, this.getCodecs());
        }
        newVariant: {
            // new variant to store the information
            final HlsContainerStorable containerStorable = new HlsContainerStorable(this);
            for (HlsContainer.MEDIAInterface mediaEntry : mediaList) {
                if (mediaEntry == null) {
                    continue;
                }
                containerStorable.getMedia().add(new HlsContainerMediaStorable(mediaEntry));
            }
            containerStorable.writeTo(link);
        }
    }
}