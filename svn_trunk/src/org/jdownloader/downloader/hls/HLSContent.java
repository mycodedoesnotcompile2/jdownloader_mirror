package org.jdownloader.downloader.hls;

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Map.Entry;

import org.appwork.utils.UniqueAlltimeID;
import org.jdownloader.plugins.components.hls.HlsContainer;
import org.jdownloader.plugins.components.hls.HlsContainer.MEDIA;
import org.jdownloader.plugins.components.hls.HlsContainer.MEDIAInterface;
import org.jdownloader.plugins.components.hls.HlsContainerStorable;

import jd.http.Browser;
import jd.plugins.DownloadLink;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;

public class HLSContent {
    protected long id = UniqueAlltimeID.next();

    public long getId() {
        return id;
    }

    protected final M3U8Playlist main;

    public M3U8Playlist getMain() {
        return main;
    }

    public static List<HLSContent> load(final Browser br, final DownloadLink link) throws Exception {
        final HlsContainerStorable linkContainer = HlsContainerStorable.restoreFrom(link);
        return load(br, linkContainer);
    }

    public static List<HLSContent> load(final Browser br, HlsContainerStorable linkContainer) throws Exception {
        if (linkContainer == null) {
            return null;
        }
        br.getPage(linkContainer.getM3u8URL());
        final List<HlsContainer> allContainer = HlsContainer.getHlsQualities(br);
        final HlsContainer found = HlsContainer.find(allContainer, linkContainer);
        if (found == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        return load(br, found, linkContainer.getMedia().toArray(new MEDIAInterface[0]));
    }

    public static List<HLSContent> load(final Browser br, HlsContainer hls, MEDIAInterface... wantedMedia) throws Exception {
        final List<M3U8Playlist> m3u8 = hls.getM3U8(br.cloneBrowser());
        if (m3u8.size() != 1) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final HLSContent hlsContent = new HLSContent(m3u8.get(0));
        for (final MEDIAInterface lookupMedia : wantedMedia) {
            if (lookupMedia == null) {
                continue;
            }
            final MEDIA media = hls.findMEDIA(lookupMedia);
            if (media == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            } else if (media._isEmbedded()) {
                hlsContent.add(media, null);
                continue;
            }
            final List<M3U8Playlist> mediaM3U8 = media.loadM3U8(br.cloneBrowser());
            if (mediaM3U8 == null || mediaM3U8.size() != 1) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            hlsContent.add(media, mediaM3U8.get(0));
        }
        final List<HLSContent> ret = new ArrayList<HLSContent>();
        ret.add(hlsContent);
        return ret;
    }

    public List<M3U8Playlist> getAudioTracks() {
        final List<M3U8Playlist> ret = new ArrayList<M3U8Playlist>();
        for (Entry<M3U8Playlist, MEDIA> media : mediaPlayLists.entrySet()) {
            if (media.getValue() == null || MEDIA.TYPE.AUDIO.equals(media.getValue()._getType())) {
                ret.add(media.getKey());
            }
        }
        return ret;
    }

    public List<M3U8Playlist> getSubtitles() {
        final List<M3U8Playlist> ret = new ArrayList<M3U8Playlist>();
        for (Entry<M3U8Playlist, MEDIA> media : mediaPlayLists.entrySet()) {
            if (media.getValue() != null && MEDIA.TYPE.SUBTITLES.equals(media.getValue()._getType())) {
                ret.add(media.getKey());
            }
        }
        return ret;
    }

    public List<M3U8Playlist> getMediaPlayLists() {
        return new ArrayList<M3U8Playlist>(mediaPlayLists.keySet());
    }

    protected final Map<M3U8Playlist, MEDIA> mediaPlayLists = new LinkedHashMap<M3U8Playlist, MEDIA>();
    protected final List<MEDIA>              embedded       = new ArrayList<MEDIA>();

    public HLSContent(M3U8Playlist main) {
        this.main = main;
    }

    public boolean add(MEDIA media, M3U8Playlist mediaPlaylist) {
        if (media._isEmbedded()) {
            embedded.add(media);
            return true;
        } else if (mediaPlaylist == null) {
            return false;
        }
        switch (media._getType()) {
        case AUDIO:
            this.mediaPlayLists.put(mediaPlaylist, media);
            return true;
        case SUBTITLES:
            this.mediaPlayLists.put(mediaPlaylist, media);
            return true;
        default:
            return false;
        }
    }

    public List<MEDIA> listMedia() {
        final List<MEDIA> ret = new ArrayList<MEDIA>();
        ret.addAll(embedded);
        ret.addAll(mediaPlayLists.values());
        return ret;
    }

    public List<M3U8Playlist> list() {
        final List<M3U8Playlist> ret = new ArrayList<M3U8Playlist>();
        ret.add(getMain());
        ret.addAll(getAudioTracks());
        return Collections.unmodifiableList(ret);
    }

    public M3U8Playlist getPlaylistFor(MEDIA media) {
        for (final Entry<M3U8Playlist, MEDIA> entry : mediaPlayLists.entrySet()) {
            if (entry.getValue() == media) {
                return entry.getKey();
            }
        }
        return null;
    }

    public MEDIA getMediaFor(M3U8Playlist playlist) {
        final MEDIA ret = mediaPlayLists.get(playlist);
        if (ret != null) {
            return ret;
        }
        return null;
    }

    public M3U8Playlist get(final int index) {
        if (index == 0) {
            return getMain();
        } else if (index < 0) {
            return null;
        }
        final List<M3U8Playlist> mediaPlayLists = getMediaPlayLists();
        final int mediaIndex = index - 1;
        if (mediaIndex < mediaPlayLists.size()) {
            return mediaPlayLists.get(mediaIndex);
        }
        return null;
    }

    public int size() {
        return 1/* main */ + getMediaPlayLists().size()/* audioTracks/subTitles */;
    }
}
