package jd.plugins.decrypter;

import java.util.ArrayList;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Random;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.utils.Regex;
import org.appwork.utils.StringUtils;
import org.jdownloader.plugins.components.hls.HlsContainer.MEDIA.TYPE;
import org.jdownloader.plugins.components.hls.HlsContainerMediaStorable;
import org.jdownloader.plugins.components.hls.HlsContainerStorable;
import org.jdownloader.plugins.components.youtube.YoutubeHelper;
import org.jdownloader.scripting.JavaScriptEngineFactory;

import jd.PluginWrapper;
import jd.config.SubConfiguration;
import jd.controlling.ProgressController;
import jd.controlling.linkcrawler.LinkCrawler;
import jd.http.Browser;
import jd.plugins.CryptedLink;
import jd.plugins.DecrypterException;
import jd.plugins.DecrypterPlugin;
import jd.plugins.DecrypterRetryException;
import jd.plugins.DecrypterRetryException.RetryReason;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForDecrypt;
import jd.plugins.hoster.DirectHTTP;

@DecrypterPlugin(revision = "$Revision: 54342 $", interfaceVersion = 2, names = { "ted.com" }, urls = { "https?://(?:www\\.)?ted\\.com/(talks/(?:lang/[a-zA-Z\\-]+/)?[\\w_]+|[\\w_]+\\?language=\\w+|playlists/\\d+/[^/]+)" })
public class TedCom extends PluginForDecrypt {
    public TedCom(PluginWrapper wrapper) {
        super(wrapper);
    }

    private static final String     TYPE_PLAYLIST  = "https?://(?:www\\.)?ted\\.com/playlists/\\d+/[^/]+";
    private static final String     TYPE_VIDEO     = "https?://(?:www\\.)?ted\\.com/talks/(?:(?:lang/[a-zA-Z\\-]+/)?\\w+|[\\w_]+\\?language=\\w+)";
    private ArrayList<DownloadLink> decryptedLinks = new ArrayList<DownloadLink>();
    private String                  parameter      = null;
    private SubConfiguration        cfg            = null;

    @Override
    public Browser createNewBrowserInstance() {
        final Browser ret = super.createNewBrowserInstance();
        ret.getHeaders().put(HTTPConstants.HEADER_REQUEST_USER_AGENT, "Mozilla/5.0 (X11; Linux x86_64; rv:147.0) Gecko/20100101 Firefox/147.0");
        return ret;
    }

    /** Old 'apikey' value = "TEDDOWNLOAD" */
    /** Old download-way: "http://www.ted.com/download/links/slug/" + plainfilename (slug) + "/type/talks/ext/mp4" */
    /***
     * HLS info:
     *
     * Get HLS information: https://hls.ted.com/talks/2323.json
     *
     *
     * HLS manifest: https://hls.ted.com/talks/2323.m3u8
     *
     * 2323 = tedID
     *
     */
    @SuppressWarnings({ "deprecation" })
    @Override
    public ArrayList<DownloadLink> decryptIt(CryptedLink param, ProgressController progress) throws Exception {
        parameter = param.toString();
        cfg = getPluginConfig();
        br.setFollowRedirects(true);
        br.getPage(parameter);
        if (br.getHttpConnection().getResponseCode() == 404 || br.getHttpConnection().getResponseCode() == 410) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        crawlAll();
        return decryptedLinks;
    }

    @SuppressWarnings({ "unchecked", "rawtypes" })
    private void crawlAll() throws Exception {
        final Map<String, String[]> formats = jd.plugins.hoster.TedCom.formats;
        final Map<String, DownloadLink> foundVideoLinks = new LinkedHashMap();
        String json;
        if (parameter.matches(TYPE_PLAYLIST)) {
            /*
             * We could crawl from here straight away but this way we won't be able to find all qualities thus we prefer to decrypt one by
             * one via their original URLs.
             */
            String[] links = br.getRegex("<a\\s+href=\"([^<>\"]+referrer=playlist[^<>\"]+)\"").getColumn(0);
            logger.info("links: " + links.length);
            for (final String link : links) {
                logger.info("link: " + link);
                decryptedLinks.add(createDownloadlink("https://www.ted.com" + link));
            }
            if (links.length > 0) {
                return;
            }
            json = this.br.getRegex("<script>q\\(\"permalink\\.init\",(\\{.*?)</script>").getMatch(0);
            if (json == null) {
                /* 2022-11-07 */
                json = br.getRegex("type=\"application/json\">(\\{.*?\\})</script>").getMatch(0);
            }
            final Map<String, Object> entries = (Map<String, Object>) JavaScriptEngineFactory.jsonToJavaObject(json);
            final Map<String, Object> playlist = (Map<String, Object>) JavaScriptEngineFactory.walkJson(entries, "props/pageProps/playlist");
            FilePackage fp = null;
            final String title = (String) playlist.get("title");
            if (title != null && cfg.getBooleanProperty(jd.plugins.hoster.TedCom.PLAYLIST_PACKAGE, true)) {
                fp = FilePackage.getInstance();
                fp.setProperty(LinkCrawler.PACKAGE_ALLOW_INHERITANCE, true);
                fp.setName(title);
            }
            final List<Map<String, Object>> videos = (List<Map<String, Object>>) JavaScriptEngineFactory.walkJson(playlist, "videos/nodes");
            for (final Map<String, Object> video : videos) {
                final String url_single_video = (String) video.get("canonicalUrl");
                if (StringUtils.isEmpty(url_single_video)) {
                    throw new DecrypterException("Decrypter broken");
                }
                final DownloadLink dl = createDownloadlink(url_single_video);
                if (fp != null) {
                    fp._add(dl);
                }
                decryptedLinks.add(dl);
            }
        } else {
            /** Look for external links */
            String externalLink = br.getRegex("class=\"external\" href=\"(https?://(www\\.)?youtube\\.com/[^<>\"]*?)\"").getMatch(0);
            if (externalLink == null) {
                externalLink = br.getRegex("<iframe src=\"(https?://(www\\.)?youtube\\.com/embed/[A-Za-z0-9\\-_]+)").getMatch(0);
            }
            if (externalLink != null) {
                decryptedLinks.add(createDownloadlink(externalLink));
                return;
            }
            json = this.br.getRegex("id=\"__NEXT_DATA__\" type=\"application/json\">(\\{.*?\\})</script>").getMatch(0);
            if (json == null) {
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            }
            final Map<String, Object> root = (Map<String, Object>) JavaScriptEngineFactory.jsonToJavaObject(json);
            final Map<String, Object> videoData = (Map<String, Object>) JavaScriptEngineFactory.walkJson(root, "props/pageProps/videoData");
            Map<String, Object> videoPlayerData = (Map<String, Object>) videoData.get("videoPlayerData");
            if (videoPlayerData == null) {
                final String playerDataJson = (String) videoData.get("playerData");
                videoPlayerData = (Map<String, Object>) (playerDataJson == null ? null : JavaScriptEngineFactory.jsonToJavaObject(playerDataJson));
                if (videoPlayerData == null) {
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
            }
            /* 2022-02-25: Subtitle handling is broken! */
            final String subtitleText = br.getRegex("<select name=\"languageCode\" id=\"languageCode\"><option value=\"\">Show transcript</option>(.*?)</select>").getMatch(0);
            /** Decrypt video */
            final Object externalMediaO = videoPlayerData.get("external");
            if (externalMediaO != null) {
                logger.info("Found external media");
                final Map<String, Object> externalMedia = (Map<String, Object>) externalMediaO;
                final String mediaCode = (String) externalMedia.get("code");
                final String service = (String) externalMedia.get("service");
                if (!StringUtils.isEmpty(service) && !StringUtils.isEmpty(mediaCode) && service.equalsIgnoreCase("youtube")) {
                    decryptedLinks.add(createDownloadlink(YoutubeHelper.generateSingleVideoContentURL(mediaCode)));
                }
                final String uri = (String) externalMedia.get("uri");
                if (!StringUtils.isEmpty(uri)) {
                    /* Sometimes, a mirror is available e.g. YouTube (above code) and vimeo (here via URL). */
                    decryptedLinks.add(createDownloadlink(uri));
                }
            }
            /* All streaming resources */
            /* TODO: Check for official downloads */
            final Map<String, Object> resources = (Map<String, Object>) videoPlayerData.get("resources");
            final String title = (String) videoData.get("title");
            final FilePackage fp = FilePackage.getInstance();
            fp.setName(title);
            final String tedID = videoData.get("id").toString();
            String url_mp3 = null;
            long filesize_mp3 = 0;
            final List<Map<String, Object>> httpStreams = (List<Map<String, Object>>) resources.get("h264");
            if (httpStreams != null && !httpStreams.isEmpty()) {
                for (final Map<String, Object> httpStream : httpStreams) {
                    final String bitrate = httpStream.get("bitrate").toString();
                    final DownloadLink dl = createDownloadlink("decrypted://decryptedtedcom.com/" + System.currentTimeMillis() + new Random().nextInt(100000));
                    dl.setProperty("directlink", httpStream.get("file").toString());
                    dl.setProperty("type", "video");
                    dl.setProperty("selectedvideoquality", bitrate);
                    dl.setReferrerUrl(br.getURL());
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.CHECKFAST_VIDEOS, false)) {
                        dl.setAvailable(true);
                    }
                    final String finalName = title + "_" + bitrate + ".mp4";
                    dl.setFinalFileName(finalName);
                    dl.setProperty("finalfilename", finalName);
                    dl.setLinkID(finalName);
                    decryptedLinks.add(dl);
                }
            }
            final String hlsMaster = (String) JavaScriptEngineFactory.walkJson(resources, "hls/stream");
            final List<DownloadLink> hlsLinks = new ArrayList<DownloadLink>();
            if (hlsMaster != null) {
                final Browser brc = br.cloneBrowser();
                brc.getPage(hlsMaster);
                hlsLinks.addAll(GenericM3u8Decrypter.parseM3U8(this, hlsMaster, brc, null, null, title));
                final Iterator<DownloadLink> it = hlsLinks.iterator();
                while (it.hasNext()) {
                    final DownloadLink next = it.next();
                    final HlsContainerStorable hlsContainer = HlsContainerStorable.restoreFrom(next);
                    final List<HlsContainerMediaStorable> audio = hlsContainer.getMedia(TYPE.AUDIO, hlsContainer.getAudioGroup());
                    if (!"high".equals(audio.get(0).getName())) {
                        /* filter out low/medium audio quality and only keep high */
                        it.remove();
                    }
                }
            }
            if (url_mp3 != null && cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_MP3, false)) {
                final DownloadLink dl = createDownloadlink("decrypted://decryptedtedcom.com/" + System.currentTimeMillis() + new Random().nextInt(100000));
                final String finalName = title + "_mp3.mp3";
                dl.setFinalFileName(finalName);
                dl.setProperty("finalfilename", finalName);
                if (filesize_mp3 > 0) {
                    dl.setDownloadSize(filesize_mp3);
                    dl.setAvailable(true);
                } else if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.CHECKFAST_MP3, false)) {
                    dl.setAvailable(true);
                }
                dl.setProperty("directlink", url_mp3);
                dl.setProperty("type", "mp3");
                fp.add(dl);
                dl.setContentUrl(parameter);
                decryptedLinks.add(dl);
            }
            /** Decrypt subtitles */
            if (hlsLinks.size() > 0) {
                final List<String> selectedSubtitles;
                if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_ALL_AVAILABLE_SUBTITLES, false)) {
                    selectedSubtitles = null;
                } else {
                    selectedSubtitles = new ArrayList<String>();
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_ALBANIAN, false)) {
                        selectedSubtitles.add("sq");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_ARABIC, false)) {
                        selectedSubtitles.add("ar");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_ARMENIAN, false)) {
                        selectedSubtitles.add("hy");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_AZERBAIJANI, false)) {
                        selectedSubtitles.add("az");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_BENGALI, false)) {
                        selectedSubtitles.add("bn");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_BULGARIAN, false)) {
                        selectedSubtitles.add("bg");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_CHINESE_SIMPLIFIED, false)) {
                        selectedSubtitles.add("zh-cn");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_CHINESE_TRADITIONAL, false)) {
                        selectedSubtitles.add("zh-tw");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_CROATIAN, false)) {
                        selectedSubtitles.add("hr");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_CZECH, false)) {
                        selectedSubtitles.add("cs");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_DANISH, false)) {
                        selectedSubtitles.add("da");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_DUTCH, false)) {
                        selectedSubtitles.add("nl");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_ENGLISH, false)) {
                        selectedSubtitles.add("en");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_ESTONIAN, false)) {
                        selectedSubtitles.add("et");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_FINNISH, false)) {
                        selectedSubtitles.add("fi");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_FRENCH, false)) {
                        selectedSubtitles.add("fr");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_GEORGIAN, false)) {
                        selectedSubtitles.add("ka");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_GERMAN, false)) {
                        selectedSubtitles.add("de");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_GREEK, false)) {
                        selectedSubtitles.add("el");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_HEBREW, false)) {
                        selectedSubtitles.add("he");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_HUNGARIAN, false)) {
                        selectedSubtitles.add("hu");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_INDONESIAN, false)) {
                        selectedSubtitles.add("id");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_ITALIAN, false)) {
                        selectedSubtitles.add("it");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_JAPANESE, false)) {
                        selectedSubtitles.add("ja");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_KOREAN, false)) {
                        selectedSubtitles.add("ko");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_KURDISH, false)) {
                        selectedSubtitles.add("ku");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_LITHUANIAN, false)) {
                        selectedSubtitles.add("lt");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_MACEDONIAN, false)) {
                        selectedSubtitles.add("mk");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_MALAY, false)) {
                        selectedSubtitles.add("ms");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_NORWEGIAN_BOKMAL, false)) {
                        selectedSubtitles.add("nb");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_PERSIAN, false)) {
                        selectedSubtitles.add("fa");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_POLISH, false)) {
                        selectedSubtitles.add("pl");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_PORTUGUESE, false)) {
                        selectedSubtitles.add("pt");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_PORTUGUESE_BRAZILIAN, false)) {
                        selectedSubtitles.add("pt-br");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_ROMANIAN, false)) {
                        selectedSubtitles.add("ro");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_RUSSIAN, false)) {
                        selectedSubtitles.add("ru");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_SERBIAN, false)) {
                        selectedSubtitles.add("sr");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_SLOVAK, false)) {
                        selectedSubtitles.add("sk");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_SLOVENIAN, false)) {
                        selectedSubtitles.add("sl");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_SPANISH, false)) {
                        selectedSubtitles.add("es");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_SWEDISH, false)) {
                        selectedSubtitles.add("sv");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_THAI, false)) {
                        selectedSubtitles.add("th");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_TURKISH, false)) {
                        selectedSubtitles.add("tr");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_UKRAINIAN, false)) {
                        selectedSubtitles.add("uk");
                    }
                    if (cfg.getBooleanProperty(jd.plugins.hoster.TedCom.GRAB_SUBTITLE_VIETNAMESE, false)) {
                        selectedSubtitles.add("vi");
                    }
                }
                final String projectMastersID = new Regex(hlsMaster, "/project_masters/(\\d+)").getMatch(0);
                for (DownloadLink hlsLink : hlsLinks) {
                    final HlsContainerStorable hlsContainer = HlsContainerStorable.restoreFrom(hlsLink);
                    final List<HlsContainerMediaStorable> subtitles = hlsContainer.getMedia(TYPE.SUBTITLES, hlsContainer.getSubtitlesGroup());
                    if (subtitles.size() == 0) {
                        decryptedLinks.add(hlsLink);
                        continue;
                    }
                    for (HlsContainerMediaStorable subtitle : subtitles) {
                        if (selectedSubtitles == null || selectedSubtitles.contains(subtitle.getLanguage().toLowerCase(Locale.ROOT))) {
                            decryptedLinks.add(hlsLink);
                            if (projectMastersID != null) {
                                final DownloadLink subtitlevtt = createDownloadlink("https://hls.ted.com/project_masters/" + projectMastersID + "/subtitles/" + subtitle.getLanguage().toLowerCase(Locale.ROOT) + "/full.vtt");
                                subtitlevtt.setAvailable(true);
                                subtitlevtt.setProperty(DirectHTTP.PROPERTY_CUSTOM_HOST, getHost());
                                final String finalName = title + "_subtitle_" + subtitle.getName() + ".vtt";
                                subtitlevtt.setFinalFileName(finalName);
                                subtitlevtt.setProperty(DirectHTTP.FIXNAME, finalName);
                                subtitlevtt.setContentUrl(parameter);
                                decryptedLinks.add(subtitlevtt);
                            }
                        }
                    }
                }
                final Iterator<DownloadLink> it = hlsLinks.iterator();
                while (it.hasNext()) {
                    final DownloadLink next = it.next();
                    /* TODO: remove unwanted qualities */
                }
                if (decryptedLinks.size() == 0 && hlsLinks.size() > 0) {
                    throw new DecrypterRetryException(RetryReason.PLUGIN_SETTINGS);
                }
            }
            for (DownloadLink decryptedLink : decryptedLinks) {
                decryptedLink.setContentUrl(parameter);
                fp.add(decryptedLink);
            }
        }
    }

    /* NO OVERRIDE!! */
    public boolean hasCaptcha(CryptedLink link, jd.plugins.Account acc) {
        return false;
    }
}