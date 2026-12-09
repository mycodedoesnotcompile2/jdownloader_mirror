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

import static java.lang.String.format;

import java.io.IOException;
import java.text.DecimalFormat;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.regex.Pattern;

import org.appwork.utils.StringUtils;
import org.jdownloader.plugins.components.config.KinoxToConfig;
import org.jdownloader.plugins.components.config.KinoxToConfig.MirrorCrawlMode;
import org.jdownloader.plugins.config.PluginConfigInterface;

import jd.PluginWrapper;
import jd.controlling.ProgressController;
import jd.controlling.linkcrawler.CrawledLink;
import jd.http.Browser;
import jd.http.Request;
import jd.nutils.encoding.Encoding;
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
import jd.plugins.components.PluginJSonUtils;

@DecrypterPlugin(revision = "$Revision: 54291 $", interfaceVersion = 3, names = {}, urls = {})
public class KinoxTo extends PluginForDecrypt {
    public KinoxTo(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    private static final Pattern  TYPE_SERIES       = Pattern.compile("/Stream/[A-Za-z0-9-_]+\\.html", Pattern.CASE_INSENSITIVE);
    private static final Pattern  TYPE_SINGLE_VIDEO = Pattern.compile("/(\\d+)-([\\w-]+)\\.html", Pattern.CASE_INSENSITIVE);
    /** Domains which serve the original website (checked 2026-12-09). The first one is the main domain. */
    private static final String[] WORKING_DOMAINS   = { "kinox.fast", "kinoz.bar" };

    private static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        final List<String> domains = new ArrayList<String>(Arrays.asList(WORKING_DOMAINS));
        /* Domains which serve the clone website instead are handled by the plugin KinosTo -> Always take its current list. */
        final List<String> cloneDomains = new ArrayList<String>();
        for (final String[] kinosToDomains : KinosTo.getPluginDomains()) {
            cloneDomains.addAll(Arrays.asList(kinosToDomains));
        }
        /* "kinos" is handled by the KinosTo plugin. All other known domains are dead (see getDeadDomains) but still accepted. */
        final String[] names = new String[] { "kinox", "kinoy", "kinoz" };
        final String[] tlds = new String[] { "af", "ai", "am", "click", "cloud", "club", "digital", "direct", "express", "fan", "fun", "bar", "fyi", "gratis", "gs", "gy", "io", "li", "lol", "me", "mobi", "ms", "nu", "pe", "party", "pub", "sg", "si", "space", "sx", "tel", "to", "tube", "tv", "wtf", "salon", "fast" };
        for (final String name : names) {
            for (final String tld : tlds) {
                final String domain = name + "." + tld;
                if (!domains.contains(domain) && !cloneDomains.contains(domain)) {
                    domains.add(domain);
                }
            }
        }
        ret.add(domains.toArray(new String[0]));
        return ret;
    }

    /**
     * Returns all known dead domains: Every domain of the plugin except the working ones. Reasons (checked 2026-12-09): No DNS entry,
     * parked/for sale/ad redirector, unrelated website, timeout/blocked, or only an alias which redirects to a working domain (kinox.fan,
     * kinox.salon -> kinox.fast, kinoz.lol -> kinoz.bar). Links with such a domain get their domain replaced by the main domain.
     */
    private static List<String> getDeadDomains() {
        final List<String> deadDomains = new ArrayList<String>();
        final List<String> workingDomains = Arrays.asList(WORKING_DOMAINS);
        for (final String domain : getPluginDomains().get(0)) {
            if (!workingDomains.contains(domain)) {
                deadDomains.add(domain);
            }
        }
        return deadDomains;
    }

    @Override
    public Class<? extends PluginConfigInterface> getConfigInterface() {
        return KinoxToConfig.class;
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
            ret.add("https?://(?:[w0-9]*\\.)?" + buildHostsPatternPart(domains) + "(" + TYPE_SERIES.pattern() + "|" + TYPE_SINGLE_VIDEO.pattern() + ")");
        }
        return ret.toArray(new String[0]);
    }

    private String addr_id;

    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, ProgressController progress) throws Exception {
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        String contenturl = param.getCryptedUrl();
        /* Replace dead domains with the main domain. */
        final String addedLinkDomain = Browser.getHost(contenturl, false);
        if (getDeadDomains().contains(addedLinkDomain)) {
            logger.info("Replacing dead domain " + addedLinkDomain + " with " + this.getHost());
            contenturl = contenturl.replaceFirst(Pattern.quote(addedLinkDomain), this.getHost());
        }
        br.getPage(contenturl);
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final Regex singlevideoregex = new Regex(br._getURL().getPath(), TYPE_SINGLE_VIDEO);
        if (singlevideoregex.patternFind()) {
            final boolean allowReturnTrailerOnAdsOnly = false;
            final String video_id = singlevideoregex.getMatch(0);
            final String url_slug = singlevideoregex.getMatch(1);
            String title = url_slug.replace("-", " ").trim();
            /* Fix title */
            title = title.replace("kostenlos auf deutsch", "").trim();
            final String[] urls = br.getRegex("data-link=\"([^\"]+)").getColumn(0);
            if (urls == null || urls.length == 0) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            final FilePackage fp = FilePackage.getInstance();
            fp.setName(title);
            fp.setPackageKey("kinox://movie/" + video_id);
            final HashSet<String> dupes = new HashSet<String>();
            final ArrayList<DownloadLink> trailers = new ArrayList<DownloadLink>();
            int numberofSkippedAds = 0;
            for (final String url : urls) {
                if (!dupes.add(url)) {
                    continue;
                }
                if (!StringUtils.startsWithCaseInsensitive(url, "http")) {
                    /* Typically "server HD" */
                    numberofSkippedAds++;
                    continue;
                }
                final DownloadLink link = this.createDownloadlink(url);
                link._setFilePackage(fp);
                if (StringUtils.containsIgnoreCase(url, "youtube.com/")) {
                    /* Collect trailers separately */
                    trailers.add(link);
                } else {
                    ret.add(link);
                }
            }
            /*
             * Additional mirror: Download iframe e.g. <iframe id="devideosrc-dl-12345678"
             * src="https://devideosrc.co/embed/download/tt123..."> It is treated like any other mirror so the hoster priority applies to it
             * too.
             */
            final String[] downloadIframes = br.getRegex("<iframe[^>]+src=\"(https?://[^\"]*/embed/download/[^\"]+)\"").getColumn(0);
            for (final String downloadIframe : downloadIframes) {
                if (!dupes.add(downloadIframe)) {
                    continue;
                }
                logger.info("Found download iframe mirror: " + downloadIframe);
                final DownloadLink link = this.createDownloadlink(downloadIframe);
                link._setFilePackage(fp);
                ret.add(link);
            }
            /* Apply the user's hoster priority to reduce the number of results. */
            final List<DownloadLink> prioritized = filterLinksByHosterPriority(ret);
            if (prioritized != ret) {
                final List<DownloadLink> copy = new ArrayList<DownloadLink>(prioritized);
                ret.clear();
                ret.addAll(copy);
            }
            if (ret.isEmpty() && numberofSkippedAds > 0 && trailers.size() > 0 && !allowReturnTrailerOnAdsOnly) {
                /* e.g. /18887-black-dog-stream-deutsch-kostenlos.html */
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            }
            if (ret.isEmpty() && trailers.size() > 0) {
                logger.info("Only trailers are available -> Returning them");
                ret.addAll(trailers);
            }
            if (ret.isEmpty() && numberofSkippedAds > 0) {
                /* Ads only -> Item is not downloadable -> Offline */
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
            }
        } else {
            addr_id = br.getRegex("Addr=([^<>\"\\&]*?)&").getMatch(0);
            final String url_name = new Regex(contenturl, "kino\\w\\.\\w+/Stream/([A-Za-z0-9\\-_]+)\\.html").getMatch(0);
            final String series_id = br.getRegex("SeriesID=(\\d+)").getMatch(0);
            String title = br.getRegex("<h1><span style=\"display: inline-block\">([^<>\"]*?)</span>").getMatch(0);
            title = Encoding.htmlDecode(title.trim());
            if (title == null) {
                title = url_name;
            }
            if (addr_id == null) {
                addr_id = url_name;
            }
            Browser br2 = br.cloneBrowser();
            br2.getHeaders().put("X-Requested-With", "XMLHttpRequest");
            if (br.containsHTML("id=\"SeasonSelection\"")) {
                if (series_id == null) {
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
                /* Crawl all Seasons | Episodes | Mirrors of a Series */
                final String[][] season_info_all = br2.getRegex("value=\"\\d+\" rel=\"([0-9,]+)\"[^>]*?>Staffel (\\d+)</option>").getMatches();
                int firstSeason = 0;
                int firstEpisode = 0;
                if (param.getSource() instanceof CrawledLink) {
                    CrawledLink crawledLink = (CrawledLink) param.getSource();
                    // TODO: Please display dialog here!
                    // firstSeason = crawledLink.getFirstSeason();
                    // firstEpisode = crawledLink.getFirstEpisode();
                }
                for (final String[] season : season_info_all) {
                    final String season_number = season[1];
                    int season_number_int = Integer.parseInt(season_number);
                    if (season_number_int < firstSeason) {
                        continue;
                    }
                    final String[] season_episodes = season[0].split(",");
                    for (final String episode : season_episodes) {
                        if (this.isAbort()) {
                            getLogger().info("Decryption aborted by user");
                            throw new InterruptedException();
                        }
                        if ((season_number_int == firstSeason) && (Integer.parseInt(episode) < firstEpisode)) {
                            continue;
                        }
                        /* Crawl Season --> Find episodes */
                        br2 = br.cloneBrowser();
                        br2.getHeaders().put("X-Requested-With", "XMLHttpRequest");
                        br2.getPage("/aGET/MirrorByEpisode/?Addr=" + addr_id + "&SeriesID=" + series_id + "&Season=" + season_number + "&Episode=" + episode);
                        /* Crawl Episode --> Find mirrors */
                        crawlMirrors(param, ret, br2, title, season_number, episode);
                    }
                }
            } else {
                /* Crawl all Mirrors of a movie */
                crawlMirrors(param, ret, br2, title, null, null);
            }
        }
        if (ret.isEmpty()) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        return ret;
    }

    /**
     * Applies the hoster priority setting: The first hoster of the user's priority list which is available is used and all other hosters
     * are ignored. Depending on the mirror crawl mode, either only its first link or all of its links are returned. If the user has no
     * priority list or none of the preferred hosters is available, all links are returned. The hoster is determined by the domain of the
     * link because the names shown on the website are only code names (Sirius, Polaris, ...).
     */
    private List<DownloadLink> filterLinksByHosterPriority(final List<DownloadLink> links) {
        final KinoxToConfig cfg = (KinoxToConfig) get(this.getConfigInterface());
        final String prioStr = cfg.getHosterPriorityString();
        final MirrorCrawlMode mode = cfg.getMirrorCrawlMode();
        final StringBuilder available = new StringBuilder();
        for (final DownloadLink link : links) {
            if (available.length() > 0) {
                available.append(", ");
            }
            available.append(Browser.getHost(link.getPluginPatternMatcher(), false));
        }
        logger.info("Hoster priority filter | Available links: " + links.size() + " [" + available + "] | Priority setting: '" + prioStr + "' | Mode: " + mode);
        if (StringUtils.isEmpty(prioStr)) {
            logger.info("No hoster priority set -> Returning all " + links.size() + " links");
            return links;
        }
        for (String prioHoster : prioStr.split(",")) {
            prioHoster = prioHoster.trim().toLowerCase(Locale.ROOT);
            if (prioHoster.isEmpty()) {
                continue;
            }
            final List<DownloadLink> matches = new ArrayList<DownloadLink>();
            for (final DownloadLink link : links) {
                final String host = Browser.getHost(link.getPluginPatternMatcher(), false);
                if (host == null) {
                    continue;
                }
                /* Match "voe" as well as "voe.sx" against the host "voe.sx" */
                final String hostLower = host.toLowerCase(Locale.ROOT);
                final String hostWithoutTld = hostLower.contains(".") ? hostLower.substring(0, hostLower.indexOf('.')) : hostLower;
                if (hostLower.equals(prioHoster) || hostWithoutTld.equals(prioHoster)) {
                    matches.add(link);
                }
            }
            if (matches.isEmpty()) {
                logger.info("Preferred hoster '" + prioHoster + "' is not available");
                continue;
            }
            logger.info("Preferred hoster '" + prioHoster + "' found | Matching links: " + matches.size());
            switch (mode) {
            case ALL_MATCHING:
                logger.info("Returning all " + matches.size() + " link(s) of hoster '" + prioHoster + "'");
                return matches;
            case FIRST_MATCHING:
            default:
                logger.info("Returning only the first link of hoster '" + prioHoster + "' | " + matches.get(0).getPluginPatternMatcher());
                return matches.subList(0, 1);
            }
        }
        logger.info("None of the preferred hosters is available -> Returning all " + links.size() + " links");
        return links;
    }

    private void crawlMirrors(final CryptedLink param, final List<DownloadLink> ret, Browser br2, String fpName, final String season_number, final String episode) throws Exception {
        final String[] mirrors = br2.getRegex("(<li id=\"Hoster_\\d+\".*?</div>\\s*</li>)").getColumn(0);
        if (mirrors == null || mirrors.length == 0) {
            getLogger().info("No mirrors found.");
            // throw new DecrypterException("Decrypter broken"); // Link doesn't always exist
            return;
        }
        final DecimalFormat df = new DecimalFormat("00");
        final FilePackage fp = FilePackage.getInstance();
        if (season_number != null && episode != null) {
            final int season_int = Integer.parseInt(season_number);
            final String season_formatted = "S" + df.format(season_int);
            fpName += " " + season_formatted;
        }
        fp.setName(fpName);
        for (final String mirror : mirrors) {
            /* Crawl Mirrors --> Find directlinks */
            if (this.isAbort()) {
                getLogger().info("Decryption aborted by user");
                throw new InterruptedException();
            }
            final String hoster_id = new Regex(mirror, "Hoster_(\\d+)").getMatch(0);
            String mirror_id = new Regex(mirror, "Mirror=(\\d+)").getMatch(0);
            if (mirror_id == null) {
                if (new Regex(mirror, "><b>Mirror</b>:[^<>]+1/1<br\\s*/\\s*>").matches()) {
                    /* Only 1 mirror available */
                    mirror_id = "1";
                } else {
                    // regex pattern needs updating..
                    logger.warning("Mirror regex pattern needs updating.");
                }
            }
            if (hoster_id == null || mirror_id == null) {
                return;
            }
            String geturl = "/aGET/Mirror/" + addr_id + "&Hoster=" + hoster_id + "&Mirror=" + mirror_id;
            if (season_number != null && episode != null) {
                geturl += "&Season=" + season_number + "&Episode=" + episode;
            }
            final Browser br3 = br.cloneBrowser();
            br3.getHeaders().put("X-Requested-With", "XMLHttpRequest");
            try {
                br3.getPage(geturl);
            } catch (IOException e) {
                sleep(2000, param);
                br3.getPage(geturl);
            }
            String finallink = PluginJSonUtils.getJson(br3, "Stream");
            if (finallink == null) {
                getLogger().info("Unable to determine a link for mirror.");
                return;
            }
            finallink = new Regex(finallink, "(?:href|src)\\s*=\\s*('|\"|)(.*?)\\1").getMatch(1);
            if (finallink.startsWith("/redirect")) {
                throw new DecrypterRetryException(RetryReason.CAPTCHA, "Unsupported captcha type");
            }
            final DownloadLink dl = createDownloadlink(Request.getLocation(finallink, br.getRequest()));
            if (season_number != null && episode != null) {
                dl.setProperty("fallback_filename", format(Locale.ROOT, "%sE%02d.mp4", fpName, Integer.parseInt(episode)));
            } else {
                dl.setProperty("fallback_filename", fpName + ".mp4");
            }
            fp.add(dl);
            ret.add(dl);
            distribute(dl);
        }
    }

    @Override
    public int getMaxConcurrentProcessingInstances() {
        /* 2026-12-09: Limited to 1 because each run can require a captcha. */
        return 1;
    }
}
