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

import java.awt.AlphaComposite;
import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Font;
import java.awt.FontMetrics;
import java.awt.Graphics2D;
import java.awt.Rectangle;
import java.awt.RenderingHints;
import java.awt.Shape;
import java.awt.geom.Ellipse2D;
import java.awt.geom.Line2D;
import java.awt.geom.Path2D;
import java.awt.geom.RoundRectangle2D;
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.File;
import java.io.IOException;
import java.text.DecimalFormat;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Random;
import java.util.EnumSet;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import javax.imageio.ImageIO;
import javax.xml.parsers.DocumentBuilderFactory;

import org.appwork.storage.JSonStorage;
import org.appwork.utils.Hash;
import org.appwork.utils.StringUtils;
import org.appwork.utils.encoding.Base64;
import org.jdownloader.captcha.v2.challenge.multiclickcaptcha.MultiClickCaptchaChallenge;
import org.jdownloader.captcha.v2.challenge.multiclickcaptcha.MultiClickedPoint;
import org.jdownloader.plugins.components.config.KinosToConfig;
import org.jdownloader.plugins.components.config.KinosToConfig.MirrorCrawlMode;
import org.jdownloader.plugins.config.PluginConfigInterface;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.Node;

import jd.PluginWrapper;
import jd.controlling.ProgressController;
import jd.http.Browser;
import jd.http.Request;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.parser.html.Form;
import jd.parser.html.InputField;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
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

@DecrypterPlugin(revision = "$Revision: 54378 $", interfaceVersion = 3, names = {}, urls = {})
public class KinosTo extends PluginForDecrypt {
    public KinosTo(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    /* Movies and series: e.g. /Stream/Funny_Farm-1.html */
    private static final Pattern TYPE_STREAM = Pattern.compile("/Stream/([\\w-]+)\\.html", Pattern.CASE_INSENSITIVE);

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        /*
         * All domains which serve the clone website (links like /Stream/Funny_Farm-1.html, same content, redirect captcha). Checked
         * 2026-12-09. The first one is the main domain. kinox.li is only a redirect to kinox.ae.
         */
        ret.add(new String[] { "kinos.to", "kinox.to", "kinoz.to", "kinox.ae", "kinox.li" });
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
            ret.add("https?://(?:[w0-9]*\\.)?" + buildHostsPatternPart(domains) + TYPE_STREAM.pattern());
        }
        return ret.toArray(new String[0]);
    }

    private String addr_id;

    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, ProgressController progress) throws Exception {
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final String contenturl = param.getCryptedUrl();
        br.getPage(contenturl);
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        addr_id = br.getRegex("Addr=([^<>\"\\&]*?)&").getMatch(0);
        final String url_name = new Regex(contenturl, TYPE_STREAM).getMatch(0);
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
        if (ret.isEmpty()) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        return ret;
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
        /* Step 1: Collect all mirrors: {hoster_id, mirror_id, hoster name} */
        final List<String[]> mirrorEntries = new ArrayList<String[]>();
        for (final String mirror : mirrors) {
            final String hoster_id = new Regex(mirror, "Hoster_(\\d+)").getMatch(0);
            final String hoster_name = new Regex(mirror, "class=\"Named\">([^<]*)<").getMatch(0);
            String mirror_id = new Regex(mirror, "Mirror=(\\d+)").getMatch(0);
            if (mirror_id == null) {
                if (new Regex(mirror, "><b>Mirror</b>:[^<>]+1/1<br\\s*/\\s*>").patternFind()) {
                    /* Only 1 mirror available */
                    mirror_id = "1";
                } else {
                    getLogger().warning("Mirror regex pattern needs updating. Hoster: " + hoster_name);
                }
            }
            if (hoster_id == null || mirror_id == null) {
                getLogger().warning("Skipping mirror because of missing IDs | hoster_id: " + hoster_id + " | mirror_id: " + mirror_id + " | hoster: " + hoster_name);
                continue;
            }
            mirrorEntries.add(new String[] { hoster_id, mirror_id, hoster_name != null ? Encoding.htmlDecode(hoster_name).trim() : null });
        }
        if (mirrorEntries.isEmpty()) {
            getLogger().warning("Failed to parse any of the " + mirrors.length + " mirrors");
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "No usable mirrors found");
        }
        /* Step 2: Reduce the mirrors to the ones the user prefers to keep the amount of captchas low. */
        final List<String[]> selectedMirrors = filterMirrorsByHosterPriority(mirrorEntries);
        getLogger().info("Going to crawl " + selectedMirrors.size() + " of " + mirrorEntries.size() + " mirrors");
        /* Step 3: Crawl the selected mirrors --> Find directlinks */
        for (final String[] mirrorEntry : selectedMirrors) {
            if (this.isAbort()) {
                getLogger().info("Decryption aborted by user");
                throw new InterruptedException();
            }
            final String hoster_id = mirrorEntry[0];
            final String mirror_id = mirrorEntry[1];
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
            final String finalurl;
            if (finallink.startsWith("/redirect")) {
                /* Redirect page protected by a multi step image click captcha -> Returns the URL of the real host. */
                finalurl = solveRedirectCaptcha(param, br3, Request.getLocation(finallink, br.getRequest()));
            } else {
                finalurl = Request.getLocation(finallink, br.getRequest());
            }
            final DownloadLink dl = createDownloadlink(finalurl);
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
    public Class<? extends PluginConfigInterface> getConfigInterface() {
        return KinosToConfig.class;
    }

    /**
     * Applies the hoster priority setting: The first hoster of the user's priority list which is available is used and all other hosters
     * are ignored. Depending on the mirror crawl mode, either only its first mirror or all of its mirrors are returned. If the user has no
     * priority list or none of the preferred hosters is available, all mirrors are returned.
     */
    private List<String[]> filterMirrorsByHosterPriority(final List<String[]> mirrorEntries) {
        final KinosToConfig cfg = (KinosToConfig) get(this.getConfigInterface());
        final String prioStr = cfg.getHosterPriorityString();
        final MirrorCrawlMode mode = cfg.getMirrorCrawlMode();
        final StringBuilder available = new StringBuilder();
        for (final String[] entry : mirrorEntries) {
            if (available.length() > 0) {
                available.append(", ");
            }
            available.append(entry[2]);
        }
        getLogger().info("Hoster priority filter | Available mirrors: " + mirrorEntries.size() + " [" + available + "] | Priority setting: '" + prioStr + "' | Mode: " + mode);
        if (StringUtils.isEmpty(prioStr)) {
            getLogger().info("No hoster priority set -> Returning all " + mirrorEntries.size() + " mirrors");
            return mirrorEntries;
        }
        for (String prioHoster : prioStr.split(",")) {
            prioHoster = prioHoster.trim().toLowerCase(Locale.ROOT);
            if (prioHoster.isEmpty()) {
                continue;
            }
            final List<String[]> matches = new ArrayList<String[]>();
            for (final String[] entry : mirrorEntries) {
                if (entry[2] == null) {
                    continue;
                }
                /* Match "vinovo" as well as "vinovo.to" against the hoster name "Vinovo.to" */
                final String name = entry[2].toLowerCase(Locale.ROOT);
                final String nameWithoutTld = name.contains(".") ? name.substring(0, name.indexOf('.')) : name;
                if (name.equals(prioHoster) || nameWithoutTld.equals(prioHoster)) {
                    matches.add(entry);
                }
            }
            if (matches.isEmpty()) {
                getLogger().info("Preferred hoster '" + prioHoster + "' is not available");
                continue;
            }
            getLogger().info("Preferred hoster '" + prioHoster + "' found | Matching mirrors: " + matches.size());
            switch (mode) {
            case ALL_MATCHING:
                getLogger().info("Returning all " + matches.size() + " mirror(s) of hoster '" + prioHoster + "'");
                return matches;
            case FIRST_MATCHING:
            default:
                getLogger().info("Returning only the first mirror of hoster '" + prioHoster + "' | hoster_id: " + matches.get(0)[0] + " | mirror_id: " + matches.get(0)[1]);
                return matches.subList(0, 1);
            }
        }
        getLogger().info("None of the preferred hosters is available -> Returning all " + mirrorEntries.size() + " mirrors");
        return mirrorEntries;
    }

    @Override
    public Set<CAPTCHA_TYPE> getExpectedCaptchaTypes() {
        /* Multi step image click captcha on /redirect/ pages, see solveRedirectCaptcha */
        return EnumSet.of(CAPTCHA_TYPE.IMAGE_MULTI_CLICK_CAPTCHA);
    }

    private static final int    CAPTCHA_MAX_STEPS   = 10;
    private static final int    CAPTCHA_TILE_SIZE   = 160;
    private static final int    CAPTCHA_TILE_GAP    = 10;
    /* Static values which the website only collects for bot detection. Taken from a real browser session. */
    private static final String CAPTCHA_FINGERPRINT = "0e09d9e8d330f8915667c447d3532a78282cc6f1cf48c3e02b86c9f56b6a01af";
    private static final String CAPTCHA_ENVIRONMENT = "{\"wd\":0,\"pl\":5,\"hl\":4,\"hb\":0}";

    /**
     * Solves the multi step image click captcha of a kinox "/redirect/..." page. Each step shows a few small SVG icons and asks the user to
     * click specific ones. A wrong answer restarts the whole process. Returns the URL the redirect page finally points to.
     */
    private String solveRedirectCaptcha(final CryptedLink param, final Browser sourceBrowser, final String redirectUrl) throws Exception {
        final Browser brc = sourceBrowser.cloneBrowser();
        brc.setFollowRedirects(false);
        brc.getPage(redirectUrl);
        /* Step number shown on the page ("Schritt 2 von 3") of the first captcha page, -1 = unknown */
        int startPageStep = -1;
        int interstitialReloads = 0;
        /* Step number of the previously answered captcha page, -1 = no answer submitted yet or unknown */
        int lastAnsweredPageStep = -1;
        boolean answerPending = false;
        for (int step = 1; step <= CAPTCHA_MAX_STEPS; step++) {
            final String location = brc.getRedirectLocation();
            if (location != null) {
                if (answerPending) {
                    /* Redirect to the host after the last answer -> All answers were correct. */
                    logger.info("Captcha solved | Marking last challenge response as valid");
                    validateLastChallengeResponse();
                }
                return Request.getLocation(location, brc.getRequest());
            }
            final String html = brc.getRequest().getHtmlCode();
            final String instruction = new Regex(html, "<h3>(.*?)</h3>").getMatch(0);
            if (instruction == null) {
                if (StringUtils.containsIgnoreCase(html, "IP Blocked")) {
                    /* The server answers with a plain text page "IP Blocked." (HTTP 200, Cloudflare) */
                    logger.warning("Our IP is blocked by the website | " + brc.getURL());
                    throw new DecrypterRetryException(RetryReason.IP, "IP blocked by " + brc.getHost());
                }
                if (StringUtils.containsIgnoreCase(html, "checking your request") && interstitialReloads < 5) {
                    /*
                     * Interstitial page ("Please wait, checking your request...") whose (obfuscated) script only does
                     * window.location.reload() after 100ms -> Do the same: Request the same URL again to get the real captcha page.
                     */
                    interstitialReloads++;
                    logger.info("Interstitial page -> Reloading (" + interstitialReloads + "/5) | " + brc.getURL());
                    sleep(500, param);
                    brc.getPage(brc.getURL());
                    /* Not a captcha step */
                    step--;
                    continue;
                }
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Unknown redirect page");
            }
            final String explain = Encoding.htmlDecode(instruction).trim();
            /*
             * Parse "Schritt X von Y": If the page goes back to a lower step than the one we started with, our last answer was wrong and
             * the server restarted the captcha -> Abort instead of asking the user again and again.
             */
            final Regex pageStepRegex = new Regex(explain, "(?i)Schritt\\s*(\\d+)\\s*(?:von|/)\\s*(\\d+)");
            if (pageStepRegex.patternFind()) {
                final int pageStep = Integer.parseInt(pageStepRegex.getMatch(0));
                final int pageStepsTotal = Integer.parseInt(pageStepRegex.getMatch(1));
                logger.info("Captcha page step: " + pageStep + "/" + pageStepsTotal + " | Start step: " + startPageStep);
                if (startPageStep == -1) {
                    startPageStep = pageStep;
                } else if (pageStep < startPageStep) {
                    logger.warning("Captcha went back to step " + pageStep + " which is lower than start step " + startPageStep + " -> Previous answer was wrong");
                    invalidateLastChallengeResponse();
                    throw new PluginException(LinkStatus.ERROR_CAPTCHA, "Captcha restarted: Step " + pageStep + " < start step " + startPageStep);
                }
                if (answerPending && pageStep > lastAnsweredPageStep) {
                    /* Server advanced to the next step -> Our previous answer was accepted. */
                    logger.info("Step " + lastAnsweredPageStep + " -> " + pageStep + " | Marking last challenge response as valid");
                    validateLastChallengeResponse();
                }
                lastAnsweredPageStep = pageStep;
            } else {
                logger.info("Failed to find step number in text: " + explain);
                lastAnsweredPageStep = -1;
            }
            answerPending = false;
            /* Collect icons grouped by row: Each row is one <div class="sr_..."> element. */
            final String[] rowsHtml = html.split("class=\"sr_[^\"]*\"");
            final List<List<String[]>> rows = new ArrayList<List<String[]>>();
            int tileCount = 0;
            for (int i = 1; i < rowsHtml.length; i++) {
                final String[][] icons = new Regex(rowsHtml[i], "data-id=\"([^\"]+)\"[^>]*><img src=\"data:image/svg\\+xml;base64,([^\"]+)\"").getMatches();
                if (icons.length == 0) {
                    continue;
                }
                final List<String[]> row = new ArrayList<String[]>();
                for (final String[] icon : icons) {
                    row.add(icon);
                    tileCount++;
                }
                rows.add(row);
            }
            if (tileCount == 0) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to find captcha images");
            }
            final Map<String, Rectangle> tileAreas = new LinkedHashMap<String, Rectangle>();
            final File captchaFile = renderCaptchaImage(rows, tileAreas);
            /*
             * minClicks / maxClicks logic: If the text names the icons to click ("Bitte klicke auf einen Roboter und ein Herz"), the amount
             * of named icons is the exact amount of required clicks -> minClicks == maxClicks (here: 2). If the amount cannot be read from
             * the text ("Bitte waehle alles aus, was kein Auto ist"), at least one icon has to be selected (minClicks = 1) and the upper
             * limit is unknown (maxClicks = -1 = unlimited). Exception: If there are only two images, exactly one of them is correct ->
             * minClicks == maxClicks == 1.
             */
            int minClicks = 1;
            int maxClicks = -1;
            final String requested = new Regex(explain, "(?i)klicke auf (.+?)\\s*(?:,\\s*um\\b|:|$)").getMatch(0);
            if (requested != null) {
                final int amount = requested.split("\\s*(?:,|\\bund\\b)\\s*").length;
                minClicks = amount;
                maxClicks = amount;
                logger.info("Captcha step " + step + " | Found maxClicks in text: " + maxClicks + " | Requested icons: '" + requested + "'");
            } else if (tileCount == 2) {
                /* "Select all that are not X" with only two images: One of them is X, so exactly one image is correct. */
                minClicks = 1;
                maxClicks = 1;
                logger.info("Captcha step " + step + " | maxClicks not found in text but only 2 images -> Exactly 1 click: minClicks: " + minClicks + " | maxClicks: " + maxClicks + " | Text: " + explain);
            } else {
                logger.info("Captcha step " + step + " | maxClicks not found in text -> Using minClicks: " + minClicks + " and unlimited maxClicks | Text: " + explain);
            }
            logger.info("Captcha step " + step + " | Tiles: " + tileCount + " | minClicks: " + minClicks + " | maxClicks: " + maxClicks + " | Explain: " + explain);
            final MultiClickCaptchaChallenge challenge = new MultiClickCaptchaChallenge(captchaFile, explain, this, minClicks, maxClicks);
            final MultiClickedPoint clicks = handleCaptchaChallenge(challenge);
            if (clicks == null) {
                throw new PluginException(LinkStatus.ERROR_CAPTCHA);
            }
            /* Convert click positions to icon IDs. The same icon clicked multiple times counts once. */
            final Set<String> selected = new LinkedHashSet<String>();
            for (int i = 0; i < clicks.getX().length; i++) {
                for (final Map.Entry<String, Rectangle> entry : tileAreas.entrySet()) {
                    if (entry.getValue().contains(clicks.getX()[i], clicks.getY()[i])) {
                        selected.add(entry.getKey());
                        break;
                    }
                }
            }
            if (selected.isEmpty()) {
                throw new PluginException(LinkStatus.ERROR_CAPTCHA);
            }
            final Form form = brc.getForm(0);
            if (form == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Captcha form not found");
            }
            fillCaptchaForm(form, html, selected, clicks.getX().length);
            brc.submitForm(form);
            answerPending = true;
        }
        throw new PluginException(LinkStatus.ERROR_CAPTCHA);
    }

    private InputField findCaptchaField(final Form form, final String prefix) {
        final List<InputField> fields = form.getInputFields("^" + prefix + ".+", null);
        return fields.isEmpty() ? null : fields.get(0);
    }

    /**
     * The website hides its scripts: Each one is stored as var key="...",hex="..." and XOR-decrypted in the browser with the repeating key.
     * Returns all decrypted scripts as one text.
     */
    private String decodeObfuscatedScripts(final String html) {
        final StringBuilder sb = new StringBuilder();
        final String[][] scripts = new Regex(html, "var \\w+=\"([^\"]+)\",\\w+=\"([0-9a-f]+)\"").getMatches();
        for (final String[] script : scripts) {
            final String key = script[0];
            final String hex = script[1];
            for (int i = 0; i + 1 < hex.length(); i += 2) {
                sb.append((char) (Integer.parseInt(hex.substring(i, i + 2), 16) ^ key.charAt((i / 2) % key.length())));
            }
            sb.append('\n');
        }
        return sb.toString();
    }

    /** Fills the dynamically named hidden fields (proof of work, fake interaction data, fingerprint, selected icons). */
    private void fillCaptchaForm(final Form form, final String html, final Set<String> selected, final int clickCount) throws Exception {
        final InputField pc = findCaptchaField(form, "pc_");
        final InputField pn = findCaptchaField(form, "pn_");
        final InputField ix = findCaptchaField(form, "ix_");
        final InputField ev = findCaptchaField(form, "ev_");
        final InputField fp = findCaptchaField(form, "fp_");
        final InputField ch = findCaptchaField(form, "ch_");
        if (pc == null || pn == null || ix == null || ev == null || fp == null || ch == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Captcha form fields missing");
        }
        /* Proof of work: Find nonce so that sha256(challenge + nonce) starts with <difficulty> zeros. */
        /* The proof of work settings are only visible inside the XOR encrypted scripts of the page. */
        final String scripts = decodeObfuscatedScripts(html);
        final String difficultyStr = new Regex(scripts, "_df=(\\d+)").getMatch(0);
        if (difficultyStr == null) {
            logger.warning("Failed to find proof of work difficulty -> Assuming 0");
        }
        final int difficulty = difficultyStr != null ? Integer.parseInt(difficultyStr) : 0;
        final String nibbleLimitStr = new Regex(scripts, "_nl=(\\d+)").getMatch(0);
        logger.info("Proof of work | difficulty: " + difficulty + " | nibble limit: " + nibbleLimitStr);
        final int nibbleLimit = nibbleLimitStr != null ? Integer.parseInt(nibbleLimitStr) : 0;
        final StringBuilder zeros = new StringBuilder();
        for (int i = 0; i < difficulty; i++) {
            zeros.append('0');
        }
        long nonce = 0;
        while (true) {
            final String hash = Hash.getSHA256(pc.getValue() + nonce);
            if (hash.startsWith(zeros.toString())) {
                if (nibbleLimit <= 0 || Integer.parseInt(hash.substring(difficulty, difficulty + 1), 16) <= nibbleLimit) {
                    break;
                }
            }
            nonce++;
            if (this.isAbort()) {
                throw new InterruptedException();
            }
        }
        pn.setValue(Long.toString(nonce));
        /* Fake mouse/touch activity data */
        final Random random = new Random();
        final long now = System.currentTimeMillis();
        final List<Long> timestamps = new ArrayList<Long>();
        long ts = now - 1000 - random.nextInt(1500);
        for (int i = 0; i < 20; i++) {
            ts += 8 + random.nextInt(60);
            timestamps.add(ts);
        }
        final Map<String, Object> interaction = new LinkedHashMap<String, Object>();
        interaction.put("m", 150 + random.nextInt(150));
        interaction.put("c", Math.max(1, clickCount));
        interaction.put("t", timestamps);
        interaction.put("d", 500 + random.nextInt(1000));
        interaction.put("f", 20 + random.nextInt(800));
        ix.setValue(JSonStorage.serializeToJson(interaction));
        ev.setValue(CAPTCHA_ENVIRONMENT);
        fp.setValue(CAPTCHA_FINGERPRINT);
        final StringBuilder sb = new StringBuilder();
        for (final String id : selected) {
            if (sb.length() > 0) {
                sb.append(",");
            }
            sb.append(id);
        }
        ch.setValue(sb.toString());
        /* The submit button (disabled in HTML until the proof of work is done) is part of the request a browser sends. */
        final InputField submit = findCaptchaField(form, "s_");
        if (submit != null) {
            form.setPreferredSubmit(submit);
        }
    }

    /** Draws all icons into one image (one line per row, centered) and remembers the area of each icon. */
    private File renderCaptchaImage(final List<List<String[]>> rows, final Map<String, Rectangle> tileAreas) throws Exception {
        int maxPerRow = 0;
        for (final List<String[]> row : rows) {
            maxPerRow = Math.max(maxPerRow, row.size());
        }
        final int width = maxPerRow * CAPTCHA_TILE_SIZE + (maxPerRow + 1) * CAPTCHA_TILE_GAP;
        final int height = rows.size() * CAPTCHA_TILE_SIZE + (rows.size() + 1) * CAPTCHA_TILE_GAP;
        final BufferedImage image = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB);
        final Graphics2D g = image.createGraphics();
        try {
            g.setColor(Color.WHITE);
            g.fillRect(0, 0, width, height);
            g.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
            for (int r = 0; r < rows.size(); r++) {
                final List<String[]> row = rows.get(r);
                final int rowWidth = row.size() * CAPTCHA_TILE_SIZE + (row.size() - 1) * CAPTCHA_TILE_GAP;
                final int startX = (width - rowWidth) / 2;
                final int y = CAPTCHA_TILE_GAP + r * (CAPTCHA_TILE_SIZE + CAPTCHA_TILE_GAP);
                for (int c = 0; c < row.size(); c++) {
                    final int x = startX + c * (CAPTCHA_TILE_SIZE + CAPTCHA_TILE_GAP);
                    final Graphics2D tileGraphics = (Graphics2D) g.create();
                    try {
                        tileGraphics.translate(x, y);
                        tileGraphics.scale(CAPTCHA_TILE_SIZE / 80d, CAPTCHA_TILE_SIZE / 80d);
                        drawSvg(tileGraphics, Base64.decode(row.get(c)[1]));
                    } finally {
                        tileGraphics.dispose();
                    }
                    tileAreas.put(row.get(c)[0], new Rectangle(x, y, CAPTCHA_TILE_SIZE, CAPTCHA_TILE_SIZE));
                }
            }
        } finally {
            g.dispose();
        }
        final File output = this.getLocalCaptchaFile(".png");
        ImageIO.write(image, "png", output);
        return output;
    }

    /**
     * Minimal SVG renderer: Supports g, rect, circle, ellipse, line, polyline, polygon, path and text (digits/letters in captchas are
     * usually drawn as text). Unsupported elements are logged because they would be missing in the captcha image.
     */
    private void drawSvg(final Graphics2D g, final byte[] svg) throws Exception {
        final DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
        factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
        final Document doc = factory.newDocumentBuilder().parse(new ByteArrayInputStream(svg));
        drawSvgChildren(g, doc.getDocumentElement());
    }

    private void drawSvgChildren(final Graphics2D g, final Element parent) {
        for (Node node = parent.getFirstChild(); node != null; node = node.getNextSibling()) {
            if (!(node instanceof Element)) {
                continue;
            }
            final Element e = (Element) node;
            final String tag = e.getTagName();
            if ("defs".equals(tag) || "title".equals(tag) || "desc".equals(tag) || "metadata".equals(tag)) {
                continue;
            }
            final Graphics2D eg = (Graphics2D) g.create();
            try {
                /* Transform list e.g. "translate(40,40) rotate(-10) scale(0.98) translate(-40,-40)" */
                final Matcher m = Pattern.compile("(\\w+)\\(([^)]*)\\)").matcher(e.getAttribute("transform"));
                while (m.find()) {
                    final String[] a = m.group(2).trim().split("[\\s,]+");
                    final String op = m.group(1);
                    if ("translate".equals(op)) {
                        eg.translate(Double.parseDouble(a[0]), a.length > 1 ? Double.parseDouble(a[1]) : 0);
                    } else if ("rotate".equals(op)) {
                        eg.rotate(Math.toRadians(Double.parseDouble(a[0])));
                    } else if ("scale".equals(op)) {
                        eg.scale(Double.parseDouble(a[0]), a.length > 1 ? Double.parseDouble(a[1]) : Double.parseDouble(a[0]));
                    } else {
                        logger.warning("Unsupported SVG transform: " + op);
                    }
                }
                for (final String unsupported : new String[] { "style", "filter", "clip-path", "mask", "stroke-dasharray", "fill-opacity", "stroke-opacity", "font-style", "textLength", "letter-spacing" }) {
                    if (e.hasAttribute(unsupported)) {
                        logger.warning("Unsupported SVG attribute ignored on <" + tag + ">: " + unsupported + "=\"" + e.getAttribute(unsupported) + "\"");
                    }
                }
                eg.setComposite(AlphaComposite.getInstance(AlphaComposite.SRC_OVER, (float) svgNum(e, "opacity", 1)));
                if ("g".equals(tag)) {
                    drawSvgChildren(eg, e);
                    continue;
                }
                if ("text".equals(tag)) {
                    drawSvgText(eg, e);
                    continue;
                }
                final Shape shape = createSvgShape(e);
                if (shape == null) {
                    logger.warning("Unsupported SVG element: <" + tag + ">");
                    continue;
                }
                /* SVG default fill is black, "none" disables it. */
                final String fillAttr = svgAttr(e, "fill");
                final Color fill = svgColor(fillAttr != null ? fillAttr : "#000000");
                if (fill != null) {
                    eg.setColor(fill);
                    eg.fill(shape);
                }
                final String strokeAttr = svgAttr(e, "stroke");
                final Color stroke = strokeAttr != null ? svgColor(strokeAttr) : null;
                if (stroke != null) {
                    eg.setColor(stroke);
                    final String linecap = svgAttr(e, "stroke-linecap");
                    final int cap = "round".equals(linecap) ? BasicStroke.CAP_ROUND : ("square".equals(linecap) ? BasicStroke.CAP_SQUARE : BasicStroke.CAP_BUTT);
                    final String strokeWidth = svgAttr(e, "stroke-width");
                    eg.setStroke(new BasicStroke(strokeWidth != null ? Float.parseFloat(strokeWidth) : 1f, cap, BasicStroke.JOIN_MITER));
                    eg.draw(shape);
                }
            } catch (final RuntimeException ex) {
                /* e.g. unexpected number format: The element is missing in the image but the rest is still drawn. */
                logger.warning("Failed to draw SVG element <" + tag + "> (" + e.getAttribute("x") + "," + e.getAttribute("y") + "): " + ex);
            } finally {
                eg.dispose();
            }
        }
    }

    private Shape createSvgShape(final Element e) {
        final String tag = e.getTagName();
        if ("rect".equals(tag)) {
            final double rx = svgNum(e, "rx", 0);
            return new RoundRectangle2D.Double(svgNum(e, "x", 0), svgNum(e, "y", 0), svgNum(e, "width", 0), svgNum(e, "height", 0), rx * 2, rx * 2);
        } else if ("circle".equals(tag)) {
            final double r = svgNum(e, "r", 0);
            return new Ellipse2D.Double(svgNum(e, "cx", 0) - r, svgNum(e, "cy", 0) - r, r * 2, r * 2);
        } else if ("ellipse".equals(tag)) {
            final double rx = svgNum(e, "rx", 0);
            final double ry = svgNum(e, "ry", 0);
            return new Ellipse2D.Double(svgNum(e, "cx", 0) - rx, svgNum(e, "cy", 0) - ry, rx * 2, ry * 2);
        } else if ("line".equals(tag)) {
            return new Line2D.Double(svgNum(e, "x1", 0), svgNum(e, "y1", 0), svgNum(e, "x2", 0), svgNum(e, "y2", 0));
        } else if ("polygon".equals(tag) || "polyline".equals(tag)) {
            final String[] pts = e.getAttribute("points").trim().split("[\\s,]+");
            final Path2D.Double path = new Path2D.Double();
            for (int i = 0; i + 1 < pts.length; i += 2) {
                final double x = Double.parseDouble(pts[i]);
                final double y = Double.parseDouble(pts[i + 1]);
                if (i == 0) {
                    path.moveTo(x, y);
                } else {
                    path.lineTo(x, y);
                }
            }
            if ("polygon".equals(tag)) {
                path.closePath();
            }
            return path;
        } else if ("path".equals(tag)) {
            final String d = e.getAttribute("d");
            final String unsupportedCommands = d.replaceAll("[MmLlHhVvCcSsQqTtAaZz0-9eE.,+\\-\\s]", "");
            if (!unsupportedCommands.isEmpty()) {
                logger.warning("Unsupported SVG path characters ignored: '" + unsupportedCommands + "' | d=" + d);
            }
            return parseSvgPath(d);
        }
        return null;
    }

    /** Draws a SVG text element (supports x, y, font-size, font-family, font-weight, text-anchor and a vertically centered baseline). */
    private void drawSvgText(final Graphics2D g, final Element e) {
        final String text = e.getTextContent().trim();
        if (text.isEmpty()) {
            return;
        }
        final String sizeAttr = svgAttr(e, "font-size");
        final float size = sizeAttr != null ? Float.parseFloat(sizeAttr.replaceAll("[^0-9.]", "")) : 16f;
        String family = svgAttr(e, "font-family");
        if (family == null) {
            family = Font.SANS_SERIF;
        } else {
            family = family.split(",")[0].replace("'", "").replace("\"", "").trim();
            if ("monospace".equalsIgnoreCase(family)) {
                family = Font.MONOSPACED;
            } else if ("serif".equalsIgnoreCase(family)) {
                family = Font.SERIF;
            } else if ("sans-serif".equalsIgnoreCase(family)) {
                family = Font.SANS_SERIF;
            }
        }
        final String weight = svgAttr(e, "font-weight");
        final boolean bold = weight != null && ("bold".equalsIgnoreCase(weight) || (weight.matches("\\d+") && Integer.parseInt(weight) >= 600));
        g.setFont(new Font(family, bold ? Font.BOLD : Font.PLAIN, 1).deriveFont(size));
        final FontMetrics fm = g.getFontMetrics();
        double x = svgNum(e, "x", 0);
        double y = svgNum(e, "y", 0);
        final String anchor = svgAttr(e, "text-anchor");
        if ("middle".equals(anchor)) {
            x -= fm.stringWidth(text) / 2.0;
        } else if ("end".equals(anchor)) {
            x -= fm.stringWidth(text);
        }
        final String baseline = svgAttr(e, "dominant-baseline") != null ? svgAttr(e, "dominant-baseline") : svgAttr(e, "alignment-baseline");
        if ("middle".equals(baseline) || "central".equals(baseline)) {
            y += (fm.getAscent() - fm.getDescent()) / 2.0;
        }
        final String fillAttr = svgAttr(e, "fill");
        final Color fill = svgColor(fillAttr != null ? fillAttr : "#000000");
        if (fill != null) {
            g.setColor(fill);
            g.drawString(text, (float) x, (float) y);
        }
    }

    /** Returns the value of an attribute of the element or - if missing - of its closest ancestor (inheritable attributes), else null. */
    private static String svgAttr(final Element e, final String name) {
        Node node = e;
        while (node instanceof Element) {
            if (((Element) node).hasAttribute(name)) {
                return ((Element) node).getAttribute(name);
            }
            node = node.getParentNode();
        }
        return null;
    }

    private static double svgNum(final Element e, final String attribute, final double fallback) {
        return e.hasAttribute(attribute) ? Double.parseDouble(e.getAttribute(attribute)) : fallback;
    }

    /** Returns the color of a SVG color value (#rgb or #rrggbb) or null for "none". */
    private Color svgColor(final String value) {
        final String v = value.trim();
        if (v.isEmpty() || "none".equalsIgnoreCase(v) || "transparent".equalsIgnoreCase(v)) {
            return null;
        }
        if (v.matches("#[0-9a-fA-F]{3}")) {
            return Color.decode("#" + v.charAt(1) + v.charAt(1) + v.charAt(2) + v.charAt(2) + v.charAt(3) + v.charAt(3));
        } else if (v.matches("#[0-9a-fA-F]{6}")) {
            return Color.decode(v);
        }
        final String[] rgb = new Regex(v, "(?i)^rgb\\(\\s*(\\d+)\\s*,\\s*(\\d+)\\s*,\\s*(\\d+)\\s*\\)$").getRow(0);
        if (rgb != null) {
            return new Color(Integer.parseInt(rgb[0]), Integer.parseInt(rgb[1]), Integer.parseInt(rgb[2]));
        }
        /* e.g. url(#gradient) or a color name */
        logger.warning("Unsupported SVG color (not drawn): " + v);
        return null;
    }

    /** Supports the SVG path commands M, L, H, V, C, S, Q, T, A, Z (absolute and relative). */
    private static Path2D parseSvgPath(final String d) {
        final Path2D.Double path = new Path2D.Double();
        final Matcher m = Pattern.compile("([MmLlHhVvCcSsQqTtAaZz])|(-?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?)").matcher(d);
        /* Split into commands with their numbers */
        final List<Character> commands = new ArrayList<Character>();
        final List<List<Double>> arguments = new ArrayList<List<Double>>();
        while (m.find()) {
            if (m.group(1) != null) {
                commands.add(m.group(1).charAt(0));
                arguments.add(new ArrayList<Double>());
            } else {
                arguments.get(arguments.size() - 1).add(Double.parseDouble(m.group(2)));
            }
        }
        double curX = 0, curY = 0, startX = 0, startY = 0;
        /* Last control point for S and T (reflection) */
        double ctrlX = 0, ctrlY = 0;
        char lastCommand = 0;
        for (int c = 0; c < commands.size(); c++) {
            final char raw = commands.get(c);
            final char cmd = Character.toUpperCase(raw);
            final boolean rel = Character.isLowerCase(raw);
            final List<Double> v = arguments.get(c);
            if (cmd == 'Z') {
                path.closePath();
                curX = startX;
                curY = startY;
                lastCommand = cmd;
                continue;
            }
            final int n = cmd == 'M' || cmd == 'L' || cmd == 'T' ? 2 : cmd == 'H' || cmd == 'V' ? 1 : cmd == 'C' ? 6 : cmd == 'S' || cmd == 'Q' ? 4 : 7;
            for (int i = 0; i + n <= v.size(); i += n) {
                final double ox = rel ? curX : 0;
                final double oy = rel ? curY : 0;
                switch (cmd) {
                case 'M':
                    curX = ox + v.get(i);
                    curY = oy + v.get(i + 1);
                    if (i == 0) {
                        path.moveTo(curX, curY);
                        startX = curX;
                        startY = curY;
                    } else {
                        /* Further pairs after a moveto are implicit lineto commands */
                        path.lineTo(curX, curY);
                    }
                    break;
                case 'L':
                    curX = ox + v.get(i);
                    curY = oy + v.get(i + 1);
                    path.lineTo(curX, curY);
                    break;
                case 'H':
                    curX = ox + v.get(i);
                    path.lineTo(curX, curY);
                    break;
                case 'V':
                    curY = oy + v.get(i);
                    path.lineTo(curX, curY);
                    break;
                case 'C': {
                    ctrlX = ox + v.get(i + 2);
                    ctrlY = oy + v.get(i + 3);
                    path.curveTo(ox + v.get(i), oy + v.get(i + 1), ctrlX, ctrlY, ox + v.get(i + 4), oy + v.get(i + 5));
                    curX = ox + v.get(i + 4);
                    curY = oy + v.get(i + 5);
                    break;
                }
                case 'S': {
                    final boolean prevCubic = lastCommand == 'C' || lastCommand == 'S';
                    final double x1 = prevCubic ? 2 * curX - ctrlX : curX;
                    final double y1 = prevCubic ? 2 * curY - ctrlY : curY;
                    ctrlX = ox + v.get(i);
                    ctrlY = oy + v.get(i + 1);
                    path.curveTo(x1, y1, ctrlX, ctrlY, ox + v.get(i + 2), oy + v.get(i + 3));
                    curX = ox + v.get(i + 2);
                    curY = oy + v.get(i + 3);
                    break;
                }
                case 'Q':
                    ctrlX = ox + v.get(i);
                    ctrlY = oy + v.get(i + 1);
                    path.quadTo(ctrlX, ctrlY, ox + v.get(i + 2), oy + v.get(i + 3));
                    curX = ox + v.get(i + 2);
                    curY = oy + v.get(i + 3);
                    break;
                case 'T': {
                    final boolean prevQuad = lastCommand == 'Q' || lastCommand == 'T';
                    ctrlX = prevQuad ? 2 * curX - ctrlX : curX;
                    ctrlY = prevQuad ? 2 * curY - ctrlY : curY;
                    path.quadTo(ctrlX, ctrlY, ox + v.get(i), oy + v.get(i + 1));
                    curX = ox + v.get(i);
                    curY = oy + v.get(i + 1);
                    break;
                }
                case 'A': {
                    final double endX = ox + v.get(i + 5);
                    final double endY = oy + v.get(i + 6);
                    appendSvgArc(path, curX, curY, v.get(i), v.get(i + 1), v.get(i + 2), v.get(i + 3) != 0, v.get(i + 4) != 0, endX, endY);
                    curX = endX;
                    curY = endY;
                    break;
                }
                default:
                    break;
                }
                lastCommand = cmd;
            }
        }
        return path;
    }

    /** Appends a SVG elliptical arc (endpoint parameterization) as cubic bezier curves, see SVG implementation notes F.6.5. */
    private static void appendSvgArc(final Path2D.Double path, final double x1, final double y1, double rx, double ry, final double rotationDegrees, final boolean largeArc, final boolean sweep, final double x2, final double y2) {
        if (x1 == x2 && y1 == y2) {
            return;
        }
        rx = Math.abs(rx);
        ry = Math.abs(ry);
        if (rx == 0 || ry == 0) {
            path.lineTo(x2, y2);
            return;
        }
        final double phi = Math.toRadians(rotationDegrees);
        final double cosPhi = Math.cos(phi);
        final double sinPhi = Math.sin(phi);
        final double dx = (x1 - x2) / 2;
        final double dy = (y1 - y2) / 2;
        final double x1p = cosPhi * dx + sinPhi * dy;
        final double y1p = -sinPhi * dx + cosPhi * dy;
        /* Scale up radii if they are too small to reach the end point */
        final double lambda = (x1p * x1p) / (rx * rx) + (y1p * y1p) / (ry * ry);
        if (lambda > 1) {
            rx *= Math.sqrt(lambda);
            ry *= Math.sqrt(lambda);
        }
        final double numerator = rx * rx * ry * ry - rx * rx * y1p * y1p - ry * ry * x1p * x1p;
        final double denominator = rx * rx * y1p * y1p + ry * ry * x1p * x1p;
        final double coef = (largeArc == sweep ? -1 : 1) * Math.sqrt(Math.max(0, numerator / denominator));
        final double cxp = coef * rx * y1p / ry;
        final double cyp = -coef * ry * x1p / rx;
        final double cx = cosPhi * cxp - sinPhi * cyp + (x1 + x2) / 2;
        final double cy = sinPhi * cxp + cosPhi * cyp + (y1 + y2) / 2;
        final double theta1 = Math.atan2((y1p - cyp) / ry, (x1p - cxp) / rx);
        final double theta2 = Math.atan2((-y1p - cyp) / ry, (-x1p - cxp) / rx);
        double delta = theta2 - theta1;
        if (sweep && delta < 0) {
            delta += 2 * Math.PI;
        } else if (!sweep && delta > 0) {
            delta -= 2 * Math.PI;
        }
        final int segments = (int) Math.ceil(Math.abs(delta) / (Math.PI / 2) - 1e-9);
        final double step = delta / segments;
        final double t = 4d / 3d * Math.tan(step / 4);
        for (int i = 0; i < segments; i++) {
            final double a1 = theta1 + i * step;
            final double a2 = a1 + step;
            final double[] p = { Math.cos(a1), Math.sin(a1), Math.cos(a1) - t * Math.sin(a1), Math.sin(a1) + t * Math.cos(a1), Math.cos(a2) + t * Math.sin(a2), Math.sin(a2) - t * Math.cos(a2), Math.cos(a2), Math.sin(a2) };
            final double[] out = new double[6];
            for (int k = 0; k < 3; k++) {
                final double ux = p[2 + k * 2];
                final double uy = p[3 + k * 2];
                out[k * 2] = cx + rx * ux * cosPhi - ry * uy * sinPhi;
                out[k * 2 + 1] = cy + rx * ux * sinPhi + ry * uy * cosPhi;
            }
            path.curveTo(out[0], out[1], out[2], out[3], out[4], out[5]);
        }
    }

    @Override
    public int getMaxConcurrentProcessingInstances() {
        /*
         * 2026-12-09: Set to max 1 since this plugin can request a lot of captchas: up to 10 per mirror and one link can contain 10+
         * mirrors
         */
        return 1;
    }
}
