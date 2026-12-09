//jDownloader - Downloadmanager
//Copyright (C) 2012  JD-Team support@jdownloader.org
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

import java.io.IOException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

import org.appwork.storage.JSonStorage;
import org.appwork.storage.TypeRef;
import org.appwork.utils.Regex;
import org.appwork.utils.StringUtils;
import org.appwork.utils.encoding.Base64;
import org.jdownloader.captcha.v2.challenge.altcha.CaptchaHelperCrawlerPluginAltcha;
import org.jdownloader.captcha.v2.challenge.cloudflareturnstile.AbstractCloudflareTurnstileCaptcha;
import org.jdownloader.captcha.v2.challenge.cloudflareturnstile.CaptchaHelperCrawlerPluginCloudflareTurnstile;
import org.jdownloader.captcha.v2.challenge.recaptcha.v2.AbstractRecaptchaV2;
import org.jdownloader.captcha.v2.challenge.recaptcha.v2.CaptchaHelperCrawlerPluginRecaptchaV2;
import org.jdownloader.plugins.components.config.SerienStreamToConfig;
import org.jdownloader.plugins.components.config.SerienStreamToConfig.SeasonCrawlMode;
import org.jdownloader.plugins.config.PluginConfigInterface;
import org.jdownloader.plugins.controller.PluginClassLoader;
import org.jdownloader.plugins.controller.PluginClassLoader.PluginClassLoaderChild;

import jd.PluginWrapper;
import jd.controlling.ProgressController;
import jd.gui.UserIO;
import jd.http.Browser;
import jd.nutils.encoding.Encoding;
import jd.parser.html.Form;
import jd.parser.html.Form.MethodType;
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

@DecrypterPlugin(revision = "$Revision: 54289 $", interfaceVersion = 3, names = {}, urls = {})
public class SerienStreamTo extends PluginForDecrypt {
    @SuppressWarnings("deprecation")
    public SerienStreamTo(final PluginWrapper wrapper) {
        super(wrapper);
    }

    /**
     * Path patterns down below <br>
     * Marked as old: aniworld urls, formerly also used for serienstream <br>
     * Marked as new: serienstream urls new 2026-01-29 <br>
     * This plugin is preferably used by german users so a lot of possible error messages are hardcoded in German.
     */
    private static final Pattern SERIES_REGEX                                 = Pattern.compile("([\\w-]+)(/staffel-(\\d+)(/episode-(\\d+))?)?", Pattern.CASE_INSENSITIVE);
    /*
     * 2026-03-06: The "/filme..." urls are only available on aniworld.com. The other website s.to is using dummy season number "0" for
     * movies that are part of a series.
     */
    private static final Pattern MOVIES_REGEX                                 = Pattern.compile("([\\w-]+)/filme(/film-(\\d+))?", Pattern.CASE_INSENSITIVE);
    private static final Pattern TYPE_SERIES_OLD_MOVIES                       = Pattern.compile("/anime/(?:stream/)?" + MOVIES_REGEX.pattern(), Pattern.CASE_INSENSITIVE);
    private static final Pattern TYPE_SERIES_OLD                              = Pattern.compile("/anime/(?:stream/)?" + SERIES_REGEX.pattern(), Pattern.CASE_INSENSITIVE);
    private static final Pattern TYPE_SERIES_NEW                              = Pattern.compile("/serie/" + SERIES_REGEX.pattern(), Pattern.CASE_INSENSITIVE);
    private static final Pattern TYPE_SINGLE_REDIRECT_OLD                     = Pattern.compile("/redirect/(\\d+)", Pattern.CASE_INSENSITIVE);
    private static final Pattern TYPE_SINGLE_REDIRECT_NEW                     = Pattern.compile("/r\\?t=(ey[a-zA-Z0-9_/\\+\\=\\-%]+)", Pattern.CASE_INSENSITIVE);
    private static final String  PROPERTY_IS_PART_OF_COMPLETE_SEASON_CRAWLING = "is_part_of_complete_season_crawling";

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForDecrypt, Plugin.getHost() will return String[0]->main domain
        /* serienstream domains */
        ret.add(new String[] { "serienstream.to", "serienstream.sx", "s.to", "serienstream.ch", "serienstream.stream", "serienstream.cloud", "serien.sx", "serien.domains", "186.2.175.5" });
        /* aniworld domains */
        ret.add(new String[] { "aniworld.to", "aniworld.info" });
        return ret;
    }

    protected List<String> getDeadDomains() {
        final ArrayList<String> deadDomains = new ArrayList<String>();
        deadDomains.add("s.to");
        deadDomains.add("serienstream.sx");
        deadDomains.add("serien.sx");
        /**
         * 2026-09-09: This is a scam/ad website with aggressive NordVPN ads that looks like the original. <br>
         * Because they use the same URLs as the original, we can swap the domains and get to the expected content.
         */
        deadDomains.add("serienstream.cloud");
        deadDomains.add("serienstream.ch"); // also scam, redirects to .cloud domain
        deadDomains.add("serienstream.stream"); // also scam, redirects to .cloud domain
        deadDomains.add("aniworld.info"); // also scam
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
        int i = 0;
        for (final String[] domains : getPluginDomains()) {
            if (i == 0) {
                /* serienstream domains */
                ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "(" + TYPE_SERIES_NEW.pattern() + "|" + TYPE_SINGLE_REDIRECT_NEW.pattern() + ")");
            } else {
                /* aniworld domains */
                /* The order of these patterns is important!! */
                ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "(" + TYPE_SERIES_OLD_MOVIES.pattern() + "|" + TYPE_SERIES_OLD.pattern() + "|" + TYPE_SINGLE_REDIRECT_OLD.pattern() + ")");
            }
            i++;
        }
        return ret.toArray(new String[0]);
    }

    @SuppressWarnings("deprecation")
    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, final ProgressController progress) throws Exception {
        String contenturl = param.getCryptedUrl();
        final String addedLinkDomain = Browser.getHost(contenturl, false);
        if (getDeadDomains().contains(addedLinkDomain)) {
            contenturl = contenturl.replaceFirst(Pattern.quote(addedLinkDomain), this.getHost());
        }
        if (new Regex(param.getCryptedUrl(), TYPE_SINGLE_REDIRECT_OLD).patternFind() || new Regex(param.getCryptedUrl(), TYPE_SINGLE_REDIRECT_NEW).patternFind()) {
            final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
            ret.add(this.crawlSingleRedirect(br, contenturl));
            return ret;
        } else {
            return this.crawlMirrors(param, contenturl);
        }
    }

    private DownloadLink crawlSingleRedirect(final Browser br, String url) throws PluginException, InterruptedException, DecrypterException, IOException, DecrypterRetryException, Exception {
        /* Enforce https */
        url = url.replaceFirst("^(?i)http://", "https://");
        br.setFollowRedirects(false);
        final String initialHost = Browser.getHost(url, true);
        /* Remember the page we came from (episode page): It contains the data of the "redirect gate" (captcha types, sitekey, ...). */
        final String gateHtml = br.getRequest() != null ? br.getRequest().getHtmlCode() : null;
        final String gateUrl = br.getRequest() != null ? br.getURL() : null;
        String redirectPage = br.getPage(url);
        String finallink = null;
        if (br.getRedirectLocation() != null) {
            finallink = br.getRedirectLocation();
        } else if (br.containsHTML("var t = \"") && gateHtml != null && gateHtml.contains("episode-redirect-gate-root")) {
            /* 2026-12-09: Cloudflare Turnstile + ALTCHA required at the same time */
            finallink = this.crawlRedirectGate(br, gateHtml, gateUrl);
        } else if (AbstractRecaptchaV2.containsRecaptchaV2Class(br) || br.containsHTML("grecaptcha")) {
            br.setFollowRedirects(true);
            final Form captcha = br.getForm(0);
            if (captcha == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            final String sitekey = new Regex(redirectPage, "grecaptcha\\.execute\\('([^']+)'").getMatch(0);
            final String response = new CaptchaHelperCrawlerPluginRecaptchaV2(this, br, sitekey) {
                @Override
                public TYPE getType() {
                    return TYPE.INVISIBLE;
                }
            }.getToken();
            captcha.put("original", "");
            captcha.put("token", Encoding.urlEncode(response));
            redirectPage = br.submitForm(captcha);
            finallink = br.getURL();
        } else if (AbstractCloudflareTurnstileCaptcha.containsCloudflareTurnstileClass(br) || br.containsHTML("cf-turnstile")) {
            br.setFollowRedirects(true);
            final Form captcha = br.getForm(0);
            if (captcha == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            final String response = new CaptchaHelperCrawlerPluginCloudflareTurnstile(this, br).getToken();
            captcha.put("original", "");
            captcha.put("cf-turnstile-response", Encoding.urlEncode(response));
            redirectPage = br.submitForm(captcha);
            finallink = br.getURL();
        }
        if (br.getHttpConnection().getResponseCode() == 404 || br.getHttpConnection().getResponseCode() == 410) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        if (finallink == null) {
            if (br.containsHTML("var t = \"")) {
                /**
                 * Bridge page of a "/r?t=..." url without the episode page the captcha data (sitekey, ALTCHA url, csrf token) is taken
                 * from, e.g. url added directly by the user. See: https://board.jdownloader.org/showthread.php?p=556817#post556817 <br>
                 * Screenshot: https://snipboard.io/Bk79ul.jpg/
                 */
                throw new DecrypterRetryException(RetryReason.HOST_RATE_LIMIT, "BLOCKIERT_DURCH_NICHT_UNTERSTÜTZTEN_CAPTCHA_TYP_ALTCAPTCHA", "Bitte lesen: https://board.jdownloader.org/showthread.php?p=556817#post556817");
            }
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        } else if (this.canHandle(finallink)) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        } else if (Browser.getHost(finallink, true).equalsIgnoreCase(initialHost)) {
            /* E.g. redirect to mainpage */
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        return createDownloadlink(finallink);
    }

    /**
     * Handles the "redirect gate": Cloudflare Turnstile and ALTCHA are required at the same time and both answers are sent in one POST
     * request to "/r". Both captchas are solved at the same time in separate threads. If one of them fails, an exception is thrown.
     *
     * @param br
     *            Browser containing the "bridge page" (/r?t=...) which contains the token "t".
     * @param gateHtml
     *            Html code of the episode page.
     * @return Redirect location (final link)
     */
    @SuppressWarnings("unchecked")
    private String crawlRedirectGate(final Browser br, final String gateHtml, final String gateUrl) throws Exception {
        final String t = br.getRegex("var t = \"([^\"]+)\"").getMatch(0);
        final String csrfToken = new Regex(gateHtml, "name=\"_token\" value=\"([^\"]+)\"").getMatch(0);
        final String tier = new Regex(gateHtml, "data-redirect-gate-tier=\"([^\"]*)\"").getMatch(0);
        final String turnstileSitekey = new Regex(gateHtml, "data-turnstile-sitekey=\"([^\"]+)\"").getMatch(0);
        final String altchaChallengeUrl = new Regex(gateHtml, "data-altcha-challenge-url=\"([^\"]+)\"").getMatch(0);
        if (t == null || csrfToken == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to find token or csrf token");
        }
        final boolean requiresAltcha = "turnstile_altcha".equals(tier) && altchaChallengeUrl != null;
        final boolean requiresTurnstile = turnstileSitekey != null && !"none".equals(tier);
        logger.info("Redirect gate: tier=" + tier + "|altcha=" + requiresAltcha + "|turnstile=" + requiresTurnstile);
        if (!requiresAltcha && !requiresTurnstile) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Unsupported redirect gate tier: " + tier);
        }
        /* Solvers only get the base URL of the current browser instance as site URL. */
        final String siteUrl = br.getBaseURL();
        final List<CaptchaSolverThread> threads = new ArrayList<CaptchaSolverThread>();
        CaptchaSolverThread altchaThread = null;
        String altchaChallengeJson = null;
        if (requiresAltcha) {
            final Browser brc = br.cloneBrowser();
            brc.getHeaders().put("Accept", "application/json");
            brc.getPage(altchaChallengeUrl);
            final String challengeJson = brc.getRequest().getHtmlCode();
            altchaChallengeJson = challengeJson;
            altchaThread = new CaptchaSolverThread("ALTCHA") {
                @Override
                protected String solve() throws Exception {
                    return new CaptchaHelperCrawlerPluginAltcha(SerienStreamTo.this, br, altchaChallengeUrl, challengeJson) {
                        @Override
                        protected String getSiteUrl() {
                            return siteUrl;
                        }
                    }.getToken();
                }
            };
            threads.add(altchaThread);
        }
        CaptchaSolverThread turnstileThread = null;
        if (requiresTurnstile) {
            turnstileThread = new CaptchaSolverThread("Turnstile") {
                @Override
                protected String solve() throws Exception {
                    return new CaptchaHelperCrawlerPluginCloudflareTurnstile(SerienStreamTo.this, br, turnstileSitekey) {
                        @Override
                        protected String getSiteUrl() {
                            return siteUrl;
                        }
                    }.getToken();
                }
            };
            threads.add(turnstileThread);
        }
        /* Solve all captchas at the same time */
        try {
            final ThreadGroup threadGroup = new ThreadGroup(Thread.currentThread().getThreadGroup(), getHost() + ":captchas");
            /* Thread group gets destroyed automatically once all its threads have finished. */
            threadGroup.setDaemon(true);
            final PluginClassLoaderChild classLoaderChild = PluginClassLoader.getThreadPluginClassLoaderChild();
            final Object lock = new Object();
            for (final CaptchaSolverThread thread : threads) {
                thread.start(threadGroup, classLoaderChild, lock);
            }
            /*
             * Throws the exception of the first thread that failed (even if the others are still running) -> Remaining threads get
             * interrupted in finally block.
             */
            synchronized (lock) {
                while (true) {
                    boolean allDone = true;
                    for (final CaptchaSolverThread thread : threads) {
                        if (thread.isDone()) {
                            thread.checkResult();
                        } else {
                            allDone = false;
                        }
                    }
                    if (allDone) {
                        break;
                    }
                    lock.wait();
                }
            }
        } finally {
            for (final CaptchaSolverThread thread : threads) {
                thread.interrupt();
            }
        }
        final Form form = new Form();
        form.setMethod(MethodType.POST);
        form.setAction(br.getURL("/r").toString());
        form.put("_token", Encoding.urlEncode(csrfToken));
        form.put("t", Encoding.urlEncode(t));
        if (turnstileThread != null) {
            form.put("cf-turnstile-response", Encoding.urlEncode(turnstileThread.getResult()));
        }
        if (altchaThread != null) {
            String altchaPayload = altchaThread.getResult();
            final Map<String, Object> payload = JSonStorage.restoreFromString(Base64.decodeToString(altchaPayload), TypeRef.MAP, null);
            if (payload != null && payload.get("solution") instanceof Map) {
                /* The website expects the flat format {...challenge, ...solution} (base64 encoded). */
                final Map<String, Object> flat = new LinkedHashMap<String, Object>(JSonStorage.restoreFromString(altchaChallengeJson, TypeRef.MAP));
                flat.putAll((Map<String, Object>) payload.get("solution"));
                altchaPayload = Base64.encodeToString(JSonStorage.serializeToJson(flat).getBytes("UTF-8"), false);
            }
            form.put("altcha", Encoding.urlEncode(altchaPayload));
        }
        if (gateUrl != null) {
            br.getHeaders().put("Referer", gateUrl);
        }
        br.submitForm(form);
        final String finallink = br.getRedirectLocation();
        if (finallink == null) {
            /* Captcha answers have been rejected */
            throw new PluginException(LinkStatus.ERROR_CAPTCHA);
        }
        return finallink;
    }

    /* TODO: This class is duplicated in HdencodeOrg -> Move it into a shared class. */
    /** Solves one captcha in its own thread, result/exception is handed over to the crawler thread via {@link #checkResult()}. */
    private static abstract class CaptchaSolverThread implements Runnable {
        private final String                    name;
        private volatile PluginClassLoaderChild classLoaderChild;
        private volatile String                 result;
        private volatile Throwable              throwable;
        private volatile boolean                done;
        private Object                          lock;
        private Thread                          thread;

        protected CaptchaSolverThread(final String name) {
            this.name = name;
        }

        protected abstract String solve() throws Exception;

        /** Starts solving within the given thread group using the plugin class loader of the calling (crawler) thread. */
        private void start(final ThreadGroup threadGroup, final PluginClassLoaderChild classLoaderChild, final Object lock) {
            this.classLoaderChild = classLoaderChild;
            this.lock = lock;
            thread = new Thread(threadGroup, this, threadGroup.getName() + ":" + name);
            thread.setDaemon(true);
            thread.start();
        }

        @Override
        public void run() {
            /* Own thread group -> removing the group mapping (null) does not affect other threads. */
            PluginClassLoader.setThreadPluginClassLoaderChild(classLoaderChild, null);
            try {
                result = solve();
            } catch (final Throwable e) {
                throwable = e;
            } finally {
                PluginClassLoader.setThreadPluginClassLoaderChild(null, null);
                done = true;
                /* Wake up the crawler thread */
                synchronized (lock) {
                    lock.notifyAll();
                }
            }
        }

        private boolean isDone() {
            return done;
        }

        /** Interrupts solving, e.g. because another captcha failed or the crawler got aborted. */
        private void interrupt() {
            final Thread thread = this.thread;
            if (thread != null && thread.isAlive()) {
                thread.interrupt();
            }
        }

        /** Throws the exception of the solving thread, if any. Only call this after {@link #isDone()} returned true. */
        private void checkResult() throws Exception {
            final Throwable e = throwable;
            if (e instanceof Exception) {
                throw (Exception) e;
            } else if (e instanceof Error) {
                throw (Error) e;
            } else if (result == null) {
                throw new PluginException(LinkStatus.ERROR_CAPTCHA, name + " not solved");
            }
        }

        private String getResult() {
            return result;
        }
    }

    private final Pattern NON_WORD_PATTERN = Pattern.compile("[^\\p{L}\\p{N}]+");

    protected boolean haveSameWords(String s1, String s2) {
        return extractWords(s1).equals(extractWords(s2));
    }

    protected Set<String> extractWords(String input) {
        if (input == null || input.trim().isEmpty()) {
            return Collections.emptySet();
        }
        final String[] parts = NON_WORD_PATTERN.split(input.toLowerCase(Locale.ROOT));
        final Set<String> words = new HashSet<String>();
        for (String word : parts) {
            if (!word.isEmpty()) {
                words.add(word.toLowerCase(Locale.ROOT));
            }
        }
        return words;
    }

    private ArrayList<DownloadLink> crawlMirrors(final CryptedLink param, final String contenturl) throws PluginException, InterruptedException, DecrypterException, IOException, DecrypterRetryException, Exception {
        br.setFollowRedirects(true);
        br.getPage(contenturl);
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        final SerienStreamToConfig cfg = (SerienStreamToConfig) get(this.getConfigInterface());
        final boolean isNewWebsite = new Regex(contenturl, TYPE_SERIES_NEW).patternFind();
        String seriesTitle = null;
        String episodeTitle = null;
        if (isNewWebsite) {
            seriesTitle = br.getRegex("id=\"seasonsEpisodesModalLabel\">([^<]+)</h5>").getMatch(0);
            if (seriesTitle == null) {
                seriesTitle = br.getRegex("<h5 class=\"modal-title\" id=\"trailerModalLabel\"[^>]*>([^<]+) Trailer</h5>").getMatch(0);
            }
            episodeTitle = br.getRegex("<h2 class=\"h4 mb-1\"[^>]*>([^<]+)</h2>").getMatch(0);
        } else {
            seriesTitle = br.getRegex("class=\"hostSeriesTitle\"[^>]*>\\s*<strong>([^<]+)</strong>").getMatch(0);
        }
        if (episodeTitle != null) {
            episodeTitle = Encoding.htmlDecode(episodeTitle).trim();
            /* Remove newline within string */
            episodeTitle = episodeTitle.replaceAll("\\\n", "");
            /* Remove spaces in a row */
            episodeTitle = episodeTitle.replace("   ", "");
        }
        /* The order of these patterns is important!! */
        final Regex urlinfo_movies = new Regex(br._getURL().getPath(), MOVIES_REGEX.pattern() + "$");
        final Regex urlinfo_series = new Regex(br._getURL().getPath(), SERIES_REGEX.pattern() + "$");
        final String seriesTitleSlug;
        final String seasonNumberStrFromURL;
        final String episodeNumberStr;
        if (urlinfo_movies.patternFind()) {
            seriesTitleSlug = urlinfo_movies.getMatch(0);
            seasonNumberStrFromURL = "filme";
            episodeNumberStr = urlinfo_movies.getMatch(2);
        } else if (urlinfo_series.patternFind()) {
            seriesTitleSlug = urlinfo_series.getMatch(0);
            seasonNumberStrFromURL = urlinfo_series.getMatch(2);
            episodeNumberStr = urlinfo_series.getMatch(4);
        } else {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        if (seriesTitle == null) {
            logger.warning("Failed to find seriesTitle -> Using fallback: " + seriesTitleSlug);
            seriesTitle = seriesTitleSlug.replace("-", " ").trim();
        }
        seriesTitle = Encoding.htmlDecode(seriesTitle).trim();
        if (episodeNumberStr == null) {
            /* No single episode number given -> Crawl current- or selected seasons */
            if (seasonNumberStrFromURL != null) {
                /* Crawl all episodes from season */
                return this.crawlCurrentSeason(param, contenturl, seriesTitleSlug, seasonNumberStrFromURL);
            }
            /* Crawl seasons selected by user */
            /*
             * No season slug given -> Use season 1 as default to get same results as website which displays episodes of season 1 if no
             * season is given in URL.
             */
            /* Crawl all user selected seasons */
            final String seriesTitleSlugQuoted = Pattern.quote(seriesTitleSlug);
            final String[] seasonNumbers = br.getRegex(seriesTitleSlugQuoted + "/staffel-(\\d+)").getColumn(0);
            final List<String> seasonNumbersWithoutDupes = new ArrayList<String>();
            boolean hasFilms = false;
            if (seasonNumbers != null && seasonNumbers.length > 0) {
                for (final String seasonNumber : seasonNumbers) {
                    if (seasonNumbersWithoutDupes.contains(seasonNumber)) {
                        continue;
                    }
                    if (seasonNumber.equals("0")) {
                        hasFilms = true;
                    }
                    seasonNumbersWithoutDupes.add(seasonNumber);
                }
            }
            /* IMPORTANT: Dev if u stupid and add non-number items, exception will happen down below!! */
            Collections.sort(seasonNumbersWithoutDupes, new Comparator<String>() {
                @Override
                public int compare(final String a, final String b) {
                    return Integer.parseInt(a) - Integer.parseInt(b);
                }
            });
            if (!hasFilms && br.containsHTML(seriesTitleSlugQuoted + "/filme")) {
                seasonNumbersWithoutDupes.add(0, "Filme");
                hasFilms = true;
            }
            if (seasonNumbersWithoutDupes.isEmpty()) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            final SeasonCrawlMode mode = cfg.getSeasonCrawlMode();
            final List<String> selectedSeasonNumbers = new ArrayList<String>();
            boolean crawlOnlyCurrentlyActiveSeason = false;
            if (seasonNumbersWithoutDupes.size() > 1 && mode == SeasonCrawlMode.ASK) {
                int defaultSelectedItemIndex = 0;
                if (hasFilms) {
                    /* Select season 1 by default, not "Filme", same behavior as in browser. */
                    defaultSelectedItemIndex = 1;
                }
                final String[] userOptions = new String[seasonNumbersWithoutDupes.size()];
                for (int i = 0; i < seasonNumbersWithoutDupes.size(); i++) {
                    final String seasonNumberStr = seasonNumbersWithoutDupes.get(i);
                    if (seasonNumberStr.equalsIgnoreCase("Filme") || seasonNumberStr.equals("0")) {
                        /* Special season called "Filme" */
                        userOptions[i] = "Filme";
                    } else {
                        userOptions[i] = "Staffel " + seasonNumbersWithoutDupes.get(i);
                    }
                }
                final String text = "Staffelauswahl für " + seriesTitle + "\r\nVorauswahl über " + getHost() + " Plugineinstellungen möglich";
                final int[] selectedItems = UserIO.getInstance().requestMultiSelectionDialog(0, episodeTitle, text, userOptions, new int[] { defaultSelectedItemIndex }, null, "Ausgewählte Staffeln crawlen", "Nichts crawlen", null);
                if (selectedItems == null) {
                    logger.info("User aborted season crawl dialog -> Crawling nothing");
                    return ret;
                } else if (selectedItems.length == 0) {
                    logger.info("User selected zero seasons to crawl in season crawl dialog -> Crawling nothing");
                    return ret;
                }
                for (final int selectedItemIndex : selectedItems) {
                    selectedSeasonNumbers.add(seasonNumbersWithoutDupes.get(selectedItemIndex));
                }
            } else if (mode == SeasonCrawlMode.FIRST_SEASON_PRESENTED_IN_BROWSER) {
                /* Crawl first season only */
                /* Important: First season does not have to be season 1! It can also be season 0!! */
                selectedSeasonNumbers.add(seasonNumbersWithoutDupes.get(0));
                crawlOnlyCurrentlyActiveSeason = true;
            } else {
                /* Crawl all seasons */
                selectedSeasonNumbers.addAll(seasonNumbersWithoutDupes);
            }
            logger.info("Selected seasons by user: " + selectedSeasonNumbers.size() + "/" + seasonNumbersWithoutDupes.size() + " | " + selectedSeasonNumbers);
            /* Crawl season that is currently open/visible in browser */
            String activeSeasonNumberStr = br.getRegex("aria-current=\"page\" title=\"Staffel (\\d+)\"").getMatch(0); // s.to
            if (activeSeasonNumberStr == null) {
                activeSeasonNumberStr = br.getRegex("class=\"active\"[^>]*title=\"Staffel (\\d+)\"").getMatch(0); // aniworld
            }
            if (activeSeasonNumberStr != null && (crawlOnlyCurrentlyActiveSeason || selectedSeasonNumbers.remove(activeSeasonNumberStr))) {
                final ArrayList<DownloadLink> episodes = this.crawlCurrentSeason(param, contenturl, seriesTitleSlug, activeSeasonNumberStr);
                ret.addAll(episodes);
                if (selectedSeasonNumbers.isEmpty()) {
                    /*
                     * User wants only first season -> Episodes of that season are already in html code so we can crawl them right away
                     * without the need to do any additional html requests
                     */
                    /* Early return */
                    logger.info("User selected only the season that is already currently active -> Crawled all episodes already -> Early return");
                    return ret;
                }
            }
            for (final String seasonNumStr : selectedSeasonNumbers) {
                final String url;
                if (seasonNumStr.equalsIgnoreCase("Filme")) {
                    url = br.getURL() + "/filme";
                } else {
                    url = br.getURL() + "/staffel-" + seasonNumStr;
                }
                final DownloadLink link = this.createDownloadlink(url);
                ret.add(link);
            }
            return ret;
        }
        /* 2026-01-30: Movies are listed as season 0 and then have "normal" episode numbers starting from 1. */
        // final boolean isMovie = seriesSeasonNumberStr.equals("0");
        /* Assume we got a single episode or film -> Crawl all mirrors */
        /* Check for offline status */
        if (br.containsHTML("Diese Episode wurde noch nicht veröffentlicht")) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND, "Diese Episode wurde noch nicht veröffentlicht");
        } else if (br.containsHTML(">\\s*😰 Kein Videoplayer für diese Episode verfügbar|>\\s*Bitte schaue später noch einmal vorbei oder melde dieses Problem")) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND, "Kein Videoplayer für diese Episode verfügbar");
        }
        final Set<String> dupes = new HashSet<String>();
        final List<String> allRedirectURLs = new ArrayList<String>();
        /* Collect and group mirrors */
        String[] newsite_languages = null;
        String[] newsite_language_ids = null;
        final Map<String, List<String>> redirectURLsByHoster = new HashMap<String, List<String>>();
        final Map<String, List<String>> redirectURLsByLanguageID = new HashMap<String, List<String>>();
        final String[] episodeMirrorsHTMLs = br.getRegex("<li class=\"[^\"]*episodeLink\\d+\"(.*?)</a>").getColumn(0);
        if (episodeMirrorsHTMLs != null && episodeMirrorsHTMLs.length != 0) {
            /* Old website (aniworld) */
            for (final String episodeHTML : episodeMirrorsHTMLs) {
                final String redirectURL = new Regex(episodeHTML, "href=\"([^\"]+redirect[^\"]+)\" target=\"_blank\"").getMatch(0);
                final String languageID = new Regex(episodeHTML, "data-lang-key=\"(\\d+)\"").getMatch(0);
                final String hoster = new Regex(episodeHTML, "title=\"Hoster ([^\"]+)\"").getMatch(0).toLowerCase(Locale.ROOT);
                if (redirectURL == null || languageID == null || hoster == null) {
                    logger.warning("Something is null: redirectURL =" + redirectURL + " | languageKey = " + languageID + " | hoster = " + hoster);
                    /* Skip invalid items */
                    continue;
                }
                if (!dupes.add(redirectURL)) {
                    /* Skip duplicates */
                    continue;
                }
                /* Update language-packages */
                if (redirectURLsByLanguageID.containsKey(languageID)) {
                    redirectURLsByLanguageID.get(languageID).add(redirectURL);
                } else {
                    final List<String> newList = new ArrayList<String>();
                    newList.add(redirectURL);
                    redirectURLsByLanguageID.put(languageID, newList);
                }
                /* Update hoster packages */
                if (redirectURLsByHoster.containsKey(hoster)) {
                    redirectURLsByHoster.get(hoster).add(redirectURL);
                } else {
                    final List<String> newList = new ArrayList<String>();
                    newList.add(redirectURL);
                    redirectURLsByHoster.put(hoster, newList);
                }
                allRedirectURLs.add(redirectURL);
            }
        } else {
            /* New website */
            newsite_languages = br.getRegex("data-language-label=\"([^\"]+)").getColumn(0);
            newsite_language_ids = br.getRegex("data-language-id=\"(\\d+)").getColumn(0);
            final String[] newsite_redirect_urls = br.getRegex("data-play-url=\"(/r[^\"]+)").getColumn(0);
            final String[] newsite_hosters = br.getRegex("data-provider-name=\"([^\"]+)").getColumn(0);
            if (newsite_languages == null || newsite_languages.length == 0 || newsite_language_ids == null || newsite_redirect_urls == null || newsite_hosters == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            final int len = newsite_languages.length;
            /* Ensure that all lists are the same size */
            if (newsite_language_ids.length != len || newsite_redirect_urls.length != len || newsite_hosters.length != len) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            for (int i = 0; i < len; i++) {
                final String redirectURL = newsite_redirect_urls[i];
                final String languageID = newsite_language_ids[i];
                String hoster = newsite_hosters[i];
                if (redirectURL == null || languageID == null || hoster == null) {
                    logger.warning("Something is null: redirectURL =" + redirectURL + " | languageKey = " + languageID + " | hoster = " + hoster);
                    /* Skip invalid items */
                    continue;
                }
                if (!dupes.add(redirectURL)) {
                    /* Skip duplicates */
                    continue;
                }
                hoster = hoster.toLowerCase(Locale.ROOT);
                /* Update language-packages */
                if (redirectURLsByLanguageID.containsKey(languageID)) {
                    redirectURLsByLanguageID.get(languageID).add(redirectURL);
                } else {
                    final List<String> newList = new ArrayList<String>();
                    newList.add(redirectURL);
                    redirectURLsByLanguageID.put(languageID, newList);
                }
                /* Update hoster packages */
                if (redirectURLsByHoster.containsKey(hoster)) {
                    redirectURLsByHoster.get(hoster).add(redirectURL);
                } else {
                    final List<String> newList = new ArrayList<String>();
                    newList.add(redirectURL);
                    redirectURLsByHoster.put(hoster, newList);
                }
                allRedirectURLs.add(redirectURL);
            }
        }
        if (allRedirectURLs.isEmpty()) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        logger.info("Found links total: " + allRedirectURLs.size() + " | Hosters: " + redirectURLsByHoster.size() + " | Languages: " + redirectURLsByLanguageID.size());
        /* Some items need to stay in order but we don't want duplicates -> Use LinkedHashSet */
        final Set<String> userLanguageIDsPrioList = new LinkedHashSet<String>();
        final Set<String> userHosterPrioList = new LinkedHashSet<String>();
        /* Collect language name -> ID mapping if needed */
        final String userLanguagePrioListStr = cfg.getLanguagePriorityString();
        final Map<String, String> languageIdTitleMap = new HashMap<String, String>();
        findUserPreferredAndExistingLanguages: if (userLanguagePrioListStr != null) {
            /* Find existing languages and their internal IDs */
            final List<String> userAllowedLanguageTitles = new ArrayList<String>();
            final String[] userLanguagePrioListRaw = userLanguagePrioListStr.split(",");
            for (String userLanguagePrio : userLanguagePrioListRaw) {
                userLanguagePrio = userLanguagePrio.trim();
                userAllowedLanguageTitles.add(userLanguagePrio);
            }
            final String languageFlagsHTML = br.getRegex("<div class=\"changeLanguage\">(.*?)</div>").getMatch(0);
            if (languageFlagsHTML != null) {
                /* Old website */
                final String[][] languageTitleIDMappings = new Regex(languageFlagsHTML, "<img[^>]*data-lang-key=\"(\\d+)\" title=\"([^\"]+)\"").getMatches();
                if (languageTitleIDMappings == null || languageTitleIDMappings.length == 0) {
                    logger.warning("Failed to find any languageTitleIDMappings");
                    break findUserPreferredAndExistingLanguages;
                }
                /* Put languageTitleIDMappings into HashMap */
                for (final String[] mapping : languageTitleIDMappings) {
                    languageIdTitleMap.put(mapping[0], mapping[1]);
                }
            } else {
                /* New website */
                final String[] languages = br.getRegex("data-language-label=\"([^\"]+)").getColumn(0);
                final String[] language_ids = br.getRegex("data-language-id=\"(\\d+)").getColumn(0);
                if (languages == null || languages.length == 0 || language_ids == null || language_ids.length == 0) {
                    logger.warning("Failed to find available languages #0");
                    break findUserPreferredAndExistingLanguages;
                } else if (languages.length != language_ids.length) {
                    logger.warning("Failed to find available languages #1");
                    break findUserPreferredAndExistingLanguages;
                }
                for (int i = 0; i < languages.length; i++) {
                    languageIdTitleMap.put(language_ids[i], languages[i]);
                }
            }
            if (languageIdTitleMap.isEmpty()) {
                logger.warning("Failed to find available languages");
                break findUserPreferredAndExistingLanguages;
            }
            /* List of languageIDs created by weaker checks -> To be used as fallback */
            final Set<String> userLanguageIDsPrioListGreedy = new LinkedHashSet<String>();
            /* Iterate through user preferred languages */
            for (final String userPreferredLanguageTitle : userAllowedLanguageTitles) {
                final String[] userPreferredLanguageTitleMatcher = userPreferredLanguageTitle.split("\\s+");
                final Iterator<String> languageIdIterator = languageIdTitleMap.keySet().iterator();
                iterate_language_ids: while (languageIdIterator.hasNext()) {
                    final String language_id = languageIdIterator.next();
                    final String language_title_from_website = languageIdTitleMap.get(language_id);
                    if (haveSameWords(language_title_from_website, userPreferredLanguageTitle)) {
                        /* Precise match */
                        logger.info("Found precise language match: " + language_title_from_website);
                        userLanguageIDsPrioList.add(language_id);
                        continue iterate_language_ids;
                    }
                    /* Covers strings like "Deutsch/German" or Englisch · Untertitel */
                    final String[] language_title_variations;
                    if (language_title_from_website.contains("/")) {
                        language_title_variations = language_title_from_website.split("/");
                    } else {
                        /* 2026-12-07: new e.g. Englisch · Untertitel */
                        language_title_variations = language_title_from_website.split("·");
                    }
                    /* Prepare results: Not necessary but may help depending on what we will do with this information down below. */
                    if (language_title_variations != null && language_title_variations.length > 0) {
                        for (int i = 0; i < language_title_variations.length; i++) {
                            language_title_variations[i] = language_title_variations[i].toLowerCase(Locale.ROOT).trim();
                        }
                    }
                    for (final String userPreferredLanguageTitleVague : userPreferredLanguageTitleMatcher) {
                        if (language_title_variations != null && language_title_variations.length > 1) {
                            for (final String language_title_variation : language_title_variations) {
                                if (haveSameWords(language_title_variation, userPreferredLanguageTitleVague)) {
                                    /* Precise match on a slash-separated variation */
                                    userLanguageIDsPrioList.add(language_id);
                                    logger.info("Found precise language match (variation): " + language_title_variation);
                                    continue iterate_language_ids;
                                }
                            }
                        }
                        if (haveSameWords(language_title_from_website, userPreferredLanguageTitleVague)) {
                            /* Collect greedy matches so we can use them as a fallback later. */
                            logger.info("Found vague language match: " + userPreferredLanguageTitleVague);
                            userLanguageIDsPrioListGreedy.add(language_id);
                            continue iterate_language_ids;
                        }
                    }
                }
            }
            if (userLanguageIDsPrioList.size() == 0 && userLanguageIDsPrioListGreedy.size() > 0) {
                logger.info("Failed to find precise language matches -> Fallback to greedy list: " + userLanguageIDsPrioListGreedy);
                userLanguageIDsPrioList.addAll(userLanguageIDsPrioListGreedy);
            }
            logger.info("Found " + userLanguageIDsPrioList.size() + " user preferred languages: " + userLanguageIDsPrioList);
        }
        String userHosterPrioListStr = cfg.getHosterPriorityString();
        if (!StringUtils.isEmpty(userHosterPrioListStr)) {
            userHosterPrioListStr = userHosterPrioListStr.replace(" ", "").toLowerCase(Locale.ROOT);
            userHosterPrioList.addAll(Arrays.asList(userHosterPrioListStr.split(",")));
        }
        /* Now check which URLs/mirrors our user prefers --> If configured properly, user will need to enter less captchas this way */
        List<String> urlsToProcess = new ArrayList<String>();
        if (userHosterPrioList.size() > 0) {
            /* Get user preferred mirrors by host (+ language if desired) */
            final List<String> mirrorsByHost = new ArrayList<String>();
            final List<String> mirrorsByHostAndLanguage = new ArrayList<String>();
            String chosenPrioHoster = null;
            String chosenPrioLanguage = null;
            findMirrorMatchingPrioHosterAndLanguage: for (final String allowedHoster : userHosterPrioList) {
                final List<String> thisMirrorsByHost = redirectURLsByHoster.get(allowedHoster);
                if (thisMirrorsByHost == null || thisMirrorsByHost.size() == 0) {
                    continue;
                }
                if (mirrorsByHost.isEmpty()) {
                    mirrorsByHost.addAll(thisMirrorsByHost);
                    chosenPrioHoster = allowedHoster;
                }
                /* Combine this with users' language priority if given -> */
                for (final String allowedLanguageID : userLanguageIDsPrioList) {
                    final List<String> preferredMirrorsByLanguage = redirectURLsByLanguageID.get(allowedLanguageID);
                    if (preferredMirrorsByLanguage == null) {
                        continue;
                    }
                    /* Collect all links from preferred hoster && preferred language */
                    for (final String preferredMirrorByHost : thisMirrorsByHost) {
                        if (preferredMirrorsByLanguage.contains(preferredMirrorByHost)) {
                            mirrorsByHostAndLanguage.add(preferredMirrorByHost);
                        }
                    }
                    chosenPrioHoster = allowedHoster;
                    chosenPrioLanguage = languageIdTitleMap.get(allowedLanguageID);
                    /* Early return */
                    break findMirrorMatchingPrioHosterAndLanguage;
                }
            }
            if (mirrorsByHostAndLanguage.size() > 0) {
                logger.info("Found " + mirrorsByHostAndLanguage.size() + " user priorized mirrors by host " + chosenPrioHoster + " and language " + chosenPrioLanguage);
                urlsToProcess.addAll(mirrorsByHostAndLanguage);
            } else if (mirrorsByHost.size() > 0) {
                logger.info("Found " + mirrorsByHost.size() + " user priorized mirrors by host " + chosenPrioHoster);
                urlsToProcess.addAll(mirrorsByHost);
            } else {
                logger.info("Failed to find user priorized mirrors by host prio: " + userHosterPrioList + " | language prio: " + userLanguageIDsPrioList);
            }
        } else if (!userLanguageIDsPrioList.isEmpty()) {
            /* Get user preferred mirrors by language only (ALL mirrors for preferred language) */
            for (final String languageKey : userLanguageIDsPrioList) {
                if (redirectURLsByLanguageID.containsKey(languageKey)) {
                    urlsToProcess = redirectURLsByLanguageID.get(languageKey);
                }
            }
            if (urlsToProcess.size() > 0) {
                logger.info("Found " + urlsToProcess.size() + " user priorized mirrors by language");
            } else {
                logger.info("Failed to find user priorized mirrors by language prio: " + userLanguageIDsPrioList);
            }
        }
        /* Check if user wished mirrors were found */
        if (urlsToProcess.size() > 0) {
            logger.info("Crawling " + urlsToProcess.size() + "/" + allRedirectURLs.size() + " URLs");
        } else {
            /* Fallback: Users' settings would have filtered all items -> Return all items instead */
            logger.info("Crawling ALL URLs: " + allRedirectURLs.size());
            urlsToProcess = allRedirectURLs;
        }
        final DownloadLink parent = param.getDownloadLink();
        final FilePackage fp = FilePackage.getInstance();
        String seasonHumanReadable = null;
        if (seasonNumberStrFromURL != null) {
            if (seasonNumberStrFromURL.equalsIgnoreCase("filme")) {
                seasonHumanReadable = "Filme";
            } else {
                seasonHumanReadable = "S" + seasonNumberStrFromURL;
            }
        }
        if (parent != null && parent.hasProperty(PROPERTY_IS_PART_OF_COMPLETE_SEASON_CRAWLING)) {
            fp.setName(seriesTitle + " " + seasonHumanReadable);
        } else if (episodeTitle != null) {
            fp.setName(seriesTitle + " " + episodeTitle);
        } else {
            /* Fallback: Set series title only */
            fp.setName(seriesTitle + " E" + episodeNumberStr);
        }
        fp.setPackageKey(getHost() + "/series/" + seriesTitleSlug + "/season/" + seasonNumberStrFromURL);
        fp.setAllowMerge(true);
        fp.setAllowInheritance(true);
        int index = -1;
        for (String redirectURL : urlsToProcess) {
            index++;
            logger.info("Working on item " + (index + 1) + "/" + urlsToProcess.size());
            final Browser br2 = br.cloneBrowser();
            final DownloadLink link = crawlSingleRedirect(br2.cloneBrowser(), redirectURL);
            link._setFilePackage(fp);
            ret.add(link);
            distribute(link);
            if (this.isAbort()) {
                throw new InterruptedException();
            }
        }
        if (ret.isEmpty()) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        return ret;
    }

    /** Crawls all episodes of season which is present in html code of current public browser instance. */
    private ArrayList<DownloadLink> crawlCurrentSeason(final CryptedLink param, final String contenturl, final String seriesTitleSlug, final String seasonNumberStr) throws PluginException, InterruptedException, DecrypterException, IOException {
        final Set<String> dupes = new HashSet<String>();
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final boolean isNewWebsite = new Regex(contenturl, TYPE_SERIES_NEW).patternFind();
        final String[] urls;
        final String baseurl;
        if ("filme".equalsIgnoreCase(seasonNumberStr)) {
            urls = br.getRegex(Pattern.quote(seriesTitleSlug) + "/filme/film-\\d+").getColumn(-1);
            baseurl = "/anime/stream/";
        } else {
            urls = br.getRegex(Pattern.quote(seriesTitleSlug) + "/staffel-" + seasonNumberStr + "/episode-\\d+").getColumn(-1);
            if (isNewWebsite) {
                baseurl = "/serie/";
            } else {
                baseurl = "/anime/stream/";
            }
        }
        if (urls == null || urls.length == 0) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        int skippedNotYetReleasedItems = 0;
        for (String path : urls) {
            path = baseurl + path;
            final boolean isTBA = br.containsHTML("class=\"episode-row upcoming\\s*\"\\s*onclick=\"window\\.location='" + Pattern.quote(path));
            final String url = br.getURL(path).toExternalForm();
            if (!dupes.add(url)) {
                /* Avoid duplicates */
                continue;
            }
            if (isTBA) {
                logger.info("Skipping TBA item: " + url);
                skippedNotYetReleasedItems++;
                continue;
            }
            final DownloadLink link = createDownloadlink(url);
            link.setProperty(PROPERTY_IS_PART_OF_COMPLETE_SEASON_CRAWLING, true);
            ret.add(link);
        }
        logger.info("Crawled season " + seasonNumberStr + " | Found episodes: " + ret.size() + " | Skipped not yet released items: " + skippedNotYetReleasedItems);
        /* Log edge case */
        if (ret.isEmpty() && skippedNotYetReleasedItems > 0) {
            logger.warning("Looks like all episodes of this season are offline");
        }
        return ret;
    }

    @Override
    public Class<? extends PluginConfigInterface> getConfigInterface() {
        return SerienStreamToConfig.class;
    }
}