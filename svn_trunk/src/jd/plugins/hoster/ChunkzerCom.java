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
import java.util.ArrayList;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.TimeUnit;
import java.util.regex.Pattern;

import org.appwork.exceptions.WTFException;
import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.JSonMapperException;
import org.appwork.storage.JSonStorage;
import org.appwork.storage.TypeRef;
import org.appwork.utils.StringUtils;
import org.appwork.utils.formatter.TimeFormatter;
import org.jdownloader.plugins.controller.LazyPlugin;
import org.jdownloader.settings.GraphicalUserInterfaceSettings.SIZEUNIT;
import org.jdownloader.settings.GraphicalUserInterfaceSettings.SizeUnitInterface;
import org.jdownloader.settings.staticreferences.CFG_GUI;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.http.URLConnectionAdapter;
import jd.parser.Regex;
import jd.plugins.Account;
import jd.plugins.Account.AccountType;
import jd.plugins.AccountInfo;
import jd.plugins.AccountInvalidException;
import jd.plugins.AccountUnavailableException;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;

@HostPlugin(revision = "$Revision: 54355 $", interfaceVersion = 3, names = {}, urls = {})
public class ChunkzerCom extends PluginForHost {
    public ChunkzerCom(PluginWrapper wrapper) {
        super(wrapper);
        this.enablePremium("https://" + getHost() + "/#pricing");
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        /* The account password field holds a downloads-only API key, the username is not used. */
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.API_KEY_LOGIN };
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    @Override
    public String getAGBLink() {
        return "https://" + getHost() + "/terms";
    }

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "chunkzer.com" });
        return ret;
    }

    public static String[] getAnnotationNames() {
        return buildAnnotationNames(getPluginDomains());
    }

    @Override
    public String[] siteSupportedNames() {
        return buildSupportedNames(getPluginDomains());
    }

    /* If true, "/v/" (video) and "/e/" (embed) links are offline right away, else they are handled like "/f/" links with the same ID. */
    private static final boolean VIDEO_LINKS_UNSUPPORTED     = true;
    private static final String  PROPERTY_MAXCHUNKS          = "maxchunks";
    private static final String  PROPERTY_DIRECTURL          = "directurl";
    private static final String  PROPERTY_SUFFIX_TIMESTAMP   = "_timestamp";
    private static final String  PROPERTY_SUFFIX_LAST_STOP   = "_last_stop";
    /* A download URL has to be started within 30 minutes, a started one keeps working for 30 minutes after it last stopped... */
    private static final long    DIRECTURL_LIFETIME_MILLIS   = TimeUnit.MINUTES.toMillis(30);
    /* ...but at most this long past the deadline to start it. */
    private static final long    DIRECTURL_MAX_RESUME_MILLIS = TimeUnit.HOURS.toMillis(48);
    /* Account property: Set once extraTrafficLeft was seen above 0. */
    private static final String  PROPERTY_EXTRA_TRAFFIC_SEEN = "extra_traffic_seen";
    private static final Pattern PATTERN_FILE                = Pattern.compile("/[fve]/([a-f0-9]{8}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{4}-[a-f0-9]{12})", Pattern.CASE_INSENSITIVE);

    public static String[] getAnnotationUrls() {
        final List<String> ret = new ArrayList<String>();
        for (final String[] domains : getPluginDomains()) {
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + PATTERN_FILE.pattern());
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
        return new Regex(link.getPluginPatternMatcher(), PATTERN_FILE).getMatch(0);
    }

    private boolean isVideoLink(final DownloadLink link) {
        return new Regex(link.getPluginPatternMatcher(), "(?i)/[ve]/").patternFind();
    }

    @Override
    protected String getDefaultFileName(final DownloadLink link) {
        final String fid = this.getFID(link);
        if (isVideoLink(link)) {
            /* Video link */
            if (VIDEO_LINKS_UNSUPPORTED) {
                return "UNSUPPORTED_" + fid + ".mp4";
            } else {
                return fid + ".mp4";
            }
        } else {
            return fid;
        }
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        return true;
    }

    public int getMaxChunks(final DownloadLink link, final Account account) {
        /* Number of connections allowed per download URL as announced by /link, "1" until it is known. */
        return -link.getIntegerProperty(PROPERTY_MAXCHUNKS, 1);
    }

    @Override
    public boolean enoughTrafficFor(final DownloadLink link, final Account account) throws Exception {
        if (!StringUtils.isEmpty(getStoredDirecturl(link, account))) {
            /* A stored download URL can be continued without asking for a new one. */
            return true;
        }
        if (account != null) {
            switch (account.getType()) {
            case PREMIUM:
            case LIFETIME:
                /* Pro accounts may start any download as long as at least one byte of traffic is left, no matter how big the file is. */
                final AccountInfo ai = account.getAccountInfo();
                if (ai != null && ai.getTrafficLeft() > 0) {
                    return true;
                }
                break;
            default:
                break;
            }
        }
        return super.enoughTrafficFor(link, account);
    }

    @Override
    public boolean hasCaptcha(final DownloadLink link, final Account acc) {
        return false;
    }

    private String getApiBase() {
        return "https://" + getHost() + "/api/v1/downloads";
    }

    /** Creates a browser for API requests / downloads: The server needs to be able to tell plugin revisions apart. */
    private Browser prepareBrowser(final Browser br, final Account account) {
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_USER_AGENT, "JDownloader chunkzer plugin " + getVersion());
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_ACCEPT, "application/json");
        if (account != null) {
            br.getHeaders().put(HTTPConstants.HEADER_REQUEST_AUTHORIZATION, "Bearer " + account.getPass());
        }
        return br;
    }

    private Object postJson(final Browser br, final String path, final Object postData, final DownloadLink link, final Account account) throws Exception {
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_CONTENT_TYPE, "application/json");
        br.postPageRaw(getApiBase() + path, JSonStorage.serializeToJson(postData));
        return parseResponse(br, link, account);
    }

    /** The API answers with HTTP 200 and JSON for everything, anything else is not an answer of the API (proxy, update in progress). */
    private Object parseResponse(final Browser br, final DownloadLink link, final Account account) throws PluginException {
        final int responsecode = br.getHttpConnection().getResponseCode();
        if (responsecode != 200) {
            throw createInvalidResponseException("Unexpected HTTP status " + responsecode, link, account);
        }
        try {
            return restoreFromString(br.getRequest().getHtmlCode(), TypeRef.OBJECT);
        } catch (final JSonMapperException ignore) {
            /* This should never happen. */
            throw createInvalidResponseException("Invalid API response", link, account);
        }
    }

    /** The account gets temporarily disabled if the account check fails, else only the link has to wait. */
    private PluginException createInvalidResponseException(final String msg, final DownloadLink link, final Account account) {
        final long waitMillis = TimeUnit.MINUTES.toMillis(1);
        if (link == null && account != null) {
            return new AccountUnavailableException(msg, waitMillis);
        } else {
            return new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, msg, waitMillis);
        }
    }

    @SuppressWarnings("unchecked")
    private Map<String, Object> getError(final Object response) {
        if (response instanceof Map) {
            return (Map<String, Object>) ((Map<String, Object>) response).get("error");
        } else {
            return null;
        }
    }

    /** Converts an API error into an exception. Go by "code", not by HTTP status. */
    private PluginException createAPIException(final Map<String, Object> error) {
        final String code = error.get("code").toString();
        final String message = error.get("message").toString();
        /* "retryAfter" (seconds) is only present when the client should wait. */
        final Number retryAfter = (Number) error.get("retryAfter");
        final long waitMillis = retryAfter != null ? TimeUnit.SECONDS.toMillis(retryAfter.longValue()) : -1;
        switch (code) {
        case "INVALID_KEY":
            return new AccountInvalidException("Invalid API key");
        case "ACCOUNT_SUSPENDED":
            return new AccountInvalidException("Account suspended");
        case "NOT_FOUND":
        case "REMOVED":
        case "UNSUPPORTED":
            return new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND, message);
        case "BLOCKED":
            return new PluginException(LinkStatus.ERROR_FATAL, "Blocked: " + message);
        case "TOO_MANY_DOWNLOADS":
            return new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, message, waitMillis > 0 ? waitMillis : TimeUnit.SECONDS.toMillis(30));
        case "RATE_LIMITED":
            return new PluginException(LinkStatus.ERROR_HOSTER_TEMPORARILY_UNAVAILABLE, message, waitMillis > 0 ? waitMillis : TimeUnit.MINUTES.toMillis(1));
        case "MAINTENANCE":
        case "UNAVAILABLE":
            return new PluginException(LinkStatus.ERROR_HOSTER_TEMPORARILY_UNAVAILABLE, message, waitMillis > 0 ? waitMillis : TimeUnit.MINUTES.toMillis(5));
        default:
            return new PluginException(LinkStatus.ERROR_FATAL, code + ": " + message);
        }
    }

    @Override
    public boolean checkLinks(final DownloadLink[] urls) {
        if (urls == null || urls.length == 0) {
            return false;
        }
        try {
            checkLinksAPI(urls);
        } catch (final Exception e) {
            logger.log(e);
            return false;
        }
        return true;
    }

    @SuppressWarnings("unchecked")
    private void checkLinksAPI(final DownloadLink[] urls) throws Exception {
        int index = 0;
        batchLoop: while (true) {
            final List<DownloadLink> links = new ArrayList<DownloadLink>();
            final List<String> ids = new ArrayList<String>();
            fillLoop: while (true) {
                /* Up to 100 links per request */
                if (index == urls.length || links.size() == 100) {
                    break fillLoop;
                }
                final DownloadLink link = urls[index];
                index++;
                if (VIDEO_LINKS_UNSUPPORTED && isVideoLink(link)) {
                    /* Offline without asking the API */
                    link.setAvailable(false);
                    continue fillLoop;
                }
                links.add(link);
                ids.add(getFID(link));
            }
            if (links.isEmpty()) {
                /* Only video links were left */
                break batchLoop;
            }
            final Map<String, Object> postData = new HashMap<String, Object>();
            postData.put("items", ids);
            final Object response = postJson(prepareBrowser(br.cloneBrowser(), null), "/check", postData, null, null);
            final Map<String, Object> error = getError(response);
            if (error != null) {
                throw createAPIException(error);
            }
            final List<Map<String, Object>> items = (List<Map<String, Object>>) ((Map<String, Object>) response).get("items");
            if (items.size() != links.size()) {
                /* This should never happen */
                throw new WTFException();
            }
            itemLoop: for (int i = 0; i < links.size(); i++) {
                final DownloadLink link = links.get(i);
                final Map<String, Object> item = items.get(i);
                final String status = item.get("status").toString();
                switch (status) {
                case "online":
                    link.setAvailable(true);
                    link.setFinalFileName(item.get("name").toString());
                    link.setVerifiedFileSize(((Number) item.get("size")).longValue());
                    link.setPasswordProtected(Boolean.TRUE.equals(item.get("passwordProtected")));
                    /* "sha256" is only present for files without password. */
                    final String sha256 = (String) item.get("sha256");
                    if (sha256 != null) {
                        link.setSha256Hash(sha256);
                    }
                    continue itemLoop;
                case "blocked":
                    /* File exists but is not available where the caller is: Name and size are unknown. */
                    link.setAvailable(true);
                    continue itemLoop;
                case "not_found":
                case "removed":
                case "unsupported":
                case "invalid":
                default:
                    link.setAvailable(false);
                    continue itemLoop;
                }
            }
            if (index == urls.length) {
                break batchLoop;
            }
        }
    }

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws Exception {
        checkLinksAPI(new DownloadLink[] { link });
        if (!link.isAvailable()) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        return AvailableStatus.TRUE;
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception {
        handleDownload(link, null);
    }

    @Override
    public void handlePremium(final DownloadLink link, final Account account) throws Exception {
        handleDownload(link, account);
    }

    private void handleDownload(final DownloadLink link, final Account account) throws Exception {
        requestFileInformation(link);
        /* Do not send the API key to the download URL. */
        prepareBrowser(br, null);
        if (!attemptStoredDownloadurlDownload(link, account)) {
            final Map<String, Object> result = requestLink(link, account);
            final String directurl = result.get("url").toString();
            link.setSha256Hash(result.get("sha256").toString());
            link.setProperty(PROPERTY_MAXCHUNKS, ((Number) result.get("connections")).intValue());
            dl = jd.plugins.BrowserAdapter.openDownload(br, link, directurl, this.isResumeable(link, account), this.getMaxChunks(link, account));
            final URLConnectionAdapter con = dl.getConnection();
            if (!this.looksLikeDownloadableContent(con)) {
                final int responsecode = con.getResponseCode();
                final String retryAfter = con.getHeaderField("Retry-After");
                try {
                    br.followConnection(true);
                } catch (final IOException e) {
                    logger.log(e);
                }
                switch (responsecode) {
                case 401:
                case 403:
                    /* URL lapsed, was used up by a finished download or the network changed -> ask for a new one. */
                    throw new PluginException(LinkStatus.ERROR_RETRY, "Download URL expired");
                case 429:
                    throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Too many downloads / URL already in use", parseRetryAfter(retryAfter, TimeUnit.SECONDS.toMillis(30)));
                case 503:
                    throw new PluginException(LinkStatus.ERROR_HOSTER_TEMPORARILY_UNAVAILABLE, "Server unavailable", parseRetryAfter(retryAfter, TimeUnit.MINUTES.toMillis(5)));
                default:
                    handleConnectionErrors(br, con);
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
                }
            }
            /* Keep the URL to be able to resume without requesting a new one. */
            storeDirecturl(link, account, directurl);
        }
        final String lastStopProperty = getDirecturlProperty(account) + PROPERTY_SUFFIX_LAST_STOP;
        /* -1 = started but not stopped yet. It stays if JDownloader gets killed while downloading. */
        link.setProperty(lastStopProperty, -1l);
        boolean complete = false;
        try {
            /* true = download is complete, false = stopped (e.g. paused), exception = error */
            complete = dl.startDownload();
        } finally {
            if (complete) {
                /*
                 * The server has sent the whole file over this URL, so it is used up and cannot serve another download.
                 */
                removeDirecturl(link, account);
            } else {
                link.setProperty(lastStopProperty, System.currentTimeMillis());
            }
        }
    }

    /** The download URL depends on the plan (speed), so there is one per account type. */
    private String getDirecturlProperty(final Account account) {
        return PROPERTY_DIRECTURL + "_" + (account != null ? account.getType().name() : "free");
    }

    private void storeDirecturl(final DownloadLink link, final Account account, final String directurl) {
        link.setProperty(getDirecturlProperty(account), directurl);
        /* The timestamp has to stay comparable after a restart. */
        link.setProperty(getDirecturlProperty(account) + PROPERTY_SUFFIX_TIMESTAMP, System.currentTimeMillis());
        link.removeProperty(getDirecturlProperty(account) + PROPERTY_SUFFIX_LAST_STOP);
    }

    /**
     * Returns the stored download URL of this link and account type, or null if there is none or if it is expired. </br>
     * How long a download URL works depends on whether a download has been started on it:
     * <ul>
     * <li>never started: until the deadline to start it</li>
     * <li>started: until 30 minutes after the download last stopped, at most 48 hours past that deadline</li>
     * </ul>
     * This is only what the client expects, the server has the last word: It answers 401 or 403 if a URL no longer works.
     */
    private String getStoredDirecturl(final DownloadLink link, final Account account) {
        final String url = link.getStringProperty(getDirecturlProperty(account));
        if (url == null) {
            /* Nothing stored or removed because it did not work anymore */
            return null;
        }
        /*
         * The URL parameter "e" is the deadline to start a download, in milliseconds (13 digits). It is not the end of the URL: A started
         * download may go on past it. If it is missing, assume 30 minutes from the time the URL was stored.
         */
        final String expireParameter = new Regex(url, "[?&]e=(\\d{13})(?:&|$)").getMatch(0);
        final long startDeadline;
        if (expireParameter != null) {
            startDeadline = Long.parseLong(expireParameter);
        } else {
            startDeadline = link.getLongProperty(getDirecturlProperty(account) + PROPERTY_SUFFIX_TIMESTAMP, 0) + DIRECTURL_LIFETIME_MILLIS;
        }
        /* Time at which the last download on this URL stopped: 0 = never started, -1 = started but the stop has not been recorded. */
        final long lastStop = link.getLongProperty(getDirecturlProperty(account) + PROPERTY_SUFFIX_LAST_STOP, 0);
        final long expiresAt;
        if (lastStop == 0) {
            /* Never started -> Only the deadline counts */
            expiresAt = startDeadline;
        } else if (lastStop == -1) {
            /*
             * The download is running right now or JDownloader got killed while it was running. Time of the stop is unknown: Keep the URL
             * as long as possible, trying an expired one does no harm.
             */
            expiresAt = startDeadline + DIRECTURL_MAX_RESUME_MILLIS;
        } else {
            /* Stopped, e.g. paused -> 30 minutes to resume it, but never longer than the absolute maximum */
            expiresAt = Math.min(lastStop + DIRECTURL_LIFETIME_MILLIS, startDeadline + DIRECTURL_MAX_RESUME_MILLIS);
        }
        /* Expired URLs are not removed here: A new one overwrites them, see storeDirecturl. */
        final long timeLeft = expiresAt - System.currentTimeMillis();
        if (timeLeft <= 0) {
            return null;
        } else {
            logger.info("Should still be valid until " + new Date(expiresAt) + " | Time left: " + TimeFormatter.formatMilliSeconds(timeLeft, 0));
            return url;
        }
    }

    private void removeDirecturl(final DownloadLink link, final Account account) {
        link.removeProperty(getDirecturlProperty(account));
        link.removeProperty(getDirecturlProperty(account) + PROPERTY_SUFFIX_TIMESTAMP);
        link.removeProperty(getDirecturlProperty(account) + PROPERTY_SUFFIX_LAST_STOP);
    }

    /** Tries to continue with the stored download URL. Returns false if there is none or it can no longer be used (it is removed then). */
    private boolean attemptStoredDownloadurlDownload(final DownloadLink link, final Account account) throws Exception {
        final String url = getStoredDirecturl(link, account);
        if (StringUtils.isEmpty(url)) {
            return false;
        }
        boolean valid = false;
        try {
            final Browser brc = br.cloneBrowser();
            dl = jd.plugins.BrowserAdapter.openDownload(brc, link, url, this.isResumeable(link, account), this.getMaxChunks(link, account));
            if (this.looksLikeDownloadableContent(dl.getConnection())) {
                valid = true;
                return true;
            } else {
                /* E.g. 401/403: URL lapsed, used up or network changed. */
                brc.followConnection(true);
                throw new IOException();
            }
        } catch (final InterruptedException ie) {
            throw ie;
        } catch (final Throwable e) {
            logger.log(e);
            removeDirecturl(link, account);
            return false;
        } finally {
            if (!valid) {
                try {
                    dl.getConnection().disconnect();
                } catch (final Throwable ignore) {
                }
                this.dl = null;
            }
        }
    }

    /** Asks /link for a download URL: Handles the ticket wait of free users and the password of protected files. */
    @SuppressWarnings("unchecked")
    private Map<String, Object> requestLink(final DownloadLink link, final Account account) throws Exception {
        final String fid = getFID(link);
        String ticket = null;
        String passCode = link.getDownloadPassword();
        int passwordAttempts = 0;
        Map<String, Object> result = null;
        /* Loop: Free users have to wait for a ticket, password protected files may need a password. */
        for (int i = 0; i < 10; i++) {
            final Map<String, Object> postData = new HashMap<String, Object>();
            postData.put("item", fid);
            if (passCode != null) {
                postData.put("password", passCode);
            }
            if (ticket != null) {
                postData.put("ticket", ticket);
            }
            final Object response = postJson(prepareBrowser(br.cloneBrowser(), account), "/link", postData, link, account);
            final Map<String, Object> error = getError(response);
            if (error != null) {
                final String code = error.get("code").toString();
                if (code.equals("PASSWORD_REQUIRED") || code.equals("WRONG_PASSWORD")) {
                    if (++passwordAttempts > 3) {
                        throw new PluginException(LinkStatus.ERROR_RETRY, "Wrong password entered");
                    }
                    link.setPasswordProtected(true);
                    link.setDownloadPassword(null);
                    /* A ticket is bound to the request: start over after the password was corrected. */
                    ticket = null;
                    passCode = getUserInput("Password?", link);
                    continue;
                }
                throw createAPIException(error);
            }
            final Map<String, Object> entries = (Map<String, Object>) response;
            final Map<String, Object> wait = (Map<String, Object>) entries.get("wait");
            if (wait != null) {
                ticket = wait.get("ticket").toString();
                sleep(((Number) wait.get("ms")).longValue(), link);
                continue;
            }
            result = entries;
            break;
        }
        if (result == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to obtain download URL");
        }
        if (passCode != null) {
            /* Password was accepted -> save it */
            link.setDownloadPassword(passCode);
        }
        return result;
    }

    private long parseRetryAfter(final String retryAfter, final long defaultMillis) {
        if (retryAfter != null && retryAfter.matches("\\d+")) {
            return TimeUnit.SECONDS.toMillis(Long.parseLong(retryAfter));
        } else {
            return defaultMillis;
        }
    }

    @SuppressWarnings("unchecked")
    @Override
    public AccountInfo fetchAccountInfo(final Account account) throws Exception {
        final AccountInfo ai = new AccountInfo();
        final Browser brc = prepareBrowser(br.cloneBrowser(), account);
        brc.getPage(getApiBase() + "/plan");
        final Object response = parseResponse(brc, null, account);
        final Map<String, Object> error = getError(response);
        if (error != null) {
            throw createAPIException(error);
        }
        final Map<String, Object> entries = (Map<String, Object>) response;
        if (!entries.get("plan").toString().equals("pro")) {
            account.setType(AccountType.FREE);
            /*
             * Free accounts have no traditional traffic limits but their download speed is limited.
             */
            ai.setUnlimitedTraffic();
            account.setMaxSimultanDownloads(this.getMaxSimultanFreeDownloadNum());
            return ai;
        }
        /* null = lifetime Pro */
        final Object proExpiresAt = entries.get("proExpiresAt");
        if (proExpiresAt == null) {
            account.setType(AccountType.LIFETIME);
        } else {
            account.setType(AccountType.PREMIUM);
            if (proExpiresAt instanceof Number) {
                ai.setValidUntil(((Number) proExpiresAt).longValue(), brc);
            } else {
                ai.setValidUntil(TimeFormatter.getMilliSeconds(proExpiresAt.toString(), "yyyy-MM-dd'T'HH:mm:ss.SSSX", Locale.ENGLISH), brc);
            }
        }
        /* Daily traffic is used first, then the extra traffic. Past both, downloads go on at free speed and are never stopped. */
        final long trafficLeft = ((Number) entries.get("trafficLeft")).longValue();
        final long trafficMax = ((Number) entries.get("trafficMax")).longValue();
        final long extraTrafficLeft = ((Number) entries.get("extraTrafficLeft")).longValue();
        ai.setTrafficMax(trafficMax + extraTrafficLeft);
        ai.setTrafficLeft(trafficLeft + extraTrafficLeft);
        if (extraTrafficLeft > 0) {
            /* Remember that this account has/had extra traffic: From now on it is always shown, even when it is used up. */
            account.setProperty(PROPERTY_EXTRA_TRAFFIC_SEEN, true);
        }
        final SizeUnitInterface maxSizeUnit = CFG_GUI.MAX_SIZE_UNIT.getValue();
        final StringBuilder status = new StringBuilder();
        status.append(proExpiresAt == null ? "Lifetime Pro" : "Pro");
        status.append(" | Daily: " + SIZEUNIT.formatValue(maxSizeUnit, trafficLeft) + " / " + SIZEUNIT.formatValue(maxSizeUnit, trafficMax));
        /*
         * Display extra traffic in account status text for all accounts that ever had any extra traffic (and for all that currently have
         * any extra traffic).
         */
        if (account.getBooleanProperty(PROPERTY_EXTRA_TRAFFIC_SEEN, false)) {
            status.append(" | Extra: " + SIZEUNIT.formatValue(maxSizeUnit, extraTrafficLeft));
        }
        ai.setStatus(status.toString());
        /* If daily and extra traffic are used up, the account is unavailable until the daily traffic is refilled. */
        ai.setTrafficResetTime(TimeFormatter.getMilliSeconds(entries.get("trafficResetsAt").toString(), "yyyy-MM-dd'T'HH:mm:ss.SSSX", Locale.ENGLISH), brc);
        return ai;
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        /* 3 per IP address (an IPv6 /64 counts as one) */
        return 3;
    }

    @Override
    public int getMaxSimultanPremiumDownloadNum() {
        /* 5 per Pro account (all its devices together) */
        return 5;
    }

    @Override
    protected String getAPILoginHelpURL() {
        return "https://" + getHost() + "/api?section=tools";
    }

    @Override
    public String updateAccountPassword(final Account account, final String password) {
        final String ret = super.updateAccountPassword(account, password);
        if (ret == null) {
            return null;
        }
        /* API keys are lowercase and API only accepts lowercase keys (valid key but uppercase chars = invalid). */
        return ret.toLowerCase(Locale.ROOT);
    }

    @Override
    protected boolean looksLikeValidAPIKey(final String str) {
        if (str == null) {
            return false;
        } else if (str.matches("ck_[a-f0-9]{64}")) {
            return true;
        } else {
            return false;
        }
    }
}
