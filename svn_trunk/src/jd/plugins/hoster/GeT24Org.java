package jd.plugins.hoster;

import java.io.IOException;
import java.text.ParseException;
import java.text.SimpleDateFormat;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.TimeZone;
import java.util.concurrent.TimeUnit;

import org.appwork.exceptions.WTFException;
import org.appwork.storage.JSonMapperException;
import org.appwork.storage.TypeRef;
import org.appwork.utils.Hash;
import org.appwork.utils.StringUtils;
import org.jdownloader.plugins.controller.LazyPlugin;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.http.Request;
import jd.http.requests.DeleteRequest;
import jd.nutils.encoding.Encoding;
import jd.plugins.Account;
import jd.plugins.Account.AccountType;
import jd.plugins.AccountInfo;
import jd.plugins.AccountInvalidException;
import jd.plugins.AccountRequiredException;
import jd.plugins.AccountUnavailableException;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.MultiHostHost;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;
import jd.plugins.components.MultiHosterManagement;

@HostPlugin(revision = "$Revision: 41665 $", interfaceVersion = 3, names = { "get24.org" }, urls = { "" })
public class GeT24Org extends PluginForHost {
    private static final String          VERSION = "0.0.4";
    private static MultiHosterManagement mhm     = new MultiHosterManagement("get24.org");

    public GeT24Org(PluginWrapper wrapper) {
        super(wrapper);
        this.enablePremium(getBaseURL() + "/pricing");
    }

    private String getBaseURL() {
        return "https://" + getHost();
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        br.getHeaders().put("User-Agent", "Jdownloader " + VERSION);
        return br;
    }

    @Override
    public String getAGBLink() {
        return getBaseURL() + "/terms";
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.MULTIHOST, LazyPlugin.FEATURE.USERNAME_IS_EMAIL };
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        return true;
    }

    public int getMaxChunks(final DownloadLink link, final Account account) {
        /* Chunk limit the API gave us for the stored directurl, default: 1 */
        final int apiChunks = link.getIntegerProperty(getMaxChunksProperty(), 1);
        /* Negative value = "up to x chunks" */
        return apiChunks > 1 ? -apiChunks : 1;
    }

    private String getMaxChunksProperty() {
        return this.getHost() + "maxchunks";
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return 1;
    }

    @Override
    public AvailableStatus requestFileInformation(DownloadLink parameter) throws Exception {
        return AvailableStatus.UNCHECKABLE;
    }

    @Override
    public void handleFree(DownloadLink link) throws Exception {
        throw new AccountRequiredException();
    }

    @Override
    public void handlePremium(final DownloadLink link, final Account account) throws Exception {
        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
    }

    @Override
    public AccountInfo fetchAccountInfo(final Account account) throws Exception {
        if (StringUtils.isEmpty(account.getUser()) || StringUtils.isEmpty(account.getPass())) {
            throw new AccountInvalidException("Wrong login or password");
        }
        final Map<String, Object> entries = postLoginApi(account);
        final AccountInfo ai = new AccountInfo();
        final String plan = entries.get("plan").toString();
        if ("free".equalsIgnoreCase(plan)) {
            account.setType(AccountType.FREE);
        } else {
            account.setType(AccountType.PREMIUM);
            ai.setValidUntil(parseUtcTimestamp(entries.get("date_expire").toString()));
        }
        ai.setStatus("Plan: " + plan);
        Object leftRaw = entries.get("transfer_left_gib");
        if (leftRaw == null) {
            leftRaw = entries.get("transfer_left");
        }
        Object maxRaw = entries.get("transfer_max_gib");
        if (maxRaw == null) {
            maxRaw = entries.get("transfer_max");
        }
        final Number leftObj = (Number) leftRaw;
        final Number maxObj = (Number) maxRaw;
        final double transferLeftGib = Math.max(0.0d, leftObj.doubleValue());
        final double transferMaxGib = Math.max(0.0d, maxObj.doubleValue());
        ai.setTrafficLeft((long) (transferLeftGib * 1024d * 1024d * 1024d));
        ai.setTrafficMax((long) (transferMaxGib * 1024d * 1024d * 1024d));
        account.setMaxSimultanDownloads(3);
        account.setConcurrentUsePossible(true);
        br.getPage(getBaseURL() + "/api/hosts/enabled");
        final List<Object> rawHosts;
        try {
            rawHosts = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.LIST);
        } catch (final JSonMapperException | ClassCastException e) {
            throw new AccountUnavailableException(e, "Invalid hosts list response", TimeUnit.MINUTES.toMillis(5));
        }
        if (rawHosts == null) {
            throw new AccountUnavailableException("Invalid hosts list response", TimeUnit.MINUTES.toMillis(5));
        }
        final List<MultiHostHost> supportedHosts = new ArrayList<MultiHostHost>();
        for (final Object hostObj : rawHosts) {
            if (hostObj != null) {
                supportedHosts.add(new MultiHostHost(hostObj.toString()));
            }
        }
        ai.setMultiHostSupportV2(this, supportedHosts);
        return ai;
    }

    @Override
    public void handleMultiHost(final DownloadLink link, final Account account) throws Exception {
        final String directurlproperty = this.getHost() + "directurl";
        final String storedDirecturl = link.getStringProperty(directurlproperty);
        String directurl = null;
        if (storedDirecturl != null) {
            logger.info("Re-using stored directurl: " + storedDirecturl);
            try {
                dl = jd.plugins.BrowserAdapter.openDownload(this.br, link, storedDirecturl, this.isResumeable(link, account), this.getMaxChunks(link, account));
                if (this.looksLikeDownloadableContent(dl.getConnection())) {
                    directurl = storedDirecturl;
                } else {
                    br.followConnection(true);
                    dl = null;
                    link.removeProperty(directurlproperty);
                }
            } catch (final Exception e) {
                if (e instanceof InterruptedException) {
                    throw e;
                }
                logger.log(e);
                dl = null;
                link.removeProperty(directurlproperty);
            }
        }
        if (directurl == null) {
            final Map<String, Object> entries = requestDownload(link, account);
            final Object urlObj = entries.get("url");
            directurl = urlObj != null ? urlObj.toString() : null;
            if (StringUtils.isEmpty(directurl)) {
                mhm.handleErrorGeneric(account, link, "Failed to find final downloadurl", 5, TimeUnit.MINUTES.toMillis(5));
                /* Unreachable code */
                throw new WTFException();
            }
            /* Optional field per API: fall back to plugin default if absent */
            link.removeProperty(getMaxChunksProperty());
            final Object maxChunksObj = entries.get("max_chunks");
            if (maxChunksObj instanceof Number) {
                final int apiChunks = ((Number) maxChunksObj).intValue();
                link.setProperty(getMaxChunksProperty(), apiChunks);
            }
            dl = jd.plugins.BrowserAdapter.openDownload(this.br, link, directurl, this.isResumeable(link, account), this.getMaxChunks(link, account));
            if (!this.looksLikeDownloadableContent(dl.getConnection())) {
                br.followConnection(true);
                mhm.handleErrorGeneric(account, link, "Final downloadlink did not lead to file", 5, TimeUnit.MINUTES.toMillis(5));
                /* Unreachable code */
                throw new WTFException();
            }
            link.setProperty(directurlproperty, directurl);
        }
        dl.startDownload();
    }

    @SuppressWarnings("unchecked")
    private Map<String, Object> requestDownload(final DownloadLink link, final Account account) throws IOException, PluginException, InterruptedException {
        final String targetUrl = link.getDefaultPlugin().buildExternalDownloadURL(link, this);
        final Map<String, Object> payload = new HashMap<String, Object>();
        payload.put("email", account.getUser());
        payload.put("passwd_sha256", Hash.getSHA256(account.getPass()));
        payload.put("links", Collections.singletonList(targetUrl));
        final Map<String, Object> postResp = checkRequestsApi(loadRequestsApi(br.createJSonPostRequest(getBaseURL() + "/api/requests", payload), link), account, link);
        final Map<String, Object> item = ((List<Map<String, Object>>) postResp.get("requests")).get(0);
        String state = item.get("state").toString();
        /* Absent on immediate POST rejections */
        final Object requestIdObj = item.get("request_id");
        if (requestIdObj != null) {
            logger.info("Request " + ((Number) requestIdObj).longValue() + " state: " + state);
        } else {
            logger.info("Request state: " + state);
        }
        if ("ready".equals(state)) {
            return item;
        }
        if ("failed".equals(state) || "cancelled".equals(state)) {
            handleRequestError(extractReason(item), account, link);
            /* Unreachable code */
            throw new WTFException();
        }
        final long requestId = ((Number) item.get("request_id")).longValue();
        final String requestKey = String.valueOf(requestId);
        final String pollUrl = getBaseURL() + "/api/requests?ids=" + requestKey + "&" + buildAuthQuery(account);
        String lastState = state;
        String statusLabel = formatStateLabel(state);
        long pollAfterMs = TimeUnit.SECONDS.toMillis(2);
        boolean ended = false;
        boolean lastPollFailed = false;
        try {
            link.getLinkStatus().setStatusText(statusLabel);
            while (true) {
                sleep(pollAfterMs, link, statusLabel);
                final Map<String, Object> pollRaw;
                try {
                    pollRaw = loadRequestsApi(br.createGetRequest(pollUrl), link);
                } catch (final IOException | PluginException e) {
                    /* One failed poll (network error, 5xx, non-JSON answer) is retried; a second failure in a row gives up */
                    if (lastPollFailed) {
                        throw e;
                    }
                    lastPollFailed = true;
                    logger.log(e);
                    continue;
                }
                lastPollFailed = false;
                final Map<String, Object> pollResp = checkRequestsApi(pollRaw, account, link);
                final long pollAfterSec = ((Number) pollResp.get("poll_after")).longValue();
                pollAfterMs = TimeUnit.SECONDS.toMillis(Math.max(1L, pollAfterSec));
                final Map<String, Object> requestsMap = (Map<String, Object>) pollResp.get("requests");
                final Map<String, Object> entry = (Map<String, Object>) requestsMap.get(requestKey);
                state = entry.get("state").toString();
                if (!state.equals(lastState)) {
                    lastState = state;
                    logger.info("Request " + requestId + " state: " + state);
                }
                switch (state) {
                case "ready":
                    ended = true;
                    return entry;
                case "failed":
                case "cancelled":
                    ended = true;
                    handleRequestError(extractReason(entry), account, link);
                    /* Unreachable code */
                    throw new WTFException();
                default:
                    statusLabel = formatStateLabel(state);
                    link.getLinkStatus().setStatusText(statusLabel);
                    break;
                }
            }
        } finally {
            link.getLinkStatus().setStatusText(null);
            /*
             * Any exit before the Request ended (user abort, network error, unexpected response) cancels it: otherwise it keeps its
             * Queue slot until the server abandons it after 10 minutes, and the retry's new Request waits behind it.
             */
            if (!ended) {
                cancelRequest(requestId, account);
            }
        }
    }

    private void cancelRequest(final long requestId, final Account account) {
        logger.info("Cancelling request " + requestId);
        final Browser brc = this.br.cloneBrowser();
        brc.setConnectTimeout((int) TimeUnit.SECONDS.toMillis(5));
        brc.setReadTimeout((int) TimeUnit.SECONDS.toMillis(5));
        brc.setAllowedResponseCodes(new int[] { 400, 401, 403, 404, 409, 429 });
        final String cancelUrl = getBaseURL() + "/api/requests/" + requestId + "?" + buildAuthQuery(account);
        final Thread cancelThread = new Thread(new Runnable() {
            @Override
            public void run() {
                try {
                    brc.getPage(new DeleteRequest(cancelUrl));
                } catch (final Throwable ignore) {
                }
            }
        }, "GeT24Cancel-" + requestId);
        cancelThread.setDaemon(true);
        cancelThread.start();
    }

    private String buildAuthQuery(final Account account) {
        return "email=" + Encoding.urlEncode(account.getUser()) + "&passwd_sha256=" + Hash.getSHA256(account.getPass());
    }

    private String formatStateLabel(final String state) {
        switch (state) {
        case "waiting for a Queue slot":
            return "Waiting for its turn";
        case "waiting for Drive space":
            return "Waiting for Drive space";
        case "waiting for a Route slot":
            return "Waiting for a free connection";
        case "waiting for the next try":
            return "Waiting for the next try";
        case "waiting for the Hoster daily limit":
            return "Waiting for hoster daily limit";
        case "waiting for Transfer":
            return "Waiting for transfer";
        case "preparing":
            return "Preparing";
        case "fetching":
            return "Fetching";
        default:
            return state;
        }
    }

    private Map<String, Object> postLoginApi(final Account account) throws IOException, PluginException {
        br.setAllowedResponseCodes(new int[] { 400, 403, 429 });
        try {
            br.postPage(getBaseURL() + "/api/login", buildAuthQuery(account));
        } finally {
            br.setAllowedResponseCodes(new int[0]);
        }
        final Map<String, Object> entries = readApiJson(null);
        if (Boolean.TRUE.equals(entries.get("ok"))) {
            return entries;
        }
        handleLoginError(entries);
        /* Unreachable code */
        throw new WTFException();
    }

    private void handleLoginError(final Map<String, Object> entries) throws PluginException {
        final String reason = extractReason(entries);
        /* Legacy /api/login returns space-separated credential error strings */
        switch (reason) {
        case "invalid credentials":
        case "missing credentials":
            throw new AccountInvalidException("Wrong login or password");
        default:
            throw new AccountUnavailableException(reason, TimeUnit.MINUTES.toMillis(10));
        }
    }

    private Map<String, Object> loadRequestsApi(final Request req, final DownloadLink link) throws IOException, PluginException {
        br.setAllowedResponseCodes(new int[] { 400, 401, 403, 404, 429 });
        try {
            br.getPage(req);
        } finally {
            br.setAllowedResponseCodes(new int[0]);
        }
        return readApiJson(link);
    }

    private Map<String, Object> checkRequestsApi(final Map<String, Object> entries, final Account account, final DownloadLink link) throws PluginException, InterruptedException {
        if (Boolean.TRUE.equals(entries.get("ok"))) {
            return entries;
        }
        handleRequestError(extractReason(entries), account, link);
        /* Unreachable code */
        throw new WTFException();
    }

    private Map<String, Object> readApiJson(final DownloadLink link) throws PluginException {
        final Map<String, Object> entries;
        try {
            entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
        } catch (final JSonMapperException | ClassCastException e) {
            if (link == null) {
                throw new AccountUnavailableException(e, "Invalid API response", TimeUnit.MINUTES.toMillis(5));
            }
            throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Invalid API response", TimeUnit.MINUTES.toMillis(5), e);
        }
        if (entries == null) {
            if (link == null) {
                throw new AccountUnavailableException("Invalid API response", TimeUnit.MINUTES.toMillis(5));
            }
            throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Invalid API response", TimeUnit.MINUTES.toMillis(5));
        }
        return entries;
    }

    private String extractReason(final Map<String, Object> entries) {
        /* Optional on unexpected server errors */
        final Object reasonObj = entries.get("reason");
        return reasonObj != null ? reasonObj.toString() : "unknown_error";
    }

    private void handleRequestError(final String reason, final Account account, final DownloadLink link) throws PluginException, InterruptedException {
        switch (reason) {
        case "invalid_credentials":
            throw new AccountInvalidException("Wrong login or password");
        case "user_not_activated":
            throw new AccountInvalidException("Email not activated");
        case "too_many_failed_attempts":
            throw new AccountUnavailableException("Too many failed attempts", TimeUnit.MINUTES.toMillis(10));
        case "no_transfer":
            throw new AccountUnavailableException("Daily limit exceeded", TimeUnit.MINUTES.toMillis(5));
        case "daily_request_limit_exceeded":
            throw new AccountUnavailableException("Daily request limit exceeded", TimeUnit.MINUTES.toMillis(15));
        case "premium_required":
        case "premium_x_required":
        case "host_daily_limit_exceeded":
        case "host_not_supported":
        case "host_disabled":
        case "torrent_drive_only":
            mhm.putError(account, link, TimeUnit.MINUTES.toMillis(5), reason);
            /* Unreachable code */
            throw new WTFException();
        case "host_dead":
            /* The hoster itself has shut down: not a multihoster problem, and it does not come back within minutes */
            mhm.putError(account, link, TimeUnit.HOURS.toMillis(1), "Hoster has shut down");
            /* Unreachable code */
            throw new WTFException();
        case "wrong_url":
            throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Wrong URL", TimeUnit.MINUTES.toMillis(5));
        case "file_removed":
        case "paywall_required":
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND, "File offline according to multihoster");
        default:
            mhm.handleErrorGeneric(account, link, reason, 5, TimeUnit.MINUTES.toMillis(5));
            /* Unreachable code */
            throw new WTFException();
        }
    }

    private long parseUtcTimestamp(final String rawDate) throws ParseException {
        /*
         * TODO: A date without time ("yyyy-MM-dd") is parsed as 00:00 UTC of that day, so the account expires one day too early. Probably
         * add one day for this format.
         */
        final String[] patterns = new String[] { "yyyy-MM-dd HH:mm:ss", "yyyy-MM-dd" };
        for (final String pattern : patterns) {
            try {
                final SimpleDateFormat sdf = new SimpleDateFormat(pattern, Locale.ENGLISH);
                sdf.setTimeZone(TimeZone.getTimeZone("UTC"));
                sdf.setLenient(false);
                return sdf.parse(rawDate.trim()).getTime();
            } catch (final ParseException ignore) {
            }
        }
        throw new ParseException("Unparseable date_expire: " + rawDate, 0);
    }
}
