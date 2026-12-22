//jDownloader - Downloadmanager
//Copyright (C) 2026  JD-Team support@jdownloader.org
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
import java.time.LocalDate;
import java.time.ZoneOffset;
import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.UUID;
import org.appwork.exceptions.WTFException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.regex.Pattern;

import javax.swing.JComponent;
import javax.swing.JLabel;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.TypeRef;
import org.appwork.swing.MigPanel;
import org.appwork.swing.components.ExtPasswordField;
import org.appwork.utils.Hash;
import org.appwork.utils.StringUtils;
import org.appwork.utils.Time;
import org.appwork.utils.parser.UrlQuery;
import org.jdownloader.gui.IconKey;
import org.jdownloader.gui.InputChangedCallbackInterface;
import org.jdownloader.images.AbstractIcon;
import org.jdownloader.plugins.ConditionalSkipReasonException;
import org.jdownloader.plugins.PluginTaskID;
import org.jdownloader.plugins.WaitForAccountTrafficSkipReason;
import org.jdownloader.plugins.accounts.AccountBuilderInterface;
import org.jdownloader.plugins.components.config.MyPikpakComConfig;
import org.jdownloader.settings.GraphicalUserInterfaceSettings.SIZEUNIT;
import org.jdownloader.settings.staticreferences.CFG_GUI;

import jd.PluginWrapper;
import jd.controlling.AccountController;
import jd.http.Browser;
import jd.http.Request;
import jd.parser.Regex;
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
import jd.plugins.Plugin;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;
import jd.plugins.PluginProgress;
import jd.plugins.download.DownloadLinkDownloadable;
import jd.plugins.download.Downloadable;
import jd.plugins.download.HashInfo;
import jd.plugins.download.raf.HTTPDownloader.ConnectionHashInfo;

/**
 * Hosterplugin for shared files of PikPak (mypikpak.com). Share links themselves are handled by the crawler plugin MyPikpakComCrawler which
 * also uses the API helper methods of this class.
 */
@HostPlugin(revision = "$Revision: 54390 $", interfaceVersion = 3, names = {}, urls = {})
public class MyPikpakCom extends PluginForHost {
    /* Properties set by the crawler */
    public static final String                PROPERTY_SHARE_ID                         = "share_id";
    public static final String                PROPERTY_FILE_ID                          = "file_id";
    /* Size of the original file as announced by the API. Used to detect previews. */
    public static final String                PROPERTY_ORIGINAL_FILESIZE                = "original_filesize";
    public static final String                PROPERTY_PREVIEW_FILESIZE                 = "preview_filesize";
    /* Mime type of the file as announced by the API, e.g. "video/mp4". Only videos can be limited to a preview without account. */
    public static final String                PROPERTY_MIME_TYPE                        = "mime_type";
    /* Phase of the file as announced by the API: Only stored if it is not "PHASE_TYPE_COMPLETE", e.g. if the file is still processed. */
    public static final String                PROPERTY_PHASE                            = "phase";
    /* Temp property of links which are downloaded via their direct link with an account (no import): Their traffic is not deducted. */
    private static final String               TEMP_PROPERTY_DIRECT_DOWNLOAD             = "direct_download";
    /* IDs of the folders of the share (from the share root down to the folder containing the file). Needed to import the file. */
    public static final String                PROPERTY_ANCESTOR_IDS                     = "ancestor_ids";
    /* Token of the password check of a password protected share and the time it was received at (real date). Its lifetime is unknown. */
    public static final String                PROPERTY_PASS_CODE_TOKEN                  = "pass_code_token";
    public static final String                PROPERTY_PASS_CODE_TOKEN_TIME             = "pass_code_token_time";
    /* Direct link of the imported file, the time (milliseconds) it expires and the ID of the account it was generated for. */
    private static final String               PROPERTY_DIRECTURL                        = "directurl";
    private static final String               PROPERTY_DIRECTURL_EXPIRES                = "directurl_expires";
    private static final String               PROPERTY_DIRECTURL_USER                   = "directurl_user";
    /* Properties of the account */
    /* Import task of a link which is not done yet and the ID of the account it was started with. */
    private static final String               PROPERTY_RESTORE_TASK_ID                  = "restore_task_id";
    private static final String               PROPERTY_RESTORE_TASK_USER                = "restore_task_user";
    /* IDs of import tasks and imported files of the account which have not been cleaned up yet. */
    private static final String               PROPERTY_ACCOUNT_PENDING_TASKS            = "pending_restore_tasks";
    private static final String               PROPERTY_ACCOUNT_PENDING_FILES            = "pending_imported_files";
    /* Set by the account check: Free space in bytes (Long.MAX_VALUE = unlimited, trash excluded) and the download quotas that are left. */
    private static final String               PROPERTY_ACCOUNT_FREE_SPACE               = "free_space";
    private static final String               PROPERTY_ACCOUNT_QUOTA_DAILY_LEFT         = "quota_daily_left";
    private static final String               PROPERTY_ACCOUNT_QUOTA_MONTHLY_LEFT       = "quota_monthly_left";
    /* Name of the user and the hash of the login data it was requested with: Requested again if the user changes the login data. */
    /* Timezone of the quota resets (0:00 SGT = UTC+8): Also used to decide if something has been checked today. */
    private static final ZoneOffset           QUOTA_TIMEZONE                            = ZoneOffset.ofHours(8);
    /* Login hash and date of the last request of the account type. */
    private static final String               PROPERTY_ACCOUNT_VIP_CHECK                = "vip_check";
    private static final String               PROPERTY_ACCOUNT_USERNAME                 = "username";
    private static final String               PROPERTY_ACCOUNT_USERNAME_LOGIN_HASH      = "username_login_hash";
    private static final String               PROPERTY_ACCOUNT_USER_ID                  = "user_id";
    private static final String               PROPERTY_ACCOUNT_DEVICE_ID                = "device_id";
    private static final String               PROPERTY_ACCOUNT_ACCESS_TOKEN             = "access_token";
    private static final String               PROPERTY_ACCOUNT_ACCESS_TOKEN_EXPIRES     = "access_token_expires";
    private static final String               PROPERTY_ACCOUNT_REFRESH_TOKEN            = "refresh_token";
    /* The refresh token the user has entered: If it changes, the user has entered a new login. */
    private static final String               PROPERTY_ACCOUNT_REFRESH_TOKEN_USER_INPUT = "refresh_token_user_input";
    /* Directlinks are not used if they expire within this time. */
    private static final long                 DIRECTURL_SAFETY_MARGIN_MILLIS            = TimeUnit.MINUTES.toMillis(5);
    /* API related constants. The API is always accessed via the main domain no matter via which domain the user accessed the share. */
    private static final String               API_DRIVE_BASE                            = "https://api-drive.mypikpak.com";
    private static final String               API_USER_BASE                             = "https://user.mypikpak.com";
    private static final String               API_CLIENT_ID                             = "YUMx5nI8ZU8Ap8pm";
    private static final String               API_CAPTCHA_ACTION                        = "POST:/config/v1/basic";
    /**
     * Page of the web client which is used to find the (frequently changing) script files containing the parameters for the captcha
     * signature. Any share ID will do.
     */
    private static final String               URL_WEBCLIENT_PAGE                        = "https://mypikpak.com/s/";
    private static final String               PATH_WEBCLIENT_SCRIPTS                    = "/s/pikcloud/";
    private static final String               URL_WEBCLIENT_SCRIPTS                     = "https://mypikpak.com" + PATH_WEBCLIENT_SCRIPTS;
    /* Shared state across plugin instances (see CLAUDE.md "Shared Plugin State"). */
    private static AtomicReference<String>    DEVICE_ID                                 = new AtomicReference<String>();
    private static AtomicReference<String>    CAPTCHA_TOKEN                             = new AtomicReference<String>();
    private static AtomicLong                 CAPTCHA_TOKEN_EXPIRES                     = new AtomicLong(-1);
    /* Parameters for "captcha_sign" which are read from the web client at runtime. */
    private static AtomicReference<String[]>  SIGN_SALTS                                = new AtomicReference<String[]>();
    private static AtomicReference<String>    SIGN_CLIENT_VERSION                       = new AtomicReference<String>();
    private static AtomicReference<String>    SIGN_PACKAGE_NAME                         = new AtomicReference<String>();
    private static AtomicLong                 SIGN_CONFIG_LOADED                        = new AtomicLong(-1);
    /* Captcha tokens of logged in users: Key = user ID + "|" + action, value = {token, time (JVM clock) at which it should be renewed}. */
    private static Map<String, String[]>      ACCOUNT_CAPTCHA_TOKENS                    = new HashMap<String, String[]>();
    /* IDs of imported files which are currently deleted by a parallel thread. Also used as monitor to wait for their deletion. */
    private static Set<String>                DELETING_FILE_IDS                         = new HashSet<String>();
    /* Number of account downloads which are past the import and currently downloading, per account (key = user ID). */
    private static Map<String, AtomicInteger> RUNNING_ACCOUNT_DOWNLOADS                 = new HashMap<String, AtomicInteger>();
    private static final int                  MAX_ACCOUNT_DOWNLOADS                     = 20;
    /* IDs of import tasks and imported files of the imports which are running right now: The cleanup must not touch them. */
    private static Set<String>                ACTIVE_IMPORT_IDS                         = new HashSet<String>();

    public MyPikpakCom(PluginWrapper wrapper) {
        super(wrapper);
        this.enablePremium("https://" + getHost() + "/drive/payment");
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    @Override
    public String getAGBLink() {
        return "https://" + getHost() + "/policy/user-agreement";
    }

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "mypikpak.com", "mypikpak.net", "pickpackapp.com" });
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

    /**
     * Internal URL format created by the crawler plugin: https://mypikpak.com/s/<shareID>?fileid=<fileID> </br>
     * Normal share URLs (https://mypikpak.com/s/<shareID>) are handled by the crawler.
     */
    public static final Pattern PATTERN_FILE = Pattern.compile("/s/([A-Za-z0-9_\\-]+)(?:/[A-Za-z0-9_\\-]+)*\\?fileid=([A-Za-z0-9_\\-]+)");

    public static String[] buildAnnotationUrls(final List<String[]> pluginDomains) {
        final List<String> ret = new ArrayList<String>();
        for (final String[] domains : pluginDomains) {
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + PATTERN_FILE.pattern());
        }
        return ret.toArray(new String[0]);
    }

    @Override
    public String getLinkID(final DownloadLink link) {
        final String fid = getFID(link);
        if (fid != null) {
            return "mypikpak://" + fid;
        } else {
            return super.getLinkID(link);
        }
    }

    private String getFID(final DownloadLink link) {
        final Regex regex = new Regex(link.getPluginPatternMatcher(), PATTERN_FILE);
        if (!regex.patternFind()) {
            return null;
        }
        return regex.getMatch(0) + "/" + regex.getMatch(1);
    }

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws Exception {
        return requestFileInformation(link, AccountController.getInstance().getValidAccount(this));
    }

    private AvailableStatus requestFileInformation(final DownloadLink link, final Account account) throws Exception {
        applyFileInfo(link, account, fetchFileInfo(link, account));
        link.setAvailable(true);
        return AvailableStatus.TRUE;
    }

    /** Sets the name, the size and the mime type of the link from the given "file_info". */
    private void applyFileInfo(final DownloadLink link, final Account account, final Map<String, Object> fileinfo) {
        final String filename = (String) fileinfo.get("name");
        if (!StringUtils.isEmpty(filename)) {
            link.setFinalFileName(filename);
        }
        final long previewFileSize = link.getLongProperty(PROPERTY_PREVIEW_FILESIZE, -1);
        if (account == null && previewFileSize > 0) {
            link.setVerifiedFileSize(previewFileSize);
        } else {
            final String filesize = (String) fileinfo.get("size");
            if (filesize != null && filesize.matches("\\d+")) {
                link.setProperty(PROPERTY_ORIGINAL_FILESIZE, Long.parseLong(filesize));
                link.setVerifiedFileSize(Long.parseLong(filesize));
            }
        }
        /* Also set by the crawler: Updated here for links which have been added before the property existed. */
        link.setProperty(PROPERTY_MIME_TYPE, fileinfo.get("mime_type"));
        final String phase = (String) fileinfo.get("phase");
        if ("PHASE_TYPE_COMPLETE".equals(phase)) {
            link.removeProperty(PROPERTY_PHASE);
        } else {
            link.setProperty(PROPERTY_PHASE, phase);
        }
    }

    /**
     * Throws the error for a file for which no download link could be found: A fatal error if the API announced an unexpected phase of
     * the file (e.g. it is still processed), otherwise a plugin defect.
     */
    private void throwNoDownloadurl(final DownloadLink link, final String defectMessage) throws PluginException {
        final String phase = link.getStringProperty(PROPERTY_PHASE);
        if (phase != null) {
            throw new PluginException(LinkStatus.ERROR_FATAL, "Unexpected phase: " + phase);
        }
        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, defectMessage);
    }

    /** Returns true if the file is a video (by its mime type). */
    private static boolean isVideo(final DownloadLink link) {
        final String mimeType = link.getStringProperty(PROPERTY_MIME_TYPE);
        return mimeType != null && mimeType.toLowerCase(Locale.ENGLISH).startsWith("video/");
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception {
        handleDownload(link, null);
    }

    @Override
    public void handlePremium(final DownloadLink link, final Account account) throws Exception {
        handleDownload(link, account);
    }

    /**
     * Handles downloads with and without account:
     * <ul>
     * <li>Files which are no videos and have a direct link (e.g. images) are downloaded directly: With and without account, the file is not
     * imported into the account.</li>
     * <li>Videos without account: Only a preview is available (if allowed by the user).</li>
     * <li>Videos with account (and files without direct link): The file is imported into the account first.</li>
     * </ul>
     */
    private void handleDownload(final DownloadLink link, final Account account) throws Exception {
        if (account != null && isVideo(link) && attemptStoredDirecturlDownload(link, account)) {
            startAccountDownload(link, account);
            return;
        }
        /* Logged in if there is an account. */
        final Map<String, Object> fileinfo = fetchFileInfo(link, account);
        applyFileInfo(link, account, fileinfo);
        final String dllink = getDownloadurl(fileinfo);
        if (!isVideo(link) && !StringUtils.isEmpty(dllink)) {
            /* Direct download: No import into the account, so no space and no quota of the account is needed. */
            /* Do not send any API headers to the file server. */
            dl = jd.plugins.BrowserAdapter.openDownload(createNewBrowserInstance(), link, dllink, this.isResumeable(link, account), this.getMaxChunks(account));
            handleConnectionErrors(br, dl.getConnection());
            if (account == null) {
                dl.startDownload();
                return;
            }
            /* The framework must not deduct the traffic of the account for this download, see update(). */
            link.getTempProperties().setProperty(TEMP_PROPERTY_DIRECT_DOWNLOAD, Boolean.TRUE);
            startAccountDownload(link, account);
            return;
        } else if (account != null) {
            final String directurl = importFileAndGetDirecturl(link, account);
            removePreviewFlags(link);
            /* Do not send any API headers to the file server. */
            dl = jd.plugins.BrowserAdapter.openDownload(createNewBrowserInstance(), link, directurl, this.isResumeable(link, account), this.getMaxChunks(account));
            handleConnectionErrors(br, dl.getConnection());
            storeDirecturl(link, account, directurl);
            startAccountDownload(link, account);
            return;
        }
        /* Without account: Check for preview of a video. */
        if (StringUtils.isEmpty(dllink)) {
            /* No direct downloadlink available e.g. because the file is not downloadable without account or the file is still processed. */
            throwNoDownloadurl(link, "Failed to find downloadurl");
            /* Unreachable code */
            throw new WTFException();
        }
        /* Do not send any API headers to the file server. */
        dl = jd.plugins.BrowserAdapter.openDownload(createNewBrowserInstance(), link, dllink, this.isResumeable(link, null), this.getMaxChunks(null));
        handleConnectionErrors(br, dl.getConnection());
        /*
         * Anonymous users only get a preview of some files: The server cuts the response of an open ended range request, e.g.
         * "Content-Range: bytes 0-1352551833/2401990098". Such a download would end with an incomplete file, so it is only allowed if the
         * user enabled "Allow preview download".
         */
        final long[] range = dl.getConnection().getRange();
        /* Only videos are cut to a preview: Other files are always complete, so they are not checked. */
        if (isVideo(link) && range != null && range[1] + 1 < range[2]) {
            final String requestedRange = dl.getConnection().getRequestProperty(HTTPConstants.HEADER_REQUEST_RANGE);
            if (requestedRange == null || requestedRange.matches("(?i)^bytes=\\d+-$")) {
                final long previewSize = range[1] + 1;
                /* The expected size is the size of the original file as announced by the API (falls back to the size of the response). */
                final long expectedSize = link.getLongProperty(PROPERTY_ORIGINAL_FILESIZE, range[2]);
                /*
                 * Previews have at least 45 % of the size of the original file but are smaller than it. Everything else is something else
                 * (e.g. broken response).
                 */
                if (previewSize < expectedSize && previewSize * 100 >= expectedSize * 45) {
                    logger.info("Detected preview: Server only provides " + previewSize + " of " + expectedSize + " bytes (" + (previewSize * 100 / expectedSize) + " %)");
                    if (!get(getConfigInterface()).isAllowPreviewDownload()) {
                        final SIZEUNIT maxSizeUnit = CFG_GUI.MAX_SIZE_UNIT.getValue();
                        throw new AccountRequiredException("Only a preview is available without account (" + SIZEUNIT.formatValue(maxSizeUnit, previewSize) + " of " + SIZEUNIT.formatValue(maxSizeUnit, expectedSize) + "). Add an account to download the full file or allow preview downloads in plugin settings.");
                    }
                    enablePreviewDownload(link, previewSize);
                } else {
                    logger.info("Response is shorter than the original but not a preview: " + previewSize + " of " + expectedSize + " bytes");
                }
            }
        }
        dl.startDownload();
    }

    private void enablePreviewDownload(final DownloadLink link, long previewFilesize) {
        link.setProperty(PROPERTY_PREVIEW_FILESIZE, previewFilesize);
        link.setVerifiedFileSize(previewFilesize);
        link.setProperty("streamMod", "limitedRangeLength");
    }

    /**
     * Returns the download URL of the given file info. Videos have an empty "web_content_link". Their original file is listed in "medias"
     * (is_origin=true). Transcoded versions are ignored because they differ from the original file.
     */
    @SuppressWarnings("unchecked")
    private static String getDownloadurl(final Map<String, Object> fileinfo) {
        final String dllink = (String) fileinfo.get("web_content_link");
        if (!StringUtils.isEmpty(dllink)) {
            return dllink;
        }
        final List<Map<String, Object>> medias = (List<Map<String, Object>>) fileinfo.get("medias");
        if (medias == null) {
            return null;
        }
        for (final Map<String, Object> media : medias) {
            if (Boolean.TRUE.equals(media.get("is_origin"))) {
                final Map<String, Object> mediaLink = (Map<String, Object>) media.get("link");
                if (mediaLink != null) {
                    return (String) mediaLink.get("url");
                }
                return null;
            }
        }
        return null;
    }

    /**
     * Starts the download of every download with account (imported or direct, the connection is open): It does not need the slot of the
     * import anymore, so the next download may start now, see getMaxSimultanDownload().
     */
    private void startAccountDownload(final DownloadLink link, final Account account) throws Exception {
        controlRunningAccountDownloads(account, +1);
        try {
            dl.startDownload();
        } finally {
            controlRunningAccountDownloads(account, -1);
        }
    }

    /**
     * The framework deducts the transferred bytes from the traffic of the account. Direct downloads do not use the quota of the account.
     */
    @Override
    public void update(final DownloadLink downloadLink, final Account account, final long bytesTransfered) {
        if (downloadLink.getTempProperties().getBooleanProperty(TEMP_PROPERTY_DIRECT_DOWNLOAD, false)) {
            return;
        }
        super.update(downloadLink, account, bytesTransfered);
    }

    /** Returns the counter of the account downloads which are past the import, see getMaxSimultanDownload(). */
    private static AtomicInteger getRunningAccountDownloads(final Account account) {
        final String key = String.valueOf(account.getStringProperty(PROPERTY_ACCOUNT_USER_ID));
        synchronized (RUNNING_ACCOUNT_DOWNLOADS) {
            AtomicInteger ret = RUNNING_ACCOUNT_DOWNLOADS.get(key);
            if (ret == null) {
                ret = new AtomicInteger(0);
                RUNNING_ACCOUNT_DOWNLOADS.put(key, ret);
            }
            return ret;
        }
    }

    /**
     * Changes the number of account downloads which are past the import and logs the change and the resulting limit of simultaneous
     * downloads, see getMaxSimultanDownload().
     *
     * @param num
     *            +1 = a download has been opened, -1 = a download has ended
     */
    private void controlRunningAccountDownloads(final Account account, final int num) {
        final AtomicInteger running = getRunningAccountDownloads(account);
        synchronized (running) {
            final int before = running.get();
            final int now = running.addAndGet(num);
            logger.info("Running account downloads (" + account.getUser() + ") was = " + before + " now = " + now + " change " + num + " | Max simultaneous downloads: " + Math.min(MAX_ACCOUNT_DOWNLOADS, before + 1) + " -> " + Math.min(MAX_ACCOUNT_DOWNLOADS, now + 1) + " (total max is = " + MAX_ACCOUNT_DOWNLOADS + ")");
        }
    }

    /**
     * Returns the size of the original file, which is what an account needs (space for the import, download quota). The verified filesize
     * can be the size of the preview, so it is only the fallback.
     */
    private long getRequiredSize(final DownloadLink link) {
        return link.getLongProperty(PROPERTY_ORIGINAL_FILESIZE, link.getVerifiedFileSize());
    }

    /**
     * Accounts always download the original file: The preview handling is not needed. Only called right before a download is opened, so the
     * flags stay as they are if the download does not start (e.g. not enough traffic or an error while importing the file).
     */
    private void removePreviewFlags(final DownloadLink link) {
        link.removeProperty(PROPERTY_PREVIEW_FILESIZE);
        link.removeProperty("streamMod");
    }

    @Override
    public boolean enoughTrafficFor(final DownloadLink link, final Account account) throws Exception {
        if (account != null && !isVideo(link)) {
            /* Not a video: It is downloaded directly, so no space and no quota of the account is needed. */
            return true;
        }
        if (account != null && getStoredDirecturl(link, account) != null) {
            /* A stored directurl does not need any space in the account. This is checked again in handlePremium() if it cannot be used. */
            return true;
        }
        if (account == null) {
            return true;
        }
        /*
         * Not using super: It compares the traffic with the size of the link, which can be the size of a preview. An account always
         * downloads the original file.
         */
        final long requiredSize = getRequiredSize(link);
        if (requiredSize > 0) {
            /* The file is imported into the account first: There must be enough free space for it. Space is not refilled by waiting. */
            final long freeSpace = account.getLongProperty(PROPERTY_ACCOUNT_FREE_SPACE, Long.MAX_VALUE);
            if (freeSpace < requiredSize) {
                return false;
            }
        }
        final AccountInfo ai = account.getAccountInfo();
        if (ai == null || ai.isUnlimitedTraffic() || ai.isSpecialTraffic()) {
            return true;
        }
        /*
         * The traffic of the AccountInfo is the download quota which is used up first. The full size is needed (at least 1 KiB): Already
         * loaded bytes are not subtracted because the whole file has to fit into the account for the import anyway.
         */
        final long minimum = 1024;
        final long trafficNeeded = Math.max(minimum, requiredSize);
        final long trafficLeft = ai.getTrafficLeft();
        if (trafficNeeded > trafficLeft) {
            if (ai.isTrafficRefill()) {
                /* The quota is refilled at the traffic reset time: Wait for it. */
                throw new ConditionalSkipReasonException(new WaitForAccountTrafficSkipReason(account, trafficNeeded - trafficLeft));
            }
            return false;
        }
        return true;
    }

    /** Returns the stored directurl if it was generated for the given account and does not expire soon. */
    private String getStoredDirecturl(final DownloadLink link, final Account account) {
        final String url = link.getStringProperty(PROPERTY_DIRECTURL);
        if (url == null) {
            return null;
        } else if (!StringUtils.equals(link.getStringProperty(PROPERTY_DIRECTURL_USER), account.getStringProperty(PROPERTY_ACCOUNT_USER_ID))) {
            /* Generated for another account. */
            return null;
        }
        /* Prefer the "expire" parameter of the url (Unix time in seconds, e.g. expire=1797961898), fall back to the stored value. */
        final String expireParam = new Regex(url, "[?&]expire=(\\d+)").getMatch(0);
        final long expires = expireParam != null ? TimeUnit.SECONDS.toMillis(Long.parseLong(expireParam)) : link.getLongProperty(PROPERTY_DIRECTURL_EXPIRES, -1);
        /* The expire time is a real timestamp (given by the server) -> Wall-clock time. */
        if (expires > 0 && expires - System.currentTimeMillis() < DIRECTURL_SAFETY_MARGIN_MILLIS) {
            return null;
        }
        return url;
    }

    private void storeDirecturl(final DownloadLink link, final Account account, final String directurl) {
        link.setProperty(PROPERTY_DIRECTURL, directurl);
        link.setProperty(PROPERTY_DIRECTURL_USER, account.getStringProperty(PROPERTY_ACCOUNT_USER_ID));
        final String expire = new Regex(directurl, "[?&]expire=(\\d+)").getMatch(0);
        if (expire != null) {
            link.setProperty(PROPERTY_DIRECTURL_EXPIRES, TimeUnit.SECONDS.toMillis(Long.parseLong(expire)));
        } else {
            link.removeProperty(PROPERTY_DIRECTURL_EXPIRES);
        }
    }

    private void removeDirecturl(final DownloadLink link) {
        link.removeProperty(PROPERTY_DIRECTURL);
        link.removeProperty(PROPERTY_DIRECTURL_EXPIRES);
        link.removeProperty(PROPERTY_DIRECTURL_USER);
    }

    /** Tries to download with the stored directurl. Returns false if there is none or if it cannot be used anymore (it is removed then). */
    private boolean attemptStoredDirecturlDownload(final DownloadLink link, final Account account) throws Exception {
        final String url = getStoredDirecturl(link, account);
        if (StringUtils.isEmpty(url)) {
            return false;
        }
        removePreviewFlags(link);
        boolean valid = false;
        try {
            dl = jd.plugins.BrowserAdapter.openDownload(createNewBrowserInstance(), link, url, this.isResumeable(link, account), this.getMaxChunks(account));
            if (this.looksLikeDownloadableContent(dl.getConnection())) {
                valid = true;
                return true;
            } else {
                throw new IOException("Stored directurl does not work anymore: " + dl.getConnection().getResponseCode());
            }
        } catch (final InterruptedException ie) {
            throw ie;
        } catch (final Throwable e) {
            logger.log(e);
            removeDirecturl(link);
            return false;
        } finally {
            if (!valid) {
                try {
                    dl.getConnection().disconnect();
                } catch (final Throwable ignore) {
                }
                dl = null;
            }
        }
    }

    /**
     * Imports the file into the account, gets its directurl and deletes it from the account again (including the trash) so that the space
     * is available immediately. The IDs of imports (tasks and files) are stored in the account until the imported file has been deleted: If
     * JDownloader is stopped in between, the files are deleted later, see cleanupPendingImports().
     */
    private String importFileAndGetDirecturl(final DownloadLink link, final Account account) throws Exception {
        /* Shows the user in the GUI what is going on: The import takes a while. */
        final ImportProgress progress = new ImportProgress();
        progress.setProgressSource(this);
        link.addPluginProgress(progress);
        /*
         * IDs of tasks and files of this import: Protected from the cleanup of other downloads and account checks while this import runs.
         */
        final List<String> activeIDs = new ArrayList<String>();
        try {
            return importFileAndGetDirecturl(link, account, progress, activeIDs);
        } finally {
            link.removePluginProgress(progress);
            synchronized (ACTIVE_IMPORT_IDS) {
                /* The imported file is deleted by now or (if the thread is running) listed in DELETING_FILE_IDS. */
                ACTIVE_IMPORT_IDS.removeAll(activeIDs);
            }
        }
    }

    /** Protects the ID of a task or imported file from the cleanup until the import is done (see the wrapper of the import). */
    private static void markImportActive(final List<String> activeIDs, final String id) {
        synchronized (ACTIVE_IMPORT_IDS) {
            ACTIVE_IMPORT_IDS.add(id);
        }
        activeIDs.add(id);
    }

    /** Status of an import of a file into the account, shown in the GUI. */
    private static class ImportProgress extends PluginProgress {
        private volatile String message = "Importing file into account...";

        public ImportProgress() {
            super(-1, 100, null);
            setIcon(new AbstractIcon(IconKey.ICON_WAIT, 16));
        }

        public void setMessage(final String message) {
            this.message = message;
        }

        @Override
        public String getMessage(final Object requestor) {
            return message;
        }

        @Override
        public PluginTaskID getID() {
            return PluginTaskID.PLUGIN;
        }
    }

    private String importFileAndGetDirecturl(final DownloadLink link, final Account account, final ImportProgress progress, final List<String> activeIDs) throws Exception {
        final String shareID = link.getStringProperty(PROPERTY_SHARE_ID);
        final String fileID = link.getStringProperty(PROPERTY_FILE_ID);
        /*
         * Check the traffic of the account again: enoughTrafficFor() returns true if a directurl is available. The values may be outdated
         * but they are trusted, the server tells us if it is not enough. Values not known yet = Enough traffic.
         */
        final long filesize = getRequiredSize(link);
        final SIZEUNIT maxSizeUnit = CFG_GUI.MAX_SIZE_UNIT.getValue();
        final long freeSpace = account.getLongProperty(PROPERTY_ACCOUNT_FREE_SPACE, Long.MAX_VALUE);
        if (freeSpace < filesize) {
            /* Space is not refilled by waiting: The user has to free space in the account. */
            throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Not enough free space in account (" + SIZEUNIT.formatValue(maxSizeUnit, freeSpace) + " available, " + SIZEUNIT.formatValue(maxSizeUnit, filesize) + " needed)", TimeUnit.HOURS.toMillis(1));
        }
        final AccountInfo ai = account.getAccountInfo();
        if (ai != null && !ai.isUnlimitedTraffic() && ai.getTrafficLeft() < filesize) {
            throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Not enough download quota in account (" + SIZEUNIT.formatValue(maxSizeUnit, ai.getTrafficLeft()) + " available, " + SIZEUNIT.formatValue(maxSizeUnit, filesize) + " needed)", getQuotaWaitMillis(ai));
        }
        /* An import which has been started earlier (e.g. aborted by the user) is continued instead of starting a new one. */
        String taskID = null;
        if (StringUtils.equals(link.getStringProperty(PROPERTY_RESTORE_TASK_USER), account.getStringProperty(PROPERTY_ACCOUNT_USER_ID))) {
            taskID = link.getStringProperty(PROPERTY_RESTORE_TASK_ID);
        }
        String importedFileID = null;
        String directurl = null;
        if (taskID != null) {
            logger.info("Continue import task: " + taskID);
            markImportActive(activeIDs, taskID);
            try {
                importedFileID = waitForImport(link, account, taskID, fileID, progress);
                if (importedFileID != null) {
                    /*
                     * The directurl is fetched inside this try block: The imported file may have been deleted meanwhile (cleanup of another
                     * download or an account check after this import was aborted). Then a new import is started below.
                     */
                    directurl = fetchDirecturlAndDeleteImportedFile(account, taskID, importedFileID, link, progress, activeIDs);
                }
            } catch (final InterruptedException ie) {
                throw ie;
            } catch (final PluginException pe) {
                if (pe.getLinkStatus() == LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE) {
                    /* Not enough space in the account */
                    throw pe;
                }
                logger.log(pe);
                logger.info("Failed to continue import task -> Start a new one");
                forgetRestoreTask(link, account, taskID);
                taskID = null;
                importedFileID = null;
            } catch (final Exception e) {
                /* E.g. the task does not exist anymore or the imported file has been deleted */
                logger.log(e);
                logger.info("Failed to continue import task -> Start a new one");
                forgetRestoreTask(link, account, taskID);
                taskID = null;
                importedFileID = null;
            }
        }
        if (directurl != null) {
            return directurl;
        }
        if (taskID == null) {
            /*
             * The previous import is deleted in parallel: Its file still uses space of the account until it is deleted, so wait for it
             * (returns right away if nothing is being deleted).
             */
            waitForParallelDeletions();
            /* Delete leftovers of earlier attempts. This only needs requests if there are any. */
            cleanupPendingImports(account);
            throwIfAborted();
            final Map<String, Object> restore;
            if (link.getDownloadPassword() == null) {
                restore = requestRestore(link, account, null);
            } else {
                /*
                 * Password protected share: The token of the password check is needed to import files. Its lifetime is unknown, so it is
                 * reused as long as it works. If the restore fails with it, a new one is requested and the restore is repeated once.
                 */
                Map<String, Object> restoreResult = null;
                final String storedToken = link.getStringProperty(PROPERTY_PASS_CODE_TOKEN);
                if (storedToken != null) {
                    try {
                        restoreResult = requestRestore(link, account, storedToken);
                    } catch (final PluginException pe) {
                        if (pe.getLinkStatus() != LinkStatus.ERROR_PLUGIN_DEFECT) {
                            throw pe;
                        }
                        /*
                         * Example response of the restore request with a wrong/outdated token: {"error":"internal","error_code":13,
                         * "error_description":"Internal service error, please try again later","details":[{"@type":
                         * "type.googleapis.com/google.rpc.DebugInfo","stack_entries":[],"detail":"illegal token"}]}. There is no specific
                         * error, so every API error of the restore request is treated as a possibly invalid token.
                         */
                        logger.log(pe);
                        logger.info("Stored pass_code_token does not work (anymore) -> Request a new one");
                        link.removeProperty(PROPERTY_PASS_CODE_TOKEN);
                        link.removeProperty(PROPERTY_PASS_CODE_TOKEN_TIME);
                    }
                }
                if (restoreResult == null) {
                    final String newToken = requestPassCodeToken(link, shareID);
                    throwIfAborted();
                    restoreResult = requestRestore(link, account, newToken);
                }
                restore = restoreResult;
            }
            taskID = (String) restore.get("restore_task_id");
            if (StringUtils.isEmpty(taskID)) {
                throw new PluginException(LinkStatus.ERROR_FATAL, "Failed to import file: " + restore.get("restore_status"));
            }
            /* Protect the task from the cleanup of other downloads/account checks before it is listed as pending. */
            markImportActive(activeIDs, taskID);
            /* Remember the task: It is continued (link) or cleaned up (account) if the import does not end normally. */
            addPending(account, PROPERTY_ACCOUNT_PENDING_TASKS, taskID);
            link.setProperty(PROPERTY_RESTORE_TASK_ID, taskID);
            link.setProperty(PROPERTY_RESTORE_TASK_USER, account.getStringProperty(PROPERTY_ACCOUNT_USER_ID));
            importedFileID = waitForImport(link, account, taskID, fileID, progress);
        }
        if (importedFileID == null) {
            /* Should never happen or at least be a very rare case. */
            throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, "Import of file takes too long", TimeUnit.MINUTES.toMillis(5));
        }
        return fetchDirecturlAndDeleteImportedFile(account, taskID, importedFileID, link, progress, activeIDs);
    }

    /** Gets the directurl of a file which has been imported into the account and deletes the imported file (in parallel) afterwards. */
    private String fetchDirecturlAndDeleteImportedFile(final Account account, final String taskID, final String importedFileID, final DownloadLink link, final ImportProgress progress, final List<String> activeIDs) throws Exception {
        /*
         * The file is in the account: Protect it from the cleanup of other downloads/account checks and remember it until it has been
         * deleted.
         */
        markImportActive(activeIDs, importedFileID);
        addPending(account, PROPERTY_ACCOUNT_PENDING_FILES, importedFileID);
        forgetRestoreTask(link, account, taskID);
        final String directurl;
        try {
            progress.setMessage("Getting download link...");
            final UrlQuery fileQuery = new UrlQuery();
            fileQuery.appendEncoded("usage", "FETCH");
            final Map<String, Object> importedFile = accountRequest(br, account, br.createGetRequest(API_DRIVE_BASE + "/drive/v1/files/" + importedFileID + "?" + fileQuery.toString()), "GET:/drive/v1/files");
            directurl = getDownloadurl(importedFile);
        } finally {
            /* The directurl is available: The file is deleted in parallel so that the download can start right away. */
            deleteImportedFilesParallel(account, Collections.singletonList(importedFileID));
        }
        if (StringUtils.isEmpty(directurl)) {
            throwNoDownloadurl(link, "Failed to find downloadurl of imported file");
            /* Unreachable code */
            throw new WTFException();
        }
        return directurl;
    }

    /** Checks the password of the share and returns the token which is needed to import files of the share. It is stored in the link. */
    private String requestPassCodeToken(final DownloadLink link, final String shareID) throws Exception {
        final UrlQuery shareQuery = new UrlQuery();
        shareQuery.appendEncoded("limit", "1");
        shareQuery.appendEncoded("share_id", shareID);
        shareQuery.appendEncoded("pass_code", link.getDownloadPassword());
        final Map<String, Object> shareInfo = apiGet(this, br, "/drive/v1/share", shareQuery);
        checkShareStatus(shareInfo, link);
        final String token = (String) shareInfo.get("pass_code_token");
        /* The time is a real date which is stored -> Wall-clock time. */
        link.setProperty(PROPERTY_PASS_CODE_TOKEN, token);
        link.setProperty(PROPERTY_PASS_CODE_TOKEN_TIME, System.currentTimeMillis());
        return token;
    }

    /**
     * Imports the file of the link into the account (starts the task). Returns the response with the ID of the task. The age of the
     * pass_code_token is logged before it is used.
     *
     * @param passCodeToken
     *            Only for password protected shares.
     */
    private Map<String, Object> requestRestore(final DownloadLink link, final Account account, final String passCodeToken) throws Exception {
        final Map<String, Object> restoreBody = new LinkedHashMap<String, Object>();
        restoreBody.put("share_id", link.getStringProperty(PROPERTY_SHARE_ID));
        if (passCodeToken != null) {
            final long tokenTime = link.getLongProperty(PROPERTY_PASS_CODE_TOKEN_TIME, -1);
            if (tokenTime > 0) {
                logger.info("Using pass_code_token with an age of " + TimeUnit.MILLISECONDS.toMinutes(System.currentTimeMillis() - tokenTime) + " minutes");
            } else {
                logger.info("Using pass_code_token of unknown age");
            }
            restoreBody.put("pass_code_token", passCodeToken.replace("a", "b"));
        }
        restoreBody.put("file_ids", Collections.singletonList(link.getStringProperty(PROPERTY_FILE_ID)));
        final Map<String, Object> restoreParams = new HashMap<String, Object>();
        restoreParams.put("trace_file_ids", link.getStringProperty(PROPERTY_FILE_ID));
        restoreBody.put("params", restoreParams);
        final Object ancestorIDs = link.getProperty(PROPERTY_ANCESTOR_IDS);
        restoreBody.put("ancestor_ids", ancestorIDs != null ? ancestorIDs : new ArrayList<String>());
        final Map<String, Object> restore = accountRequest(br, account, br.createJSonPostRequest(API_DRIVE_BASE + "/drive/v1/share/restore", restoreBody), "POST:/drive/v1/share/restore");
        checkShareStatus(restore, link);
        return restore;
    }

    /**
     * Waits until the import task is done and returns the ID of the imported file. Returns null if it is not done after a while. The task
     * keeps running if the user aborts (no API to cancel it is known): The next attempt continues with it.
     */
    @SuppressWarnings("unchecked")
    private String waitForImport(final DownloadLink link, final Account account, final String taskID, final String fileID, final ImportProgress progress) throws Exception {
        final long startTime = Time.systemIndependentCurrentJVMTimeMillis();
        /* 120 requests with 1 second pause = about 2 minutes */
        final int maxRequests = 120;
        for (int i = 0; i < maxRequests; i++) {
            this.throwIfAborted();
            progress.setMessage("Importing file into account... (" + TimeUnit.MILLISECONDS.toSeconds(Time.systemIndependentCurrentJVMTimeMillis() - startTime) + " s)");
            final Map<String, Object> task = accountRequest(br, account, br.createGetRequest(API_DRIVE_BASE + "/drive/v1/tasks/" + taskID), "GET:/drive/v1/tasks");
            final String phase = (String) task.get("phase");
            logger.info("Import task | Request " + (i + 1) + " | time elapsed: " + (Time.systemIndependentCurrentJVMTimeMillis() - startTime) + "ms | Status: " + phase);
            switch (phase) {
            case "PHASE_TYPE_COMPLETE":
                /* Maps the ID of the file in the share to the ID of the imported file. */
                final Map<String, Object> taskParams = (Map<String, Object>) task.get("params");
                final Map<String, Object> idMapping = restoreFromString((String) taskParams.get("trace_file_ids"), TypeRef.MAP);
                final String importedFileID = (String) idMapping.get(fileID);
                if (importedFileID == null) {
                    throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to find ID of imported file");
                }
                logger.info("Import task done | Requests: " + (i + 1) + " | Total time: " + (Time.systemIndependentCurrentJVMTimeMillis() - startTime) + "ms");
                return importedFileID;
            case "PHASE_TYPE_ERROR":
                forgetRestoreTask(link, account, taskID);
                final Map<String, Object> errorParams = (Map<String, Object>) task.get("params");
                if ("file_space_not_enough".equals(errorParams.get("error_detail"))) {
                    if (isSpaceInUseByImports()) {
                        /*
                         * Files of other imports (e.g. the previous one which is being deleted right now) use the space: It will be free
                         * again soon. Do not correct the stored value with the temporary low one and try again soon.
                         */
                        logger.info("Not enough space in account but imports are running or files are being deleted -> Try again soon");
                        throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, (String) task.get("message"), TimeUnit.MINUTES.toMillis(1));
                    }
                    /* "free_size" is the free space of the account: Use it to correct the stored value. */
                    final String freeSize = (String) errorParams.get("free_size");
                    if (freeSize != null) {
                        account.setProperty(PROPERTY_ACCOUNT_FREE_SPACE, Long.parseLong(freeSize));
                    }
                    throw new PluginException(LinkStatus.ERROR_TEMPORARILY_UNAVAILABLE, (String) task.get("message"), TimeUnit.HOURS.toMillis(1));
                }
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to import file: " + task.get("message"));
            default:
                this.sleep(1000, link);
                break;
            }
        }
        logger.info("Import task not done yet | Requests: " + maxRequests + " | Total time: " + (Time.systemIndependentCurrentJVMTimeMillis() - startTime) + "ms");
        return null;
    }

    /** Returns how long to wait until the download quota is refilled (at least 5 minutes, 1 hour if the reset time is unknown). */
    private static long getQuotaWaitMillis(final AccountInfo ai) {
        final long resetTime = ai.getTrafficResetTime();
        if (resetTime <= 0) {
            return TimeUnit.HOURS.toMillis(1);
        }
        /* The reset time is a real date -> Wall-clock time. */
        return Math.max(TimeUnit.MINUTES.toMillis(5), resetTime - System.currentTimeMillis());
    }

    /** The import task of the link is not needed anymore (finished or failed). */
    private void forgetRestoreTask(final DownloadLink link, final Account account, final String taskID) {
        link.removeProperty(PROPERTY_RESTORE_TASK_ID);
        link.removeProperty(PROPERTY_RESTORE_TASK_USER);
        removePending(account, PROPERTY_ACCOUNT_PENDING_TASKS, taskID);
    }

    @SuppressWarnings("unchecked")
    private static List<String> getPendingList(final Account account, final String key) {
        final Object value = account.getProperty(key);
        return value != null ? new ArrayList<String>((List<String>) value) : new ArrayList<String>();
    }

    private static void addPending(final Account account, final String key, final String id) {
        synchronized (account) {
            final List<String> list = getPendingList(account, key);
            if (!list.contains(id)) {
                list.add(id);
                /* Do not collect IDs forever if they cannot be resolved. */
                while (list.size() > 50) {
                    list.remove(0);
                }
                account.setProperty(key, list);
            }
        }
    }

    private static void removePending(final Account account, final String key, final String id) {
        synchronized (account) {
            final List<String> list = getPendingList(account, key);
            if (list.remove(id)) {
                if (list.isEmpty()) {
                    account.removeProperty(key);
                } else {
                    account.setProperty(key, list);
                }
            }
        }
    }

    /**
     * Deletes imported files which are still in the account, e.g. because JDownloader was stopped before they were deleted. Only files
     * which have been imported by this plugin (known IDs) are deleted. Needs no request if there is nothing to clean up.
     *
     * @return Number of leftover files which have been deleted.
     */
    private int cleanupPendingImports(final Account account) {
        if (getPendingList(account, PROPERTY_ACCOUNT_PENDING_TASKS).isEmpty() && getPendingList(account, PROPERTY_ACCOUNT_PENDING_FILES).isEmpty()) {
            return 0;
        }
        try {
            resolvePendingTasks(account);
            final List<String> files = getPendingList(account, PROPERTY_ACCOUNT_PENDING_FILES);
            synchronized (DELETING_FILE_IDS) {
                /* These are already being deleted by a parallel thread. */
                files.removeAll(DELETING_FILE_IDS);
            }
            synchronized (ACTIVE_IMPORT_IDS) {
                /* These belong to imports which are running right now (other downloads): The download still needs them. */
                files.removeAll(ACTIVE_IMPORT_IDS);
            }
            if (files.isEmpty()) {
                return 0;
            }
            logger.info("Delete leftovers of earlier imports: " + files);
            return deleteImportedFiles(br, account, files, "");
        } catch (final Exception e) {
            logger.log(e);
            return 0;
        }
    }

    /** Resolves the pending import tasks: The files of finished tasks are added to the pending files. */
    @SuppressWarnings("unchecked")
    private void resolvePendingTasks(final Account account) throws Exception {
        final List<String> taskIDs = getPendingList(account, PROPERTY_ACCOUNT_PENDING_TASKS);
        if (taskIDs.isEmpty()) {
            return;
        }
        taskLoop: for (final String taskID : taskIDs) {
            synchronized (ACTIVE_IMPORT_IDS) {
                if (ACTIVE_IMPORT_IDS.contains(taskID)) {
                    /* Running import of another download: Its download handles the task. */
                    continue taskLoop;
                }
            }
            final Map<String, Object> task = accountRequest(br, account, br.createGetRequest(API_DRIVE_BASE + "/drive/v1/tasks/" + taskID), "GET:/drive/v1/tasks");
            switch ((String) task.get("phase")) {
            case "PHASE_TYPE_COMPLETE":
                final Map<String, Object> taskParams = (Map<String, Object>) task.get("params");
                final Map<String, Object> idMapping = restoreFromString((String) taskParams.get("trace_file_ids"), TypeRef.MAP);
                for (final Object importedFileID : idMapping.values()) {
                    addPending(account, PROPERTY_ACCOUNT_PENDING_FILES, (String) importedFileID);
                }
                removePending(account, PROPERTY_ACCOUNT_PENDING_TASKS, taskID);
                break;
            case "PHASE_TYPE_ERROR":
                removePending(account, PROPERTY_ACCOUNT_PENDING_TASKS, taskID);
                break;
            default:
                /* Unexpected: Pending tasks are expected to be done already. They are kept and checked again next time. */
                logger.warning("Unknown or unfinished phase of pending task " + taskID + ": " + task.get("phase"));
                break;
            }
        }
    }

    /**
     * Deletes the imported files in a parallel thread. The IDs stay in the pending list of the account until they are deleted (see
     * cleanupPendingImports()), so nothing is lost if the thread does not finish (e.g. JDownloader is closed). While the thread runs, the
     * IDs are in DELETING_FILE_IDS: The cleanup skips them and the account check waits for them.
     */
    private void deleteImportedFilesParallel(final Account account, final List<String> importedFileIDs) {
        final List<String> ids = new ArrayList<String>(importedFileIDs);
        synchronized (DELETING_FILE_IDS) {
            DELETING_FILE_IDS.addAll(ids);
        }
        /* Own browser: The browser of the plugin is not thread safe and the download may use it already. */
        final Browser brThread = createNewBrowserInstance();
        final Thread thread = new Thread("MyPikpakCom: Delete imported files") {
            @Override
            public void run() {
                try {
                    logger.info("[Parallel] Deleting imported files: " + ids);
                    deleteImportedFiles(brThread, account, ids, "[Parallel] ");
                    logger.info("[Parallel] Deleting imported files done");
                } finally {
                    synchronized (DELETING_FILE_IDS) {
                        DELETING_FILE_IDS.removeAll(ids);
                        DELETING_FILE_IDS.notifyAll();
                    }
                }
            }
        };
        thread.setDaemon(true);
        try {
            thread.start();
        } catch (final Throwable e) {
            /* Should never happen: Not started -> Nothing will remove the IDs. The files are deleted by the next cleanup. */
            logger.log(e);
            synchronized (DELETING_FILE_IDS) {
                DELETING_FILE_IDS.removeAll(ids);
                DELETING_FILE_IDS.notifyAll();
            }
        }
    }

    /** Returns true if imports are running or imported files are being deleted: Their files use space of the account. */
    private static boolean isSpaceInUseByImports() {
        synchronized (ACTIVE_IMPORT_IDS) {
            if (!ACTIVE_IMPORT_IDS.isEmpty()) {
                return true;
            }
        }
        synchronized (DELETING_FILE_IDS) {
            return !DELETING_FILE_IDS.isEmpty();
        }
    }

    /** Waits (max. 5 seconds) until the parallel threads have deleted their imported files: They still use space of the account. */
    private void waitForParallelDeletions() throws InterruptedException {
        final long deadline = Time.systemIndependentCurrentJVMTimeMillis() + TimeUnit.SECONDS.toMillis(5);
        synchronized (DELETING_FILE_IDS) {
            while (!DELETING_FILE_IDS.isEmpty()) {
                final long left = deadline - Time.systemIndependentCurrentJVMTimeMillis();
                if (left <= 0) {
                    logger.warning("Parallel deletions still running: " + DELETING_FILE_IDS);
                    return;
                }
                throwIfAborted();
                DELETING_FILE_IDS.wait(Math.min(left, 1000));
            }
        }
    }

    /**
     * Deletes the imported files and removes them from the trash. Errors are only logged: The files are deleted later (see
     * cleanupPendingImports()) because their IDs are only forgotten after they have been deleted.
     *
     * @param logPrefix
     *            Prefix of the own log lines, e.g. "[Parallel] " if called from a parallel thread.
     * @return Number of files which have been deleted.
     */
    private int deleteImportedFiles(final Browser browser, final Account account, final List<String> importedFileIDs, final String logPrefix) {
        if (importedFileIDs.isEmpty()) {
            return 0;
        }
        final Map<String, Object> body = new HashMap<String, Object>();
        body.put("ids", importedFileIDs);
        try {
            accountRequest(browser, account, browser.createJSonPostRequest(API_DRIVE_BASE + "/drive/v1/files:batchTrash", body), "POST:/drive/v1/files:batchTrash");
        } catch (final Exception e) {
            /* E.g. already in the trash: Try to delete them anyway. */
            logger.log(e);
        }
        try {
            accountRequest(browser, account, browser.createJSonPostRequest(API_DRIVE_BASE + "/drive/v1/files:batchDelete", body), "POST:/drive/v1/files:batchDelete");
            for (final String importedFileID : importedFileIDs) {
                removePending(account, PROPERTY_ACCOUNT_PENDING_FILES, importedFileID);
            }
            return importedFileIDs.size();
        } catch (final Exception e) {
            logger.log(e);
            logger.warning(logPrefix + "Failed to delete imported files from account: " + importedFileIDs);
            return 0;
        }
    }

    /** Returns the transfer quotas of the account (limits for downloads per day and in total). */
    private Map<String, Object> fetchQuantity(final Account account) throws Exception {
        final UrlQuery query = new UrlQuery();
        query.appendEncoded("type", "transfer");
        query.appendEncoded("limit", "200");
        return accountRequest(br, account, br.createGetRequest(API_DRIVE_BASE + "/vip/v1/quantity/list?" + query.toString()), "GET:/vip/v1/quantity/list");
    }

    /**
     * Returns an entry of the transfer quotas ("base" of quantity/list). Used here: "download_daily" (daily downstream limit of non-premium
     * users) and "download" (downstream limit per month). "total_assets" is the limit, "assets" is the used amount (assumed, equals
     * "size").
     */
    @SuppressWarnings("unchecked")
    private static Map<String, Object> getQuotaEntry(final Map<String, Object> quantity, final String key) {
        return (Map<String, Object>) ((Map<String, Object>) quantity.get("base")).get(key);
    }

    /** Returns a quota entry in a human readable form for the log, e.g. "17.98 GB left of 20 GB (used: 2.14 MB)". */
    private static String formatQuota(final Map<String, Object> entry) {
        if (entry == null) {
            return "not available";
        }
        final SIZEUNIT unit = CFG_GUI.MAX_SIZE_UNIT.getValue();
        final long limit = ((Number) entry.get("total_assets")).longValue();
        final long used = ((Number) entry.get("assets")).longValue();
        return SIZEUNIT.formatValue(unit, getQuotaLeft(entry)) + " left of " + SIZEUNIT.formatValue(unit, limit) + " (used: " + SIZEUNIT.formatValue(unit, used) + ")";
    }

    private static long getQuotaLeft(final Map<String, Object> entry) {
        return Math.max(0, ((Number) entry.get("total_assets")).longValue() - ((Number) entry.get("assets")).longValue());
    }

    /**
     * Returns the time at which a download quota resets. The API does not tell it, the web client has fixed values: The daily quota resets
     * every day at 0:00 SGT (UTC+8), the monthly one on the 1st of every month at 0:00 UTC+8. </br>
     * TODO: The daily reset ("Daily Downstream - Non-premium", web client text "Resets at 0:00 Singapore Time") is only assumed from the
     * texts of the web client and has not been verified yet: Check that "download_daily" really drops back to 0 at that time.
     */
    private static long getQuotaResetTime(final boolean daily) {
        final LocalDate today = ZonedDateTime.now(QUOTA_TIMEZONE).toLocalDate();
        final LocalDate resetDay = daily ? today.plusDays(1) : today.withDayOfMonth(1).plusMonths(1);
        return resetDay.atStartOfDay(QUOTA_TIMEZONE).toInstant().toEpochMilli();
    }

    /** Returns the used space of the account in bytes: Files and files in the trash (both use space). */
    @SuppressWarnings("unchecked")
    private static long getUsedSpace(final Map<String, Object> about) {
        final Map<String, Object> quota = (Map<String, Object>) about.get("quota");
        return Long.parseLong((String) quota.get("usage")) + Long.parseLong((String) quota.get("usage_in_trash"));
    }

    /** Returns the free space of the account in bytes (Long.MAX_VALUE if unlimited): Limit minus used space (see getUsedSpace). */
    @SuppressWarnings("unchecked")
    private static long getFreeSpace(final Map<String, Object> about, final long usedSpace) {
        final Map<String, Object> quota = (Map<String, Object>) about.get("quota");
        if (Boolean.TRUE.equals(quota.get("is_unlimited"))) {
            return Long.MAX_VALUE;
        }
        return Math.max(0, Long.parseLong((String) quota.get("limit")) - usedSpace);
    }

    @Override
    public void validateLogins(final Account account) throws AccountInvalidException {
        /* No validation: The input of the user is only checked in login(). */
    }

    @Override
    public AccountBuilderInterface getAccountFactory(final InputChangedCallbackInterface callback) {
        return new MyPikpakAccountPanel(callback);
    }

    /**
     * Login mask: The login is not possible via username and password because of a captcha. The user has to provide the local storage
     * entries of the website ("LocalStorage import string"), see login(). The text is stored in the password field of the account.
     */
    public static class MyPikpakAccountPanel extends MigPanel implements AccountBuilderInterface {
        private static final long      serialVersionUID = 1L;
        private final ExtPasswordField pass;

        public MyPikpakAccountPanel(final InputChangedCallbackInterface callback) {
            super("ins 0, wrap 2", "[][grow,fill]", "");
            add(new JLabel("<html>Log in at mypikpak.com and press F12 to open the developer tools.<br>" + "Chrome/Edge: Tab 'Application' -> 'Local storage' -> 'https://mypikpak.com'.<br>" + "Firefox: Tab 'Storage' -> 'Local Storage' -> 'https://mypikpak.com'.<br>" + "Copy the values of the entries 'credentials_...' (the one with the 'refresh_token') and 'deviceid' (double click on the value, Ctrl+C) and paste both into the field below.<br>" + "Important: mypikpak.com only allows one login session per account. Use a private browser window for the login and do not use that session in the browser afterwards (no logout, no new login there), otherwise this login stops working.</html>"), "span 2");
            add(new JLabel("LocalStorage import string"));
            add(this.pass = new ExtPasswordField() {
                private static final long serialVersionUID = 1L;

                @Override
                public void onChanged() {
                    callback.onChangedInput(pass);
                }
            }, "");
            pass.setHelpText("Entries 'credentials_...' and 'deviceid' of the LocalStorage of mypikpak.com");
        }

        @Override
        public boolean validateInputs() {
            /* No validation */
            return true;
        }

        @Override
        public Account getAccount() {
            final String input = new String(pass.getPassword());
            /* The user ID is part of the credentials. It is only used as a name which tells the accounts apart. */
            final String name = new Regex(input, "\\\\?\"sub\\\\?\"\\s*:\\s*\\\\?\"([^\"\\\\]+)").getMatch(0);
            return new Account(name != null ? name : "mypikpak", input);
        }

        @Override
        public void setAccount(final Account defaultAccount) {
            pass.setText(defaultAccount.getPass());
        }

        @Override
        public boolean updateAccount(final Account input, final Account output) {
            boolean changed = false;
            if (!StringUtils.equals(input.getUser(), output.getUser())) {
                output.setUser(input.getUser());
                changed = true;
            }
            if (!StringUtils.equals(input.getPass(), output.getPass())) {
                output.setPass(input.getPass());
                changed = true;
            }
            return changed;
        }

        @Override
        public boolean handleClipboardAutoFill() {
            return false;
        }

        @Override
        public JComponent getComponent() {
            return this;
        }
    }

    @Override
    public int getMaxSimultanPremiumDownloadNum() {
        return MAX_ACCOUNT_DOWNLOADS;
    }

    /**
     * Files are imported into the account first and need space in it: The next download of an account is only allowed once the previous one
     * has been imported and opened, so only one import per account runs at a time and imports do not fight over the free space. Limit =
     * running account downloads (past the import) + 1 (the one which may import now). The type of the file does not matter here.
     */
    @Override
    protected int getMaxSimultanDownload(final DownloadLink link, final Account account) {
        if (account != null) {
            /* Download with account */
            return Math.min(MAX_ACCOUNT_DOWNLOADS, getRunningAccountDownloads(account).get() + 1);
        } else {
            /* Download without account */
            return super.getMaxSimultanDownload(link, account);
        }
    }

    @Override
    public AccountInfo fetchAccountInfo(final Account account) throws Exception {
        final AccountInfo ai = new AccountInfo();
        login(br, account, false);
        logger.info("Account check: Step 1/6: Login done");
        throwIfAborted();
        /* Delete leftovers of earlier imports first: They use space of the account. */
        waitForParallelDeletions();
        final int numberofLeftoversCleaned = cleanupPendingImports(account);
        logger.info("Account check: Step 2/6: Cleanup of leftovers done | Leftovers cleaned: " + numberofLeftoversCleaned);
        throwIfAborted();
        /*
         * The username is stored together with a hash of the login data (password field): It only needs to be requested again if the user
         * has entered new login data.
         */
        final String loginHash = Hash.getSHA256(account.getPass());
        final String storedName = account.getStringProperty(PROPERTY_ACCOUNT_USERNAME);
        if (storedName != null && StringUtils.equals(loginHash, account.getStringProperty(PROPERTY_ACCOUNT_USERNAME_LOGIN_HASH))) {
            logger.info("Account check: Step 3/6: Username is known, skip request");
            if (!StringUtils.equals(account.getUser(), storedName)) {
                account.setUser(storedName);
            }
        } else {
            final Map<String, Object> user = accountRequest(br, account, br.createGetRequest(API_USER_BASE + "/v1/user/me"), "GET:/v1/user/me");
            final String name = (String) user.get("name");
            account.setProperty(PROPERTY_ACCOUNT_USERNAME, name);
            account.setProperty(PROPERTY_ACCOUNT_USERNAME_LOGIN_HASH, loginHash);
            if (!StringUtils.equals(account.getUser(), name)) {
                account.setUser(name);
            }
            logger.info("Account check: Step 3/6: Username requested: " + name);
            throwIfAborted();
        }
        /* Checked before and after the request: An import which starts or ends meanwhile also changes the used space. */
        final boolean spaceInUseBefore = isSpaceInUseByImports();
        final Map<String, Object> about = accountRequest(br, account, br.createGetRequest(API_DRIVE_BASE + "/drive/v1/about"), "GET:/drive/v1/about");
        logger.info("Account check: Step 4/6: Storage info done");
        throwIfAborted();
        final long usedSpace = getUsedSpace(about);
        final long measuredFreeSpace = getFreeSpace(about, usedSpace);
        long freeSpace = measuredFreeSpace;
        if ((spaceInUseBefore || isSpaceInUseByImports()) && account.getProperty(PROPERTY_ACCOUNT_FREE_SPACE) != null) {
            /*
             * Files of running imports or imports which are being deleted use space of the account: The measured value is too low. Keep the
             * stored one until the next check.
             */
            freeSpace = account.getLongProperty(PROPERTY_ACCOUNT_FREE_SPACE, measuredFreeSpace);
            logger.info("Account check: Imports are running or files are being deleted -> Keep stored free space: " + (freeSpace == Long.MAX_VALUE ? "unlimited" : SIZEUNIT.formatValue(CFG_GUI.MAX_SIZE_UNIT.getValue(), freeSpace)) + " (measured: " + (measuredFreeSpace == Long.MAX_VALUE ? "unlimited" : SIZEUNIT.formatValue(CFG_GUI.MAX_SIZE_UNIT.getValue(), measuredFreeSpace)) + ")");
        }
        ai.setUsedSpace(usedSpace);
        /*
         * Two things limit the downloads: The free space of the account (the file is imported into it first) and the download quotas (daily
         * and monthly downstream limit). The traffic shown in the GUI is the download quota which is used up first. The free space and the
         * single quotas are stored as properties: enoughTrafficFor() and the import check them separately.
         */
        final Map<String, Object> quantity = fetchQuantity(account);
        /* The daily quota is only for non-premium users: It may be missing, then only the monthly quota limits the downloads. */
        final Map<String, Object> dailyQuota = getQuotaEntry(quantity, "download_daily");
        final Map<String, Object> monthlyQuota = getQuotaEntry(quantity, "download");
        logger.info("Account check: Step 5/6: Download quotas done | Daily: " + formatQuota(dailyQuota) + " | Monthly: " + formatQuota(monthlyQuota) + " | Free space: " + (freeSpace == Long.MAX_VALUE ? "unlimited" : SIZEUNIT.formatValue(CFG_GUI.MAX_SIZE_UNIT.getValue(), freeSpace)));
        throwIfAborted();
        final long dailyLeft = dailyQuota != null ? getQuotaLeft(dailyQuota) : Long.MAX_VALUE;
        final long monthlyLeft = getQuotaLeft(monthlyQuota);
        account.setProperty(PROPERTY_ACCOUNT_FREE_SPACE, freeSpace);
        account.setProperty(PROPERTY_ACCOUNT_QUOTA_DAILY_LEFT, dailyLeft);
        account.setProperty(PROPERTY_ACCOUNT_QUOTA_MONTHLY_LEFT, monthlyLeft);
        final boolean dailyIsLimit = dailyQuota != null && dailyLeft <= monthlyLeft;
        final Map<String, Object> limitingQuota = dailyIsLimit ? dailyQuota : monthlyQuota;
        ai.setTrafficMax(((Number) limitingQuota.get("total_assets")).longValue());
        ai.setTrafficLeft(getQuotaLeft(limitingQuota));
        /* Reset time of the daily quota is assumed (0:00 SGT), not verified yet. */
        ai.setTrafficResetTime(getQuotaResetTime(dailyIsLimit));
        /*
         * The account type is only requested once per day (date in the timezone of the quota resets) and login data: It rarely changes.
         */
        final String vipCheckKey = loginHash + "|" + ZonedDateTime.now(QUOTA_TIMEZONE).toLocalDate();
        if (vipCheckKey.equals(account.getStringProperty(PROPERTY_ACCOUNT_VIP_CHECK)) && !AccountType.UNKNOWN.equals(account.getType())) {
            logger.info("Account check: Step 6/6: Account type was already checked today, skip request: " + account.getType());
        } else {
            final Map<String, Object> vipInfo = accountRequest(br, account, br.createGetRequest(API_DRIVE_BASE + "/vip/v1/vip/info"), "GET:/vip/v1/vip/info");
            final Map<String, Object> vipData = (Map<String, Object>) vipInfo.get("data");
            switch ((String) vipData.get("type")) {
            case "novip":
                account.setType(AccountType.FREE);
                break;
            default:
                account.setType(AccountType.PREMIUM);
                break;
            }
            account.setProperty(PROPERTY_ACCOUNT_VIP_CHECK, vipCheckKey);
            logger.info("Account check: Step 6/6: VIP info done: " + account.getType());
        }
        throwIfAborted();
        account.setConcurrentUsePossible(true);
        if (freeSpace < ai.getTrafficLeft()) {
            /*
             * The free space is the limit for the size of a single file (it is imported into the account first), not the quota: Show it
             * because the traffic shown is higher.
             */
            ai.setStatus(account.getType().getLabel() + " | Max downloadable file size: " + SIZEUNIT.formatValue(CFG_GUI.MAX_SIZE_UNIT.getValue(), freeSpace) + " (free space)");
        }
        return ai;
    }

    /** Stops the current work if the user has aborted it. */
    private void throwIfAborted() throws InterruptedException {
        if (isAbort()) {
            throw new InterruptedException();
        }
    }

    /**
     * Returns the refresh token of the text given by the user: The local storage entry "credentials_" + client ID (JSON) or just the
     * refresh token itself.
     */
    private static String getUserRefreshToken(final String input) {
        final String token = new Regex(input, "\\\\?\"refresh_token\\\\?\"\\s*:\\s*\\\\?\"([^\"\\\\]+)").getMatch(0);
        if (token != null) {
            return token;
        }
        return new Regex(input.trim(), "^(os\\.[A-Za-z0-9_\\-]+)$").getMatch(0);
    }

    /**
     * Login: The website does not use cookies for the login but the local storage. The user has to paste the local storage entries
     * "credentials_" + client ID (contains the refresh token) and "deviceid" into the password field. Short living access tokens are
     * requested with the refresh token. The refresh token changes every time, so the latest one is stored in the account. </br>
     * Only one login session per account seems to be allowed: A new login (e.g. in the browser) revokes the previous session, then the
     * access token ("token has been revoked") and the refresh token ("invalid_grant") of this account are rejected and the user has to
     * paste the LocalStorage entries of the new session again. Using the same session in the browser and here (the browser refreshes the
     * rotated token too) or logging out in the browser has the same effect.
     */
    private void login(final Browser br, final Account account, final boolean validate) throws Exception {
        synchronized (account) {
            final String userInput = account.getPass();
            final String userRefreshToken = getUserRefreshToken(userInput);
            if (StringUtils.isEmpty(userRefreshToken)) {
                throw new AccountInvalidException("Invalid LocalStorage import string: 'refresh_token' is missing. Required are the entries 'credentials_...' and 'deviceid' of the LocalStorage of mypikpak.com");
            }
            final String deviceID = new Regex(userInput, "wdi10\\.([a-f0-9]{32})").getMatch(0);
            if (deviceID == null) {
                throw new AccountInvalidException("Invalid LocalStorage import string: 'deviceid' is missing. Required are the entries 'credentials_...' and 'deviceid' of the LocalStorage of mypikpak.com");
            }
            account.setProperty(PROPERTY_ACCOUNT_DEVICE_ID, deviceID);
            if (!StringUtils.equals(userRefreshToken, account.getStringProperty(PROPERTY_ACCOUNT_REFRESH_TOKEN_USER_INPUT))) {
                /* The user has entered a new login: Forget everything from the old one. */
                account.setProperty(PROPERTY_ACCOUNT_REFRESH_TOKEN_USER_INPUT, userRefreshToken);
                account.setProperty(PROPERTY_ACCOUNT_REFRESH_TOKEN, userRefreshToken);
                account.removeProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN);
                account.removeProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN_EXPIRES);
            }
            final String accessToken = account.getStringProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN);
            /* Expire time of the token is stored -> Wall-clock time. */
            if (accessToken != null && System.currentTimeMillis() < account.getLongProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN_EXPIRES, 0)) {
                if (!validate) {
                    return;
                }
                final Browser brc = br.cloneBrowser();
                brc.setAllowedResponseCodes(400, 401, 403, 404, 429);
                final UrlQuery query = new UrlQuery();
                query.appendEncoded("token", accessToken);
                final Request req = brc.createGetRequest(API_USER_BASE + "/v1/auth/token/introspect?" + query.toString());
                putClientHeaders(req, deviceID);
                brc.getPage(req);
                final Map<String, Object> response = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
                if (response.get("error") == null && response.get("sub") != null) {
                    return;
                }
                logger.info("Access token is not valid anymore -> Refresh");
            }
            refreshAccessToken(br, account);
        }
    }

    /** Gets a new access token (and a new refresh token) with the refresh token of the account. */
    private void refreshAccessToken(final Browser br, final Account account) throws Exception {
        final String deviceID = account.getStringProperty(PROPERTY_ACCOUNT_DEVICE_ID);
        final Map<String, Object> postdata = new LinkedHashMap<String, Object>();
        postdata.put("client_id", API_CLIENT_ID);
        postdata.put("grant_type", "refresh_token");
        postdata.put("refresh_token", account.getStringProperty(PROPERTY_ACCOUNT_REFRESH_TOKEN));
        String captchaToken = null;
        while (true) {
            final Browser brc = br.cloneBrowser();
            brc.setAllowedResponseCodes(400, 401, 403, 404, 429);
            final Request req = brc.createJSonPostRequest(API_USER_BASE + "/v1/auth/token", postdata);
            putClientHeaders(req, deviceID);
            if (captchaToken != null) {
                req.getHeaders().put("x-captcha-token", captchaToken);
            }
            brc.getPage(req);
            final Map<String, Object> response = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
            final String error = (String) response.get("error");
            if (error == null) {
                account.setProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN, response.get("access_token"));
                account.setProperty(PROPERTY_ACCOUNT_REFRESH_TOKEN, response.get("refresh_token"));
                account.setProperty(PROPERTY_ACCOUNT_USER_ID, response.get("sub"));
                final long expiresInSeconds = ((Number) response.get("expires_in")).longValue();
                /* Expire time is stored -> Wall-clock time. Renew 2 minutes before the token expires. */
                account.setProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN_EXPIRES, System.currentTimeMillis() + TimeUnit.SECONDS.toMillis(expiresInSeconds) - TimeUnit.MINUTES.toMillis(2));
                return;
            } else if ("captcha_invalid".equals(error) && captchaToken == null) {
                final String userID = account.getStringProperty(PROPERTY_ACCOUNT_USER_ID);
                final Map<String, Object> captchaResponse = requestCaptchaToken(this, br, deviceID, "POST:/v1/auth/token", userID != null ? userID : "", null, false);
                captchaToken = (String) captchaResponse.get("captcha_token");
                if (captchaToken == null) {
                    throw new AccountUnavailableException("Failed to obtain captcha token", TimeUnit.MINUTES.toMillis(5));
                }
                continue;
            } else {
                logger.info("Refreshing the access token failed: " + error + " | " + response.get("error_description"));
                account.removeProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN);
                account.removeProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN_EXPIRES);
                if (account.hasEverBeenValid()) {
                    throw new AccountInvalidException("Login expired: mypikpak.com only allows one login session per account, a new login or logout in the browser ends this one. Paste the LocalStorage entries of mypikpak.com again (use a private browser window for the login and do not use that session in the browser afterwards)");
                } else {
                    throw new AccountInvalidException("Invalid refresh_token: Paste the LocalStorage entries of mypikpak.com again. Note: mypikpak.com only allows one login session per account, a new login or logout in the browser ends the old one");
                }
            }
        }
    }

    /**
     * Returns a captcha token for the logged in user. The token is reused for all actions of the user (cache key = user ID, shared by the
     * account check and the downloads) until it expires: The token does not seem to be bound to the action it was requested for (like the
     * anonymous token). If the server rejects it ("captcha_invalid"), accountRequest() requests a new one (forceRefresh).
     *
     * @param action
     *            Action of the request. Only used if a new token has to be requested.
     */
    private String getAccountCaptchaToken(final Browser br, final Account account, final String action, final boolean forceRefresh) throws Exception {
        final String userID = account.getStringProperty(PROPERTY_ACCOUNT_USER_ID);
        final String cacheKey = userID;
        synchronized (ACCOUNT_CAPTCHA_TOKENS) {
            final String[] cached = ACCOUNT_CAPTCHA_TOKENS.get(cacheKey);
            final long validityLeft = cached != null ? Long.parseLong(cached[1]) - Time.systemIndependentCurrentJVMTimeMillis() : 0;
            if (!forceRefresh && cached != null && validityLeft > 0) {
                logger.info("Reusing captcha token (requested for action " + cached[2] + ") for action " + action + " | Remaining validity: " + TimeUnit.MILLISECONDS.toSeconds(validityLeft) + " s");
                return cached[0];
            }
            final Map<String, Object> response = requestCaptchaToken(this, br, account.getStringProperty(PROPERTY_ACCOUNT_DEVICE_ID), action, userID, account.getStringProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN), forceRefresh);
            final String token = (String) response.get("captcha_token");
            if (token == null) {
                /* A visual captcha is required ("url" field) or the signature algorithm has changed. */
                throw new AccountUnavailableException("Failed to obtain captcha token", TimeUnit.MINUTES.toMillis(5));
            }
            final long expiresInSeconds = ((Number) response.get("expires_in")).longValue();
            /* Renew 30 seconds before the token expires. */
            ACCOUNT_CAPTCHA_TOKENS.put(cacheKey, new String[] { token, Long.toString(Time.systemIndependentCurrentJVMTimeMillis() + TimeUnit.SECONDS.toMillis(expiresInSeconds - 30)), action });
            logger.info("Requested new captcha token for action " + action + " | Valid for " + expiresInSeconds + " s" + (forceRefresh ? " | Forced refresh" : ""));
            return token;
        }
    }

    /**
     * Performs a request as the logged in user and returns the parsed JSON response. The given request is not executed itself: A clone is
     * used for every attempt because the request is repeated with a new access token or captcha token if they are rejected.
     *
     * @param request
     *            Request which has not been executed yet.
     * @param captchaAction
     *            Action the captcha token is requested for, e.g. "GET:/drive/v1/files" (without IDs). null = no captcha token.
     */
    private Map<String, Object> accountRequest(final Browser br, final Account account, final Request request, final String captchaAction) throws Exception {
        final Browser brc = br.cloneBrowser();
        brc.setAllowedResponseCodes(400, 401, 403, 404, 429);
        boolean captchaRefreshed = false;
        boolean tokenRefreshed = false;
        while (true) {
            login(brc, account, false);
            final Request req = request.cloneRequest();
            putClientHeaders(req, account.getStringProperty(PROPERTY_ACCOUNT_DEVICE_ID));
            final String usedAccessToken = account.getStringProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN);
            req.getHeaders().put(HTTPConstants.HEADER_REQUEST_AUTHORIZATION, "Bearer " + usedAccessToken);
            req.getHeaders().put(HTTPConstants.HEADER_REQUEST_CONTENT_TYPE, "application/json");
            if (captchaAction != null) {
                req.getHeaders().put("x-captcha-token", getAccountCaptchaToken(brc, account, captchaAction, captchaRefreshed));
            }
            brc.getPage(req);
            final Map<String, Object> response = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
            final String error = (String) response.get("error");
            if (error == null) {
                return response;
            } else if (brc.getHttpConnection().getResponseCode() == 401 && !tokenRefreshed) {
                /* Access token has been rejected -> Get a new one and try again (once). */
                tokenRefreshed = true;
                synchronized (account) {
                    /*
                     * Parallel downloads: Another request may have refreshed the token already while this one waited for the lock. A second
                     * refresh would rotate the refresh token again and invalidate the access token of the other request, so it is only done
                     * if the token which has been rejected is still the current one.
                     */
                    if (StringUtils.equals(usedAccessToken, account.getStringProperty(PROPERTY_ACCOUNT_ACCESS_TOKEN))) {
                        refreshAccessToken(brc, account);
                    } else {
                        logger.info("Access token has already been refreshed by another request -> Skip refresh");
                    }
                }
                continue;
            } else if ("captcha_invalid".equals(error) && !captchaRefreshed) {
                captchaRefreshed = true;
                continue;
            } else {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, error + ": " + response.get("error_description"));
            }
        }
    }

    @Override
    public Downloadable newDownloadable(DownloadLink downloadLink, Browser br) {
        return new DownloadLinkDownloadable(downloadLink, br) {
            @Override
            public void setHashInfo(HashInfo hashInfo) {
                if (hashInfo instanceof ConnectionHashInfo) {
                    /* The server sends a "Content-MD5" header which contains wrong values -> Do not use hashes of the headers. */
                    return;
                }
                super.setHashInfo(hashInfo);
            }
        };
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        return true;
    }

    /* No @Override: Cannot be overridden at the moment. */
    public int getMaxChunks(final Account account) {
        /* 2026-12-17: Account downloads allow for 'unlimited' number of chunks. */
        return 0;
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return Integer.MAX_VALUE;
    }

    @Override
    public boolean hasCaptcha(final DownloadLink link, final Account acc) {
        return false;
    }

    @Override
    public Class<? extends MyPikpakComConfig> getConfigInterface() {
        return MyPikpakComConfig.class;
    }

    /**
     * Returns the "file_info" object of the given file.
     *
     * @param account
     *            If given, the requests are done as the logged in user, otherwise anonymously.
     */
    private Map<String, Object> fetchFileInfo(final DownloadLink link, final Account account) throws Exception {
        final Regex regex = new Regex(link.getPluginPatternMatcher(), PATTERN_FILE);
        if (!regex.patternFind()) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final String shareID = regex.getMatch(0);
        final String fileID = regex.getMatch(1);
        final String passCode = link.getDownloadPassword();
        /* The "pass_code_token" is only available as a result of a password check -> Always do it first. */
        final UrlQuery shareQuery = new UrlQuery();
        shareQuery.appendEncoded("limit", "1");
        shareQuery.appendEncoded("share_id", shareID);
        if (passCode != null) {
            shareQuery.appendEncoded("pass_code", passCode);
        }
        final Map<String, Object> shareInfo = shareApiGet(account, "/drive/v1/share", shareQuery);
        checkShareStatus(shareInfo, link);
        final UrlQuery query = new UrlQuery();
        query.appendEncoded("share_id", shareID);
        query.appendEncoded("file_id", fileID);
        final String passCodeToken = (String) shareInfo.get("pass_code_token");
        if (!StringUtils.isEmpty(passCodeToken)) {
            query.appendEncoded("pass_code_token", passCodeToken);
        }
        final Map<String, Object> response = shareApiGet(account, "/drive/v1/share/file_info", query);
        checkShareStatus(response, link);
        return (Map<String, Object>) response.get("file_info");
    }

    /**
     * GET request against the share API: As the logged in user if there is an account, otherwise anonymously.
     *
     * @param account
     *            null = anonymous
     */
    private Map<String, Object> shareApiGet(final Account account, final String path, final UrlQuery query) throws Exception {
        if (account == null) {
            return apiGet(this, br, path, query);
        }
        return accountRequest(br, account, br.createGetRequest(API_DRIVE_BASE + path + "?" + query.toString()), "GET:" + path);
    }

    private static void checkShareStatus(final Map<String, Object> response, final DownloadLink link) throws PluginException {
        final String status = (String) response.get("share_status");
        if (status == null || status.equals("OK")) {
            /* "share_status" is not present in error responses -> Those are handled in apiGet(). */
            return;
        }
        switch (status) {
        case "PASS_CODE_EMPTY":
        case "PASS_CODE_ERROR":
            link.setDownloadPassword(null);
            throw new PluginException(LinkStatus.ERROR_FATAL, "Wrong password");
        default:
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND, (String) response.get("share_status_text"));
        }
    }

    @Override
    public void resetDownloadlink(DownloadLink link) {
        link.removeProperty(PROPERTY_ORIGINAL_FILESIZE);
        link.removeProperty(PROPERTY_PREVIEW_FILESIZE);
        link.removeProperty(PROPERTY_PHASE);
        link.removeProperty("streamMod");
        link.removeProperty(PROPERTY_RESTORE_TASK_ID);
        link.removeProperty(PROPERTY_RESTORE_TASK_USER);
    }

    /**
     * Performs a GET request against the PikPak drive API and returns the parsed JSON response. Handles the anonymous captcha token which
     * is required for all API requests.
     *
     * @param path
     *            e.g. "/drive/v1/share"
     */
    public static Map<String, Object> apiGet(final Plugin plugin, final Browser br, final String path, final UrlQuery query) throws Exception {
        final Browser brc = br.cloneBrowser();
        brc.setAllowedResponseCodes(400, 401, 403, 404, 429);
        boolean captchaRefreshed = false;
        while (true) {
            final String captchaToken = getCaptchaToken(plugin, brc, captchaRefreshed);
            final Request req = brc.createGetRequest(API_DRIVE_BASE + path + "?" + query.toString());
            req.getHeaders().put("x-captcha-token", captchaToken);
            req.getHeaders().put("x-client-id", API_CLIENT_ID);
            req.getHeaders().put("x-device-id", DEVICE_ID.get());
            req.getHeaders().put("x-user-id", "");
            req.getHeaders().put("x-global-file-token", "");
            req.getHeaders().put(HTTPConstants.HEADER_REQUEST_CONTENT_TYPE, "application/json");
            req.getHeaders().put(HTTPConstants.HEADER_REQUEST_ORIGIN, "https://mypikpak.com");
            req.getHeaders().put(HTTPConstants.HEADER_REQUEST_REFERER, "https://mypikpak.com/");
            brc.getPage(req);
            final Map<String, Object> response = plugin.restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
            final String error = (String) response.get("error");
            if (error == null) {
                return response;
            } else if ("captcha_invalid".equals(error) && !captchaRefreshed) {
                /* Captcha token expired or was rejected -> Get a new one and try again (once). */
                captchaRefreshed = true;
                continue;
            } else {
                /* E.g. invalid/deleted share. */
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND, (String) response.get("error_description"));
            }
        }
    }

    /**
     * Reads the parameters for the captcha signature (salts, client version, package name) from the script files of the web client. They
     * are refreshed once per hour or if forced. If a refresh fails, previously loaded values are kept.
     */
    private static void loadSignConfig(final Plugin plugin, final Browser br, final boolean force) throws Exception {
        final boolean hasConfig = SIGN_SALTS.get() != null;
        if (hasConfig && !force && Time.systemIndependentCurrentJVMTimeMillis() - SIGN_CONFIG_LOADED.get() < TimeUnit.HOURS.toMillis(1)) {
            return;
        }
        try {
            final Browser brc = br.cloneBrowser();
            /* A random share ID is used on purpose: It does not need to exist to get the web client page. */
            brc.getPage(URL_WEBCLIENT_PAGE + UUID.randomUUID().toString());
            final String[] scripts = brc.getRegex(PATH_WEBCLIENT_SCRIPTS + "([A-Za-z0-9_.\\-]+\\.js)").getColumn(0);
            /* Step 1: Find the script that lazy-loads the web client ("xBase") and thereby tells us the name of the script we need. */
            String configScript = null;
            final Set<String> checked = new HashSet<String>();
            for (final String script : scripts) {
                if (!checked.add(script)) {
                    continue;
                }
                brc.getPage(URL_WEBCLIENT_SCRIPTS + script);
                configScript = brc.getRegex("\\{xBase:\\w+\\}\\s*=\\s*await import\\(`\\./([A-Za-z0-9_.\\-]+\\.js)`\\)").getMatch(0);
                if (configScript != null) {
                    break;
                }
            }
            if (configScript == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to find web client script");
            }
            /* Step 2: Parse the parameters. */
            brc.getPage(URL_WEBCLIENT_SCRIPTS + configScript);
            final String algorithms = brc.getRegex("algorithms:\\[(.*?)\\]").getMatch(0);
            final String clientVersion = brc.getRegex("clientVersion:`([^`]*)`").getMatch(0);
            final String packageName = brc.getRegex("packageName:`([^`]*)`").getMatch(0);
            if (algorithms == null || clientVersion == null || packageName == null) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to parse captcha sign parameters");
            }
            if (new Regex(algorithms, "alg:`(?!md5`)").matches()) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Unsupported captcha sign algorithm");
            }
            final String[] salts = new Regex(algorithms, "salt:`([^`]*)`").getColumn(0);
            if (salts.length == 0) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to find captcha sign salts");
            }
            SIGN_SALTS.set(salts);
            SIGN_CLIENT_VERSION.set(clientVersion);
            SIGN_PACKAGE_NAME.set(packageName);
            SIGN_CONFIG_LOADED.set(Time.systemIndependentCurrentJVMTimeMillis());
        } catch (final Exception e) {
            if (!hasConfig) {
                throw e;
            }
            plugin.getLogger().log(e);
            plugin.getLogger().info("Failed to refresh captcha sign parameters -> Keep using old ones");
        }
    }

    /** Sets the headers which identify the client. */
    private static void putClientHeaders(final Request req, final String deviceID) {
        req.getHeaders().put("x-client-id", API_CLIENT_ID);
        req.getHeaders().put("x-client-version", "1.0.0");
        req.getHeaders().put("x-device-id", deviceID);
        req.getHeaders().put("x-device-model", "chrome%2F157.0.0.0");
        req.getHeaders().put("x-device-name", "PC-Chrome");
        req.getHeaders().put("x-device-sign", "wdi10." + deviceID + "xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx");
        req.getHeaders().put("x-net-work-type", "NONE");
        req.getHeaders().put("x-os-version", "Win32");
        req.getHeaders().put("x-platform-version", "1");
        req.getHeaders().put("x-protocol-version", "301");
        req.getHeaders().put("x-provider-name", "NONE");
        req.getHeaders().put("x-sdk-version", "8.1.4");
        req.getHeaders().put(HTTPConstants.HEADER_REQUEST_ORIGIN, "https://mypikpak.com");
        req.getHeaders().put(HTTPConstants.HEADER_REQUEST_REFERER, "https://mypikpak.com/");
    }

    /**
     * Asks the server for a captcha token for the given action, e.g. "GET:/drive/v1/about". The response is returned as it is: It does not
     * contain a "captcha_token" if a visual captcha has to be solved (field "url").
     *
     * @param userID
     *            ID of the user or "" if not logged in.
     * @param accessToken
     *            Access token of the user or null if not logged in.
     */
    private static Map<String, Object> requestCaptchaToken(final Plugin plugin, final Browser br, final String deviceID, final String action, final String userID, final String accessToken, final boolean forceSignConfigRefresh) throws Exception {
        loadSignConfig(plugin, br, forceSignConfigRefresh);
        final String clientVersion = SIGN_CLIENT_VERSION.get();
        final String packageName = SIGN_PACKAGE_NAME.get();
        final String timestamp = Long.toString(System.currentTimeMillis());
        /* captcha_sign = "1." + md5(...md5(md5(clientID + clientVersion + packageName + deviceID + timestamp + salt1) + salt2)...) */
        String sign = API_CLIENT_ID + clientVersion + packageName + deviceID + timestamp;
        for (final String salt : SIGN_SALTS.get()) {
            sign = Hash.getMD5(sign + salt);
        }
        final Map<String, Object> meta = new HashMap<String, Object>();
        meta.put("captcha_sign", "1." + sign);
        meta.put("client_version", clientVersion);
        meta.put("package_name", packageName);
        meta.put("user_id", userID);
        meta.put("timestamp", timestamp);
        final Map<String, Object> postdata = new LinkedHashMap<String, Object>();
        postdata.put("client_id", API_CLIENT_ID);
        postdata.put("action", action);
        postdata.put("device_id", deviceID);
        postdata.put("meta", meta);
        final Browser brc = br.cloneBrowser();
        brc.setAllowedResponseCodes(400, 401, 403, 404, 429);
        final Request req = brc.createJSonPostRequest(API_USER_BASE + "/v1/shield/captcha/init", postdata);
        putClientHeaders(req, deviceID);
        if (accessToken != null) {
            req.getHeaders().put(HTTPConstants.HEADER_REQUEST_AUTHORIZATION, "Bearer " + accessToken);
        }
        brc.getPage(req);
        return plugin.restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
    }

    /** Returns the (anonymous) captcha token needed for API requests. A new one is requested if the current one is (almost) expired. */
    private static String getCaptchaToken(final Plugin plugin, final Browser br, final boolean forceRefresh) throws Exception {
        synchronized (CAPTCHA_TOKEN) {
            if (DEVICE_ID.get() == null) {
                DEVICE_ID.set(UUID.randomUUID().toString().replace("-", ""));
            }
            final String deviceID = DEVICE_ID.get();
            final String existingToken = CAPTCHA_TOKEN.get();
            final long validityLeft = CAPTCHA_TOKEN_EXPIRES.get() - Time.systemIndependentCurrentJVMTimeMillis();
            if (!forceRefresh && existingToken != null && validityLeft > 0) {
                plugin.getLogger().info("Reusing anonymous captcha token | Remaining validity: " + TimeUnit.MILLISECONDS.toSeconds(validityLeft) + " s");
                return existingToken;
            }
            final Map<String, Object> response = requestCaptchaToken(plugin, br, deviceID, API_CAPTCHA_ACTION, "", null, forceRefresh);
            final String token = (String) response.get("captcha_token");
            if (token == null) {
                /* E.g. a visual captcha is required ("url" field) or the signature algorithm has changed. */
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Failed to obtain captcha token");
            }
            final long expiresInSeconds = ((Number) response.get("expires_in")).longValue();
            CAPTCHA_TOKEN.set(token);
            plugin.getLogger().info("Requested new anonymous captcha token | Valid for " + expiresInSeconds + " s" + (forceRefresh ? " | Forced refresh" : ""));
            /* Renew 30 seconds before the token expires. */
            CAPTCHA_TOKEN_EXPIRES.set(Time.systemIndependentCurrentJVMTimeMillis() + TimeUnit.SECONDS.toMillis(expiresInSeconds - 30));
            return token;
        }
    }
}
