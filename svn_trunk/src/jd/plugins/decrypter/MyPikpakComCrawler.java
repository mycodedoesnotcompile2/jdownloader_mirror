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
package jd.plugins.decrypter;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.appwork.utils.StringUtils;
import org.appwork.utils.encoding.Base64;
import org.appwork.utils.parser.UrlQuery;

import jd.PluginWrapper;
import jd.controlling.ProgressController;
import jd.http.Browser;
import jd.parser.Regex;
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
import jd.plugins.hoster.MyPikpakCom;

/**
 * Crawler for shared files/folders of PikPak. Supports password protected shares and (nested) folders.
 */
@DecrypterPlugin(revision = "$Revision: 54390 $", interfaceVersion = 3, names = {}, urls = {})
public class MyPikpakComCrawler extends PluginForDecrypt {
    public MyPikpakComCrawler(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    public static List<String[]> getPluginDomains() {
        return MyPikpakCom.getPluginDomains();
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
            /*
             * Optional sub path e.g. /s/<shareID>/<encodedFileID>_VNn is ignored. Internal file links of the hoster plugin (?fileid=...)
             * are excluded via negative lookahead.
             */
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "/s/([A-Za-z0-9_\\-]+)(?![A-Za-z0-9_\\-])(?:/[^\\s\\?#]*+)?+(?!\\?fileid=)");
        }
        return ret.toArray(new String[0]);
    }

    /** Per-crawl state. */
    private static class CrawlContext {
        final String             shareID;
        final MyPikpakCom        hosterplugin;
        String                   passCode      = null;
        String                   passCodeToken = null;
        /* Time the token was received at: Real date which is stored in the links. */
        long                     passCodeTokenTime = -1;
        final List<DownloadLink> results       = new ArrayList<DownloadLink>();
        int                      numberofFiles = 0;
        /* IDs of all files and folders found so far. */
        final Set<String>        dupes         = new HashSet<String>();

        CrawlContext(final String shareID, final MyPikpakCom hosterplugin) {
            this.shareID = shareID;
            this.hosterplugin = hosterplugin;
        }
    }

    @Override
    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, final ProgressController progress) throws Exception {
        final String shareID = new Regex(param.getCryptedUrl(), this.getSupportedLinks()).getMatch(0);
        final CrawlContext ctx = new CrawlContext(shareID, (MyPikpakCom) this.getNewPluginForHostInstance(this.getHost()));
        ctx.passCode = param.getDecrypterPassword();
        /* Root level of the share including the password check. */
        Map<String, Object> response = null;
        int attempt = 0;
        while (true) {
            final UrlQuery query = getListQuery(ctx.shareID, null);
            if (ctx.passCode != null) {
                query.appendEncoded("pass_code", ctx.passCode);
            }
            response = MyPikpakCom.apiGet(this, br, "/drive/v1/share", query);
            final String status = (String) response.get("share_status");
            if ("OK".equals(status)) {
                break;
            } else if ("PASS_CODE_EMPTY".equals(status) || "PASS_CODE_ERROR".equals(status)) {
                if (++attempt > 3) {
                    throw new DecrypterException(DecrypterException.PASSWORD);
                }
                ctx.passCode = getUserInput("Password?", param);
            } else {
                /* Share has been deleted/expired/blocked etc. */
                throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND, (String) response.get("share_status_text"));
            }
        }
        ctx.passCodeToken = (String) response.get("pass_code_token");
        ctx.passCodeTokenTime = System.currentTimeMillis();
        String title = (String) response.get("title");
        if (StringUtils.isEmpty(title)) {
            logger.warning("Failed to find folder title -> Fallback to shareID");
            title = ctx.shareID;
        }
        /*
         * Optional sub path of the URL: /s/<shareID>/<folder1>/<folder2>/.../<target>. Only the last segment (target folder or file) is
         * crawled. The names of the parent folders are not needed, but every level has to be listed to find the name of the target.
         */
        final String subPath = new Regex(param.getCryptedUrl(), "/s/[A-Za-z0-9_\\-]+/([^\\?#]+)").getMatch(0);
        if (subPath != null) {
            final String[] segments = subPath.split("/");
            Map<String, Object> currentResponse = response;
            String currentApiPath = "/drive/v1/share";
            String currentParentID = null;
            boolean currentIsRoot = true;
            Map<String, Object> target = null;
            /* IDs of the folders passed so far (used for the URLs of the files). */
            final List<String> folderChain = new ArrayList<String>();
            for (final String segment : segments) {
                if (StringUtils.isEmpty(segment)) {
                    continue;
                }
                final String childID = decodeSegment(segment, ctx.shareID);
                target = childID != null ? findItem(ctx, currentResponse, currentApiPath, currentParentID, currentIsRoot, childID) : null;
                if (target == null) {
                    logger.warning("Failed to resolve sub path segment: " + segment + " -> Crawling the whole share");
                    break;
                } else if (!"drive#folder".equals(target.get("kind"))) {
                    /* Target is a file -> End of path. */
                    break;
                }
                currentResponse = loadFolderPage(ctx, "/drive/v1/share/detail", childID, null, false);
                currentApiPath = "/drive/v1/share/detail";
                currentParentID = childID;
                currentIsRoot = false;
                folderChain.add(childID);
            }
            if (target != null) {
                if ("drive#folder".equals(target.get("kind"))) {
                    logger.info("Crawling only the target folder of the sub path: " + target.get("name") + " | ID: " + currentParentID);
                    ctx.dupes.add(currentParentID);
                    crawlItems(ctx, currentResponse, currentApiPath, currentParentID, (String) target.get("name"), false, folderChain);
                } else {
                    logger.info("Sub path targets a single file: " + target.get("name"));
                    final DownloadLink file = createFileLink(ctx, target, folderChain);
                    ctx.results.add(file);
                    distribute(file);
                }
                if (ctx.results.isEmpty()) {
                    throw new DecrypterRetryException(RetryReason.EMPTY_FOLDER);
                }
                return new ArrayList<DownloadLink>(ctx.results);
            }
        }
        crawlItems(ctx, response, "/drive/v1/share", null, title, true, new ArrayList<String>());
        if (ctx.results.isEmpty()) {
            throw new DecrypterRetryException(RetryReason.EMPTY_FOLDER);
        }
        return new ArrayList<DownloadLink>(ctx.results);
    }

    /**
     * Decodes a path segment of a web URL into the real file/folder ID: The web client XORs (base64url) the ID with the share ID, keeps the
     * last two characters and appends "_" + the first three characters of the ID. Returns null if the segment cannot be decoded.
     */
    private static String decodeSegment(final String segment, final String shareID) {
        if (segment.length() == shareID.length()) {
            /* Not encoded. */
            return segment;
        } else if (segment.length() < 8) {
            return null;
        }
        final byte[] a = decodeBase64Url(segment.substring(0, segment.length() - 6));
        final byte[] b = decodeBase64Url(shareID.substring(0, shareID.length() - 2));
        if (a == null || b == null || a.length != b.length) {
            return null;
        }
        final byte[] xor = new byte[a.length];
        for (int i = 0; i < a.length; i++) {
            xor[i] = (byte) (a[i] ^ b[i]);
        }
        final String encoded = Base64.encodeToString(xor, false).replace('+', '-').replace('/', '_').replaceAll("=+$", "");
        return encoded + segment.substring(segment.length() - 6, segment.length() - 4);
    }

    /** Decodes base64url without padding. Returns null if the input is invalid. */
    private static byte[] decodeBase64Url(final String input) {
        String standard = input.replace('-', '+').replace('_', '/');
        switch (standard.length() % 4) {
        case 1:
            return null;
        case 2:
            standard += "==";
            break;
        case 3:
            standard += "=";
            break;
        default:
            break;
        }
        return Base64.decode(standard);
    }

    /** Searches the item with the given ID in the (paginated) listing of a folder. Returns null if it was not found. */
    private Map<String, Object> findItem(final CrawlContext ctx, Map<String, Object> response, final String apiPath, final String parentID, final boolean isRoot, final String itemID) throws Exception {
        final Set<String> seen = new HashSet<String>();
        int page = 1;
        while (true) {
            int numberofNewItemsThisPage = 0;
            for (final Map<String, Object> item : (List<Map<String, Object>>) response.get("files")) {
                final String id = (String) item.get("id");
                if (itemID.equals(id)) {
                    return item;
                } else if (seen.add(id)) {
                    numberofNewItemsThisPage++;
                }
            }
            final String nextPageToken = (String) response.get("next_page_token");
            logger.info("Looking for sub path item " + itemID + " | Page " + page + " | New items on this page: " + numberofNewItemsThisPage);
            if (StringUtils.isEmpty(nextPageToken) || numberofNewItemsThisPage == 0) {
                return null;
            } else if (this.isAbort()) {
                throw new InterruptedException();
            }
            page++;
            response = loadFolderPage(ctx, apiPath, parentID, nextPageToken, isRoot);
        }
    }

    private UrlQuery getListQuery(final String shareID, final String pageToken) {
        final UrlQuery query = new UrlQuery();
        query.appendEncoded("limit", "100");
        query.appendEncoded("thumbnail_size", "SIZE_LARGE");
        query.appendEncoded("order", "6");
        query.appendEncoded("folders_first", "true");
        query.appendEncoded("share_id", shareID);
        if (pageToken != null) {
            query.appendEncoded("page_token", pageToken);
        }
        return query;
    }

    /**
     * Processes all items of the given (already loaded) response page, follows pagination and crawls subfolders recursively.
     *
     * @param parentID
     *            ID of the current folder or null for the share root.
     * @param path
     *            Relative path of the current folder or null for the share root. Share root items without a folder get no path.
     * @param folderIDs
     *            IDs of all folders from the share root down to the current folder (empty for the share root). Needed for the file URLs.
     */
    private void crawlItems(final CrawlContext ctx, Map<String, Object> response, final String apiPath, final String parentID, final String packageName, final boolean isRoot, final List<String> folderIDs) throws Exception {
        final String path = isRoot ? null : packageName;
        final List<DownloadLink> thisFolderFiles = new ArrayList<DownloadLink>();
        final List<Map<String, Object>> subfolders = new ArrayList<Map<String, Object>>();
        int page = 1;
        pageLoop: while (true) {
            int numberofNewItemsThisPage = 0;
            itemLoop: for (final Map<String, Object> item : (List<Map<String, Object>>) response.get("files")) {
                /*
                 * Every file/folder ID is only processed once: Protects against endless loops caused by repeated pages or cyclic folders.
                 */
                if (!ctx.dupes.add((String) item.get("id"))) {
                    continue itemLoop;
                }
                numberofNewItemsThisPage++;
                if ("drive#folder".equals(item.get("kind"))) {
                    subfolders.add(item);
                } else {
                    thisFolderFiles.add(createFileLink(ctx, item, folderIDs));
                }
            }
            final String nextPageToken = (String) response.get("next_page_token");
            logger.info("Crawled page " + page + " | Folder: " + packageName + " | New items on this page: " + numberofNewItemsThisPage + " | Files so far in this folder: " + thisFolderFiles.size() + " | Subfolders so far: " + subfolders.size() + " | Total files so far: " + ctx.numberofFiles + " | Next page token: " + nextPageToken);
            if (StringUtils.isEmpty(nextPageToken)) {
                logger.info("Stopping because: Reached end of folder: " + packageName);
                break pageLoop;
            } else if (this.isAbort()) {
                throw new InterruptedException();
            } else if (numberofNewItemsThisPage == 0) {
                logger.info("Stopping because: Failed to find any new items on current page: " + page);
                break pageLoop;
            }
            page++;
            response = loadFolderPage(ctx, apiPath, parentID, nextPageToken, isRoot);
        }
        if (!thisFolderFiles.isEmpty()) {
            final boolean isSingleLooseFile = isRoot && thisFolderFiles.size() == 1 && subfolders.isEmpty();
            final FilePackage fp = FilePackage.getInstance();
            fp.setName(packageName);
            fp.setPackageKey("mypikpak://" + ctx.shareID + (parentID != null ? "/" + parentID : ""));
            for (final DownloadLink file : thisFolderFiles) {
                if (!isSingleLooseFile) {
                    if (path != null) {
                        file.setRelativeDownloadFolderPath(path);
                    }
                    file._setFilePackage(fp);
                }
                ctx.results.add(file);
                distribute(file);
            }
        }
        for (final Map<String, Object> folder : subfolders) {
            if (this.isAbort()) {
                throw new InterruptedException();
            }
            final String folderID = (String) folder.get("id");
            final String folderName = (String) folder.get("name");
            final Map<String, Object> folderResponse = loadFolderPage(ctx, "/drive/v1/share/detail", folderID, null, false);
            final List<String> subFolderIDs = new ArrayList<String>(folderIDs);
            subFolderIDs.add(folderID);
            crawlItems(ctx, folderResponse, "/drive/v1/share/detail", folderID, path != null ? path + "/" + folderName : folderName, false, subFolderIDs);
        }
    }

    private Map<String, Object> loadFolderPage(final CrawlContext ctx, final String apiPath, final String parentID, final String pageToken, final boolean isRoot) throws Exception {
        final UrlQuery query = getListQuery(ctx.shareID, pageToken);
        if (isRoot) {
            /* Pagination of the share root: Same endpoint as the initial request. */
            if (ctx.passCode != null) {
                query.appendEncoded("pass_code", ctx.passCode);
            }
        } else {
            query.appendEncoded("parent_id", parentID);
            if (!StringUtils.isEmpty(ctx.passCodeToken)) {
                query.appendEncoded("pass_code_token", ctx.passCodeToken);
            }
        }
        final Map<String, Object> response = MyPikpakCom.apiGet(this, br, apiPath, query);
        final String status = (String) response.get("share_status");
        if (!"OK".equals(status)) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Unexpected share_status: " + status);
        }
        return response;
    }

    /**
     * Inverse of {@link #decodeSegment(String, String)}: Encodes a folder ID the way the web client does for the path of its URLs.
     */
    private static String encodeSegment(final String id, final String shareID) {
        if (id.length() != shareID.length()) {
            return id;
        }
        final byte[] a = decodeBase64Url(id.substring(0, id.length() - 2));
        final byte[] b = decodeBase64Url(shareID.substring(0, shareID.length() - 2));
        if (a == null || b == null || a.length != b.length) {
            return id;
        }
        final byte[] xor = new byte[a.length];
        for (int i = 0; i < a.length; i++) {
            xor[i] = (byte) (a[i] ^ b[i]);
        }
        final String encoded = Base64.encodeToString(xor, false).replace('+', '-').replace('/', '_').replaceAll("=+$", "");
        return encoded + id.substring(id.length() - 2) + "_" + id.substring(0, 3);
    }

    /**
     * @param folderIDs
     *            IDs of the parent folders of the file from the share root down to the folder containing the file (empty for the share
     *            root).
     */
    private DownloadLink createFileLink(final CrawlContext ctx, final Map<String, Object> item, final List<String> folderIDs) {
        final String fileID = (String) item.get("id");
        final StringBuilder sb = new StringBuilder();
        sb.append("https://" + this.getHost() + "/s/" + ctx.shareID);
        for (final String folderID : folderIDs) {
            sb.append("/").append(encodeSegment(folderID, ctx.shareID));
        }
        sb.append("?fileid=").append(fileID);
        final DownloadLink file = this.createDownloadlink(sb.toString());
        file.setProperty(MyPikpakCom.PROPERTY_SHARE_ID, ctx.shareID);
        file.setProperty(MyPikpakCom.PROPERTY_FILE_ID, fileID);
        /* Needed by the hoster plugin to import the file into the account of the user. */
        file.setProperty(MyPikpakCom.PROPERTY_ANCESTOR_IDS, new ArrayList<String>(folderIDs));
        file.setFinalFileName((String) item.get("name"));
        final long filesize = Long.parseLong((String) item.get("size"));
        file.setProperty(MyPikpakCom.PROPERTY_ORIGINAL_FILESIZE, filesize);
        /* Used by the hoster plugin to only check videos for previews. */
        file.setProperty(MyPikpakCom.PROPERTY_MIME_TYPE, item.get("mime_type"));
        file.setVerifiedFileSize(filesize);
        file.setAvailable(true);
        if (ctx.passCode != null) {
            file.setDownloadPassword(ctx.passCode);
            if (!StringUtils.isEmpty(ctx.passCodeToken)) {
                /* The hoster plugin needs it to import files of this share: It is reused as long as it works. */
                file.setProperty(MyPikpakCom.PROPERTY_PASS_CODE_TOKEN, ctx.passCodeToken);
                file.setProperty(MyPikpakCom.PROPERTY_PASS_CODE_TOKEN_TIME, ctx.passCodeTokenTime);
            }
        }
        ctx.numberofFiles++;
        return file;
    }

    @Override
    public int getMaxConcurrentProcessingInstances() {
        return 1;
    }
}
