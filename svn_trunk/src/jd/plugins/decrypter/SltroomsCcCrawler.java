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

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.TypeRef;
import org.appwork.utils.StringUtils;
import org.appwork.utils.Time;
import org.appwork.utils.parser.UrlQuery;

import jd.PluginWrapper;
import jd.controlling.ProgressController;
import jd.http.Browser;
import jd.parser.Regex;
import jd.plugins.AccountRequiredException;
import jd.plugins.CryptedLink;
import jd.plugins.DecrypterPlugin;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForDecrypt;
import jd.plugins.hoster.DirectHTTP;

@DecrypterPlugin(revision = "$Revision: 54369 $", interfaceVersion = 3, names = {}, urls = {})
public class SltroomsCcCrawler extends PluginForDecrypt {
    public SltroomsCcCrawler(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        /* Each entry in List<String[]> will result in one PluginForDecrypt, Plugin.getHost() will return String[0]->main domain */
        ret.add(new String[] { "sltrooms.cc" });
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

    public static String[] buildAnnotationUrls(final List<String[]> pluginDomains) {
        final List<String> ret = new ArrayList<String>();
        for (final String[] domains : pluginDomains) {
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "/r/([A-Za-z0-9]+)");
        }
        return ret.toArray(new String[0]);
    }

    @Override
    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, ProgressController progress) throws Exception {
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final String contenturl = param.getCryptedUrl();
        final String roomID = new Regex(contenturl, this.getSupportedLinks()).getMatch(0);
        br.getPage(contenturl);
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (StringUtils.containsIgnoreCase(br.getURL(), "/login")) {
            /* Account required to access content e.g. "You need to log in to access the room" */
            throw new AccountRequiredException();
        }
        final String base = "https://" + br.getHost() + "/";
        final String loadKey = br.getRegex("\"load_key\"\\s*:\\s*\"([^\"]+)\"").getMatch(0);
        final String loadSec = br.getRegex("\"load_sec\"\\s*:\\s*\"([^\"]+)\"").getMatch(0);
        if (loadKey == null || loadSec == null) {
            /* Invalid or expired room: Website redirects to the room overview page which doesn't contain a room key. */
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        /* Step 1: Load room data. This also provides the auth values needed to access the media stream. */
        final UrlQuery roomQuery = new UrlQuery();
        roomQuery.appendEncoded("action", "load_room_data");
        roomQuery.appendEncoded("room_key", loadKey);
        roomQuery.appendEncoded("room_sec", loadSec);
        br.getHeaders().put("X-Requested-With", "XMLHttpRequest");
        br.getHeaders().put(HTTPConstants.HEADER_REQUEST_REFERER, contenturl);
        br.postPage(base + "server/push.php", roomQuery);
        Map<String, Object> entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
        if (!"OK".equals(entries.get("status"))) {
            /* E.g. room closed/expired. "body" contains a human readable message. */
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND, String.valueOf(entries.get("body")));
        }
        if (this.isAbort()) {
            throw new InterruptedException();
        }
        final Map<String, Object> body = (Map<String, Object>) entries.get("body");
        final Map<String, Object> info = (Map<String, Object>) body.get("info");
        final String title = (String) info.get("title");
        /* Step 2: Load all media items of the room. Initial stream IDs are 0 -> everything is returned at once. */
        final UrlQuery streamQuery = new UrlQuery();
        streamQuery.appendEncoded("auth", (String) body.get("cid"));
        streamQuery.appendEncoded("sec", (String) body.get("csec"));
        streamQuery.appendEncoded("media_ID", "0");
        streamQuery.appendEncoded("info_ID", "0");
        streamQuery.appendEncoded("chat_ID", "0");
        streamQuery.appendEncoded("members_ID", "0");
        streamQuery.appendEncoded("notif_ID", "0");
        streamQuery.appendEncoded("private_ID", "0");
        streamQuery.appendEncoded("browser_hash", "");
        br.getPage(base + "server/ws.php?nonce=" + Time.systemIndependentCurrentJVMTimeMillis() + "&" + streamQuery.toString());
        entries = restoreFromString(br.getRequest().getHtmlCode(), TypeRef.MAP);
        if (!"OK".equals(entries.get("status"))) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Unexpected stream status: " + entries.get("status"));
        }
        final FilePackage fp = FilePackage.getInstance();
        fp.setName(title);
        fp.setPackageKey("sltrooms://room/" + roomID);
        final List<Map<String, Object>> mediaItems = (List<Map<String, Object>>) entries.get("media");
        for (final Map<String, Object> media : mediaItems) {
            final String id = (String) media.get("id");
            final String extension = (String) media.get("extension");
            final UrlQuery dlQuery = new UrlQuery();
            dlQuery.appendEncoded("load", (String) media.get("load"));
            dlQuery.appendEncoded("sec", (String) media.get("sec"));
            dlQuery.appendEncoded("img_id", id);
            final String endpoint = "mp4".equalsIgnoreCase(extension) ? "inc/get_video.php" : "inc/get_image.php";
            final DownloadLink link = this.createDownloadlink(DirectHTTP.createURLForThisPlugin(base + endpoint + "?" + dlQuery.toString()));
            link.setFinalFileName(id + "." + extension);
            link.setAvailable(true);
            link._setFilePackage(fp);
            ret.add(link);
        }
        /*
         * The stream reports the highest media ID of the room. If fewer items were returned, files may be missing (e.g. deleted or hidden).
         */
        final Map<String, Object> stream = (Map<String, Object>) entries.get("stream");
        final int expectedItems = ((Number) stream.get("media")).intValue();
        if (mediaItems.size() < expectedItems) {
            logger.warning("Possibly missing files in room " + roomID + ": Stream reports media ID " + expectedItems + " but only " + mediaItems.size() + " items were returned");
        }
        return ret;
    }
}
