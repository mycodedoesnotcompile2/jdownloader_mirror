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
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.JSonStorage;
import org.appwork.storage.TypeRef;
import org.appwork.utils.encoding.Base64;
import org.jdownloader.captcha.v2.challenge.cloudflareturnstile.CaptchaHelperCrawlerPluginCloudflareTurnstile;

import jd.PluginWrapper;
import jd.controlling.ProgressController;
import jd.http.Browser;
import jd.parser.Regex;
import jd.plugins.CryptedLink;
import jd.plugins.DecrypterPlugin;
import jd.plugins.DownloadLink;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForDecrypt;

@DecrypterPlugin(revision = "$Revision: 54291 $", interfaceVersion = 3, names = {}, urls = {})
public class DevideosrcCo extends PluginForDecrypt {
    public DevideosrcCo(PluginWrapper wrapper) {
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
        ret.add(new String[] { "devideosrc.co" });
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
            /* 2026-12-09: devideosrc is frequently used by KinoxTo */
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "/(?:embed/download|movie)/(tt\\d+)");
        }
        return ret.toArray(new String[0]);
    }

    @Override
    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, ProgressController progress) throws Exception {
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final String imdbID = new Regex(param.getCryptedUrl(), "(?i)/(?:embed/download|movie)/(tt\\d+)").getMatch(0);
        if (imdbID == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        /* Links like /movie/<id> are converted: The download gate is always located at /embed/download/<id>. */
        final String contenturl = "https://" + getHost() + "/embed/download/" + imdbID;
        br.getPage(contenturl);
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        /* The page only contains a Cloudflare Turnstile gate. The links are loaded via API once the captcha has been solved. */
        final String siteKey = br.getRegex("data-sitekey=\"([^\"]+)\"").getMatch(0);
        if (siteKey == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Turnstile sitekey not found");
        }
        final String token = new CaptchaHelperCrawlerPluginCloudflareTurnstile(this, br, siteKey).getToken();
        final Map<String, Object> postdata = new HashMap<String, Object>();
        postdata.put("id", imdbID);
        postdata.put("token", token);
        final Browser brc = br.cloneBrowser();
        brc.getHeaders().put(HTTPConstants.HEADER_REQUEST_CONTENT_TYPE, "application/json");
        brc.getHeaders().put(HTTPConstants.HEADER_REQUEST_ACCEPT, "*/*");
        brc.getHeaders().put(HTTPConstants.HEADER_REQUEST_ORIGIN, "https://" + br.getHost());
        brc.getHeaders().put(HTTPConstants.HEADER_REQUEST_REFERER, contenturl);
        brc.postPageRaw("/api/download-sources", JSonStorage.serializeToJson(postdata));
        final Map<String, Object> response = restoreFromString(brc.getRequest().getHtmlCode(), TypeRef.MAP);
        if (!Boolean.TRUE.equals(response.get("ok"))) {
            /* Token rejected */
            throw new PluginException(LinkStatus.ERROR_CAPTCHA);
        }
        final String html = (String) response.get("html");
        /* Each row: hoster name, file size and a Base64 encoded target URL in the attribute 'data-dl'. */
        final String[] rows = new Regex(html, "<tr>(.*?)</tr>").getColumn(0);
        final Set<String> dupes = new HashSet<String>();
        for (final String row : rows) {
            final String encodedUrl = new Regex(row, "data-dl=\"([^\"]+)\"").getMatch(0);
            if (encodedUrl == null) {
                /* Table header */
                continue;
            }
            final String url = Base64.decodeToString(encodedUrl);
            if (!dupes.add(url)) {
                continue;
            }
            final DownloadLink link = createDownloadlink(url);
            /* Filesize is only given if provided by the host e.g. "2,2 GB". */
            final String filesize = new Regex(row, "class=\"num size\">\\s*([0-9.,]+\\s*[KMGT]?B)\\s*<").getMatch(0);
            if (filesize != null) {
                // link.setDownloadSize(SizeFormatter.getSize(filesize));
            }
            ret.add(link);
        }
        /*
         * Do not set FilePackage because we do not have a meaningful title. Also the results should all be mirrors thus auto package name-
         * and merge handling should work fine most of the time.
         */
        if (ret.isEmpty()) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        return ret;
    }

    @Override
    public int getMaxConcurrentProcessingInstances() {
        /* Every request needs a captcha. */
        return 1;
    }
}
