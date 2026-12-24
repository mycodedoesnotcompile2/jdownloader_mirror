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

import org.appwork.storage.TypeRef;

import jd.PluginWrapper;
import jd.controlling.ProgressController;
import jd.http.Browser;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.plugins.CryptedLink;
import jd.plugins.DecrypterPlugin;
import jd.plugins.DownloadLink;
import jd.plugins.FilePackage;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForDecrypt;
import jd.plugins.hoster.DirectHTTP;

@DecrypterPlugin(revision = "$Revision: 54403 $", interfaceVersion = 3, names = {}, urls = {})
public class ImaglrComCrawler extends PluginForDecrypt {
    public ImaglrComCrawler(PluginWrapper wrapper) {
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
        ret.add(new String[] { "imaglr.com" });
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
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "/post/(\\d+)");
        }
        return ret.toArray(new String[0]);
    }

    @Override
    public ArrayList<DownloadLink> decryptIt(final CryptedLink param, ProgressController progress) throws Exception {
        final ArrayList<DownloadLink> ret = new ArrayList<DownloadLink>();
        final String contenturl = param.getCryptedUrl();
        final String postID = new Regex(contenturl, "/post/(\\d+)").getMatch(0);
        br.getPage(contenturl);
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        /* Post data is embedded as Inertia.js page object in the "data-page" attribute of the app root element. */
        final String json = br.getRegex("id=\"app\"[^>]*data-page=\"([^\"]+)\"").getMatch(0);
        if (json == null) {
            throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
        }
        final Map<String, Object> root = restoreFromString(Encoding.htmlOnlyDecode(json), TypeRef.MAP);
        final Map<String, Object> props = (Map<String, Object>) root.get("props");
        final Map<String, Object> post = (Map<String, Object>) ((Map<String, Object>) props.get("post")).get("data");
        final String username = (String) ((Map<String, Object>) post.get("user")).get("name");
        final FilePackage fp = FilePackage.getInstance();
        fp.setName(username + " - " + postID);
        fp.setPackageKey("imaglr://post/" + postID);
        {
            final List<Map<String, Object>> medias = (List<Map<String, Object>>) post.get("media");
            for (final Map<String, Object> media : medias) {
                final DownloadLink link = this.createDownloadlink(DirectHTTP.createURLForThisPlugin((String) media.get("media_url")));
                link.setAvailable(true);
                link.setContentUrl(contenturl);
                link.setProperty(DirectHTTP.PROPERTY_CUSTOM_HOST, getHost());
                link._setFilePackage(fp);
                ret.add(link);
            }
        }
        final Map<String, Object> repost_from = (Map<String, Object>) post.get("reposted_from");
        if (repost_from != null && repost_from.get("media") != null) {
            final List<Map<String, Object>> medias = (List<Map<String, Object>>) repost_from.get("media");
            for (final Map<String, Object> media : medias) {
                final DownloadLink link = this.createDownloadlink(DirectHTTP.createURLForThisPlugin((String) media.get("media_url")));
                link.setAvailable(true);
                link.setContentUrl(contenturl);
                link.setProperty(DirectHTTP.PROPERTY_CUSTOM_HOST, getHost());
                link._setFilePackage(fp);
                ret.add(link);
            }
        }
        return ret;
    }
}
