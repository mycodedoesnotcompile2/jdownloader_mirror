//jDownloader - Downloadmanager
//Copyright (C) 2013  JD-Team support@jdownloader.org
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

import java.net.URL;
import java.util.ArrayList;
import java.util.List;
import java.util.Set;
import java.util.regex.Pattern;

import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.utils.Regex;
import org.appwork.utils.StringUtils;
import org.jdownloader.plugins.components.XFileSharingProBasic;
import org.jdownloader.plugins.controller.host.LazyHostPlugin;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.http.URLConnectionAdapter;
import jd.parser.html.Form;
import jd.parser.html.Form.MethodType;
import jd.plugins.Account;
import jd.plugins.Account.AccountType;
import jd.plugins.DownloadLink;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;

@HostPlugin(revision = "$Revision: 54409 $", interfaceVersion = 3, names = {}, urls = {})
public class ImagetwistCom extends XFileSharingProBasic {
    public ImagetwistCom(final PluginWrapper wrapper) {
        super(wrapper);
    }

    /**
     * DEV NOTES XfileSharingProBasic Version SEE SUPER-CLASS<br />
     * mods: See overridden functions<br />
     * limit-info:<br />
     * captchatype-info: 2019-02-11: null<br />
     * other:<br />
     */
    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "imagetwist.com", "croea.com", "imageshimage.com", "imagexport.com", "imagenpic.com" });
        /** 2026-07-15: Dedicated subdomain. Files hosted there cannot be accessed via "imagetwist.com" main domain! */
        ret.add(new String[] { "phun.imagetwist.com" });
        return ret;
    }

    @Override
    public Boolean verifyDownloadableContent(Set<LazyHostPlugin> plugins, URLConnectionAdapter urlConnection) {
        final Boolean ret = super.verifyDownloadableContent(plugins, urlConnection);
        if ((ret == null || Boolean.TRUE.equals(ret)) && isOfflineImage(urlConnection)) {
            return Boolean.FALSE;
        }
        return ret;
    }

    private boolean isOfflineImage(URLConnectionAdapter con) {
        if (con.getResponseCode() == 200 && StringUtils.containsIgnoreCase(con.getContentType(), "image") && StringUtils.contains(con.getHeaderField(HTTPConstants.HEADER_ETAG), "1638539258")) {
            return true;
        }
        return false;
    }

    @Override
    protected void followDownloadConnection(URLConnectionAdapter con, boolean ignore) throws Exception {
        if (isOfflineImage(con)) {
            con.disconnect();
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        super.followDownloadConnection(con, ignore);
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

    private static final Pattern PATTERN_THUMBNAIL = Pattern.compile("/(?:i|th)/\\d+/([a-z0-9]{12}).*");

    @Override
    public String getPluginContentURL(DownloadLink link) {
        final String url = link.getPluginPatternMatcher();
        if (PATTERN_THUMBNAIL.matcher(url).find()) {
            return "https://" + getHost() + "/" + getFUID(link, null);
        }
        return super.getPluginContentURL(link);
    }

    public static String[] buildAnnotationUrls(final List<String[]> pluginDomains) {
        final List<String> ret = new ArrayList<String>();
        for (final String[] domains : pluginDomains) {
            String regex = "https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "/[a-z0-9]{12}(/[^/#]+)?";
            // dot is optional, for example i6phun.imagetwist.com
            regex += "|https?://i(?:mg)?\\d+\\.?" + buildHostsPatternPart(domains) + PATTERN_THUMBNAIL.pattern();
            ret.add(regex);
        }
        return ret.toArray(new String[0]);
    }

    @Override
    protected boolean supports_availablecheck_filesize_html() {
        return false;
    }

    @Override
    protected String getDllinkImagehost(DownloadLink link, Account account, Browser br, final String src) {
        if ("phun.imagetwist.com".equals(getHost())) {
            final String dllink = new Regex(src, "src\\s*=\\s*\"(https?://[^\"]+)\"[^>]*class\\s*=\\s*\"pic").getMatch(0);
            if (dllink != null) {
                return dllink;
            }
        }
        return super.getDllinkImagehost(link, account, br, src);
    }

    @Override
    public Form findImageForm(Browser br) {
        final Form ret = super.findImageForm(br);
        if (ret != null) {
            return ret;
        }
        if (br.containsHTML(">\\s*Continue to your image\\s*<")) {
            // phun.imagetwist.com
            final Form con = new Form();
            con.setMethod(MethodType.GET);
            con.setAction(br.getURL());
            return con;
        }
        return null;
    }

    @Override
    protected boolean supports_availablecheck_alt() {
        /* 2021-04-12: Their mass-linkchecker is broken -> returns no results, see: https://imagetwist.com/?op=checkfiles */
        return false;
    }

    @Override
    public boolean isImagehoster() {
        return true;
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        if (account != null && account.getType() == AccountType.FREE) {
            /* Free Account */
            return false;
        } else if (account != null && account.getType() == AccountType.PREMIUM) {
            /* Premium account */
            return false;
        } else {
            /* Free(anonymous) and unknown account type */
            return false;
        }
    }

    @Override
    public int getMaxChunks(final Account account) {
        if (account != null && account.getType() == AccountType.FREE) {
            /* Free Account */
            return 1;
        } else if (account != null && account.getType() == AccountType.PREMIUM) {
            /* Premium account */
            return 1;
        } else {
            /* Free(anonymous) and unknown account type */
            return 1;
        }
    }

    @Override
    public int getMaxSimultaneousFreeAnonymousDownloads() {
        return -1;
    }

    @Override
    public int getMaxSimultaneousFreeAccountDownloads() {
        return -1;
    }

    @Override
    public int getMaxSimultanPremiumDownloadNum() {
        return -1;
    }

    @Override
    protected String getFUID(final String url, URL_TYPE type) {
        if (url != null && type == null) {
            try {
                return new Regex(new URL(url).getPath(), PATTERN_THUMBNAIL).getMatch(0);
            } catch (final Throwable e) {
            }
            return null;
        } else {
            return super.getFUID(url, type);
        }
    }

    @Override
    protected String getContentURL(final DownloadLink link) {
        if (link == null) {
            return null;
        }
        final String fuid = this.getFUIDFromURL(link);
        if (fuid != null) {
            return "https://" + getHost() + "/" + fuid;
        } else {
            return super.getContentURL(link);
        }
    }
}