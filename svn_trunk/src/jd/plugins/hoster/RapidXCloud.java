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

import java.util.ArrayList;
import java.util.List;

import org.appwork.utils.Regex;
import org.jdownloader.plugins.components.XFileSharingProBasic;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.plugins.Account;
import jd.plugins.Account.AccountType;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;

@HostPlugin(revision = "$Revision: 54347 $", interfaceVersion = 3, names = {}, urls = {})
public class RapidXCloud extends XFileSharingProBasic {
    public RapidXCloud(final PluginWrapper wrapper) {
        super(wrapper);
        this.enablePremium(super.getPurchasePremiumURL());
    }

    /**
     * DEV NOTES XfileSharingProBasic Version SEE SUPER-CLASS<br />
     * mods: See overridden functions<br />
     * limit-info:<br />
     * captchatype-info: null 4dignum reCaptchaV2, hcaptcha<br />
     * other:<br />
     */
    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "rapidx.cloud" });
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
        return XFileSharingProBasic.buildAnnotationUrls(getPluginDomains());
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        final AccountType type = account != null ? account.getType() : null;
        if (AccountType.FREE.equals(type)) {
            /* Free Account */
            return true;
        } else if (AccountType.PREMIUM.equals(type) || AccountType.LIFETIME.equals(type)) {
            /* Premium account */
            return true;
        } else {
            /* Free(anonymous) and unknown account type */
            return true;
        }
    }

    @Override
    public int getMaxChunks(final Account account) {
        final AccountType type = account != null ? account.getType() : null;
        if (AccountType.FREE.equals(type)) {
            /* Free Account */
            return 0;
        } else if (AccountType.PREMIUM.equals(type) || AccountType.LIFETIME.equals(type)) {
            /* Premium account */
            return 0;
        } else {
            /* Free(anonymous) and unknown account type */
            return 0;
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
    protected void checkErrors(final Browser br, final String html, final DownloadLink link, final Account account) throws NumberFormatException, PluginException {
        super.checkErrors(br, html, link, account);
        if (br.containsHTML(">\\s*Downloads are temporarily disabled due to site maintenance")) {
            /* 2023-10-31 */
            throw new PluginException(LinkStatus.ERROR_HOSTER_TEMPORARILY_UNAVAILABLE, "Downloads are temporarily disabled due to site maintenance");
        } else if (br.containsHTML(">\\s*We will be back shortly")) {
            /* 2025-10-30 */
            throw new PluginException(LinkStatus.ERROR_HOSTER_TEMPORARILY_UNAVAILABLE, "Website is under maintenance: 'We will be back shortly'");
        }
    }

    @Override
    protected AvailableStatus massLinkcheckerParseFileInfo(final Browser br, final DownloadLink link) {
        /*
         * 2026-12-14: Online status is only given as a colored svg icon and the upstream method would pick up the dimensions of this icon
         * as file size.
         */
        final String fuid = this.getFUIDFromURL(link);
        final String html_for_fuid = br.getRegex("<tr[^>]*>((?!</?tr>).)*?" + fuid + "((?!</?tr>).)*?</tr>").getMatch(-1);
        if (html_for_fuid == null) {
            return AvailableStatus.UNCHECKED;
        }
        if (new Regex(html_for_fuid, "fill=\"red\"").patternFind()) {
            link.setAvailable(false);
            return AvailableStatus.FALSE;
        } else if (!new Regex(html_for_fuid, "fill=\"green\"").patternFind()) {
            return AvailableStatus.UNCHECKED;
        }
        link.setAvailable(true);
        final String filesize = new Regex(html_for_fuid, "<td[^>]*>\\s*(\\d+(?:\\.\\d+)?\\s*[KMGT]?B)\\s*</td>").getMatch(0);
        if (filesize != null) {
            link.setDownloadSize(parseSize(Size.FILE, filesize));
        }
        return AvailableStatus.TRUE;
    }

    @Override
    protected boolean supports_availablecheck_filesize_html() {
        /* 2026-12-14: No file size in html anymore, disabled to prevent false positives */
        return false;
    }
}