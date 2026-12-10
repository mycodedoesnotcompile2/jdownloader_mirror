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

import org.jdownloader.plugins.components.XFileSharingProBasic;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.parser.html.Form;
import jd.plugins.Account;
import jd.plugins.Account.AccountType;
import jd.plugins.DownloadLink;
import jd.plugins.HostPlugin;

@HostPlugin(revision = "$Revision: 54303 $", interfaceVersion = 3, names = {}, urls = {})
public class DailyuploadsNet extends XFileSharingProBasic {
    public DailyuploadsNet(final PluginWrapper wrapper) {
        super(wrapper);
        this.enablePremium(super.getPurchasePremiumURL());
    }

    /**
     * DEV NOTES XfileSharingProBasic Version SEE SUPER-CLASS<br />
     * mods: See overridden functions<br />
     * limit-info:<br />
     * captchatype-info: null 4dignum reCaptchaV2<br />
     * other:<br />
     */
    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "dailyuploads.vip", "dailyuploads.net", "dailyuploads.cc", "dailyuploads.im", "dailyuploads.in", "dailyuploads.io" });
        return ret;
    }

    @Override
    public String rewriteHost(final String host) {
        /* 2026-12-10: Changed main domain from dailyuploads.net to dailyuploads.vip */
        return this.rewriteHost(getPluginDomains(), host);
    }

    @Override
    protected List<String> getDeadDomains() {
        final ArrayList<String> deadDomains = new ArrayList<String>();
        deadDomains.add("dailyuploads.in"); // 2026-08-12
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
            return 1;
        } else if (AccountType.PREMIUM.equals(type) || AccountType.LIFETIME.equals(type)) {
            /* Premium account */
            return 1;
        } else {
            /* Free(anonymous) and unknown account type */
            return 1;
        }
    }

    @Override
    public int getMaxSimultaneousFreeAnonymousDownloads() {
        return 8;
    }

    @Override
    public int getMaxSimultaneousFreeAccountDownloads() {
        return 8;
    }

    @Override
    public int getMaxSimultanPremiumDownloadNum() {
        return 8;
    }

    @Override
    protected String getDllink(final DownloadLink link, final Account account, final Browser br, String src) {
        /* 2020-05-08: Special */
        String dllink = super.getDllink(link, account, br, src);
        /* Avoid bad URLs which the main plugin may pickup. */
        if (dllink != null && dllink.matches("https?://.+adskeeper.+\\.\\d+\\.js")) {
            return null;
        }
        return dllink;
    }

    @Override
    public Form findFormDownload2Premium(final DownloadLink downloadLink, final Account account, final Browser br) throws Exception {
        /*
         * 2025-03-24: Special because they've renamed the forms' ID so it differs from XFS default: <form name="F29" method="POST"
         * action="" id="F29">
         */
        final Form form = br.getFormByInputFieldKeyValue("op", "download2");
        if (form != null) {
            return form;
        }
        return super.findFormDownload2Premium(downloadLink, account, br);
    }

    @Override
    protected boolean supports_availablecheck_filesize_html() {
        /*
         * 2026-06-23: File size is not displayed anymore on download1 page which means if we leave this enabled, parser will find and
         * return wrong value "4 GB".
         */
        return false;
    }
}