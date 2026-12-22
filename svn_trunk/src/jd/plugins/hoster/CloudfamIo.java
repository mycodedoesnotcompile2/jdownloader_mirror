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
import java.util.List;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.plugins.Account;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;

import org.appwork.utils.StringUtils;
import org.appwork.utils.formatter.SizeFormatter;

@HostPlugin(revision = "$Revision: 54392 $", interfaceVersion = 3, names = {}, urls = {})
public class CloudfamIo extends PluginForHost {
    public CloudfamIo(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public Browser createNewBrowserInstance() {
        final Browser br = super.createNewBrowserInstance();
        br.setFollowRedirects(true);
        return br;
    }

    @Override
    public String getAGBLink() {
        return "https://" + getHost();
    }

    private static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "cloudfam.io" });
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
        final List<String> ret = new ArrayList<String>();
        for (final String[] domains : getPluginDomains()) {
            ret.add("https?://(?:www\\.)?" + buildHostsPatternPart(domains) + "/(?:preload\\.php\\?slug=)?([a-z0-9]{8,})");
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
        return new Regex(link.getPluginPatternMatcher(), this.getSupportedLinks()).getMatch(0);
    }

    @Override
    public boolean isResumeable(final DownloadLink link, final Account account) {
        return true;
    }

    public int getMaxChunks(final DownloadLink link, final Account account) {
        return 0;
    }

    @Override
    protected String getDefaultFileName(DownloadLink link) {
        return this.getFID(link);
    }

    @Override
    public AvailableStatus requestFileInformation(final DownloadLink link) throws IOException, PluginException {
        this.setBrowserExclusive();
        /* Always use the canonical URL so that "preload.php?slug=..." links work too. */
        br.getPage("https://" + this.getHost() + "/" + this.getFID(link));
        if (br.getHttpConnection().getResponseCode() == 404) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        } else if (br.containsHTML(">\\s*The file you are looking for does not exist")) {
            throw new PluginException(LinkStatus.ERROR_FILE_NOT_FOUND);
        }
        scanFileInfo(link, false);
        return AvailableStatus.TRUE;
    }

    @Override
    public void handleFree(final DownloadLink link) throws Exception, PluginException {
        handleDownload(link);
    }

    private void handleDownload(final DownloadLink link) throws Exception, PluginException {
        final String directlinkproperty = "directurl";
        if (!attemptStoredDownloadurlDownload(link, directlinkproperty)) {
            requestFileInformation(link);
            final String fid = this.getFID(link);
            /* 2025-12-23: In browser there is some delay between these steps but it can be skipped. */
            final String redirectPattern = "(?:\"|')(/redirection\\d*\\.php\\?slug=[^\"']+)";
            String nextURL = br.getRegex(redirectPattern).getMatch(0);
            if (StringUtils.isEmpty(nextURL)) {
                throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT);
            }
            nextURL = Encoding.htmlOnlyDecode(nextURL);
            br.getPage(nextURL);
            for (int step = 1; step <= 5; step++) {
                String redirectURL = br.getRegex(redirectPattern).getMatch(0);
                if (redirectURL == null) {
                    logger.info("Exit step loop in round: " + step);
                    break;
                }
                logger.info("Step loop success: Step: " + step + " | URL: " + redirectURL);
                redirectURL = Encoding.htmlOnlyDecode(redirectURL);
                br.getPage(redirectURL);
            }
            /* 2026-12-21: New intermediate step "premium_upsell.php" which contains the link to the final step. It can be skipped via GET. */
            String upsellURL = br.getRegex("(?:\"|')(/premium_upsell\\.php\\?slug=[^\"']+)").getMatch(0);
            if (upsellURL != null) {
                upsellURL = Encoding.htmlOnlyDecode(upsellURL);
                br.getPage(upsellURL);
            } else {
                logger.warning("Failed to find upsell step");
            }
            String redirect3 = br.getRegex("\"(/" + fid + "\\?step=2[^\"]*)").getMatch(0);
            if (redirect3 != null) {
                redirect3 = Encoding.htmlOnlyDecode(redirect3);
                br.getPage(redirect3);
            } else {
                logger.warning("Failed to find redirect3");
            }
            scanFileInfo(link, true);
            final String dllink = "/download_handler.php?slug=" + fid;
            dl = jd.plugins.BrowserAdapter.openDownload(br, link, dllink, this.isResumeable(link, null), this.getMaxChunks(link, null));
            this.handleConnectionErrors(br, dl.getConnection());
            link.setProperty(directlinkproperty, dl.getConnection().getURL().toExternalForm());
        }
        dl.startDownload();
    }

    private void scanFileInfo(final DownloadLink link, final boolean logIfMissing) {
        String filename = br.getRegex("title=\"([^\"]+)").getMatch(0);
        String filesize = br.getRegex("File size\\s*</p>\\s*<p[^>]*>([^<]+)</p>").getMatch(0);
        if (filesize == null) {
            /* 2026-04-16 */
            filesize = br.getRegex("data-lucide=\"hard-drive\"[^>]*></i>([^<]+)</span>").getMatch(0);
        }
        if (filesize == null) {
            /* 2026-12-21: Preload and redirection pages: <span class="font-bold text-ink">114.06 MB</span> */
            filesize = br.getRegex("<span class=\"[^\"]*text-ink[^\"]*\">\\s*(\\d[\\d\\.,]*\\s*(?:[KMGT]i?)?B)\\s*</span>").getMatch(0);
        }
        if (filename != null) {
            filename = Encoding.htmlDecode(filename).trim();
            link.setName(filename);
        } else if (logIfMissing) {
            logger.warning("Failed to find filename");
        }
        if (filesize != null) {
            link.setDownloadSize(SizeFormatter.getSize(filesize.trim()));
        } else if (logIfMissing) {
            logger.warning("Failed to find filesize");
        }
    }

    @Override
    public boolean hasCaptcha(DownloadLink link, jd.plugins.Account acc) {
        return false;
    }

    private boolean attemptStoredDownloadurlDownload(final DownloadLink link, final String directlinkproperty) throws Exception {
        final String url = link.getStringProperty(directlinkproperty);
        if (StringUtils.isEmpty(url)) {
            return false;
        }
        try {
            final Browser brc = br.cloneBrowser();
            dl = new jd.plugins.BrowserAdapter().openDownload(brc, link, url, this.isResumeable(link, null), this.getMaxChunks(link, null));
            if (this.looksLikeDownloadableContent(dl.getConnection())) {
                return true;
            } else {
                brc.followConnection(true);
                throw new IOException();
            }
        } catch (final Throwable e) {
            logger.log(e);
            try {
                dl.getConnection().disconnect();
            } catch (Throwable ignore) {
            }
            return false;
        }
    }

    @Override
    public int getMaxSimultanFreeDownloadNum() {
        return Integer.MAX_VALUE;
    }
}