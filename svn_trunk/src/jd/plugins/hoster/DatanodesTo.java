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

import java.io.IOException;
import java.net.URLEncoder;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import org.appwork.exceptions.WTFException;
import org.appwork.net.protocol.http.HTTPConstants;
import org.appwork.storage.TypeRef;
import org.appwork.utils.StringUtils;
import org.appwork.utils.formatter.SizeFormatter;
import org.appwork.utils.formatter.TimeFormatter;
import org.jdownloader.captcha.v2.CaptchaHosterHelperInterface;
import org.jdownloader.captcha.v2.challenge.recaptcha.v2.CaptchaHelperHostPluginRecaptchaV2;
import org.jdownloader.plugins.components.XFileSharingProBasic;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.nutils.encoding.Encoding;
import jd.parser.Regex;
import jd.parser.html.Form;
import jd.parser.html.InputField;
import jd.plugins.Account;
import jd.plugins.Account.AccountType;
import jd.plugins.AccountInfo;
import jd.plugins.DownloadLink;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.components.UserAgents;

@HostPlugin(revision = "$Revision: 54403 $", interfaceVersion = 3, names = {}, urls = {})
public class DatanodesTo extends XFileSharingProBasic {
    public DatanodesTo(final PluginWrapper wrapper) {
        super(wrapper);
        this.enablePremium(super.getPurchasePremiumURL());
    }

    /**
     * DEV NOTES XfileSharingProBasic Version SEE SUPER-CLASS<br />
     * mods: See overridden functions<br />
     * limit-info: 2022-12-05: No limits <br />
     * captchatype-info: 2022-12-05: null <br />
     * other:<br />
     */
    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        // each entry in List<String[]> will result in one PluginForHost, Plugin.getHost() will return String[0]->main domain
        ret.add(new String[] { "datanodes.to" });
        return ret;
    }

    public static String[] getAnnotationNames() {
        return buildAnnotationNames(getPluginDomains());
    }

    @Override
    public void init() {
        super.init();
        Browser.setRequestIntervalLimitGlobal(getHost(), 500);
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
    public String[] scanInfo(final String html, final String[] fileInfo) {
        /* 2026-04-20 */
        super.scanInfo(html, fileInfo);
        String filename = new Regex(html, "file-actions link=\"https?://[^/]+/[a-z0-9]{12}/([^/\"]+)\"").getMatch(0);
        if (!StringUtils.isEmpty(filename)) {
            fileInfo[0] = filename;
        }
        return fileInfo;
    }

    @Override
    public Form findFormDownload1Free(final Browser br) throws Exception {
        final Form ret = br == null ? null : br.getFormbyProperty("id", "downloadForm");
        if (ret != null) {
            final String method_free_key = "method_free";
            final InputField ifield = ret.getInputFieldByName(method_free_key);
            if (ifield == null || ifield.getValue() == null || ifield.isDisabled()) {
                ret.removeInputField(ifield);
                String method_free_value = ret.getRegex("name=\"" + method_free_key + "\"[^>]*?value=\"([^<>\"]+)\"").getMatch(0);
                if (method_free_value == null) {
                    method_free_value = ret.getRegex("value=\"([^<>\"]+)\"[^>]*?name=\"" + method_free_key + "\"").getMatch(0);
                }
                if (method_free_value == null || method_free_value.equals("")) {
                    method_free_value = "Free Download";
                } else {
                    method_free_value = Encoding.htmlDecode(method_free_value);
                }
                ret.put(method_free_key, Encoding.urlEncode(method_free_value));
            }
            return ret;
        }
        return super.findFormDownload1Free(br);
    }

    @Override
    protected Form findFormDownload2Free(final Browser br) {
        Form form = super.findFormDownload2Free(br);
        if (form != null) {
            form.put("g_captch__a", "1");
            return form;
        }
        /* Special: Form gets added via JS. Assume that if we find the pre download wait, we can return the static form. */
        final String waitStr = regexWaittime(br);
        if (waitStr != null) {
            final String fuid = this.getFUIDFromURL(this.getDownloadLink());
            final String randStr = br.getRegex("rand=\"([^\"]+)\"").getMatch(0);
            final String dl_token = br.getRegex("dl-token=\"([^\"]+)\"").getMatch(0);
            /* Both values are attributes of the <download-countdown> component and the free method text is localized. */
            final String refererAttr = br.getRegex("<download-countdown[^>]*?\\sreferer=\"([^\"]*)\"").getMatch(0);
            final String freeMethodAttr = br.getRegex("<download-countdown[^>]*?\\sfree-method=\"([^\"]+)\"").getMatch(0);
            final String referer = StringUtils.isEmpty(refererAttr) ? br.getURL() : Encoding.htmlDecode(refererAttr);
            final String freeMethod = StringUtils.isEmpty(freeMethodAttr) ? "Free Download >>" : Encoding.htmlDecode(freeMethodAttr);
            final StringBuilder formString = new StringBuilder();
            try {
                formString.append("<form method=\"POST\">").append("\r\n");
                formString.append("<input type=\"text\" id=\"op\" name=\"op\" value=\"" + URLEncoder.encode("download2", "UTF-8") + "\">").append("\r\n");
                formString.append("<input type=\"text\" id=\"g_captch__a\" name=\"g_captch__a\" value=\"" + URLEncoder.encode("1", "UTF-8") + "\">").append("\r\n");
                formString.append("<input type=\"text\" id=\"id\" name=\"id\" value=\"" + URLEncoder.encode(fuid, "UTF-8") + "\">").append("\r\n");
                formString.append("<input type=\"text\" id=\"rand\" name=\"rand\" value=\"" + URLEncoder.encode(StringUtils.valueOrEmpty(randStr), "UTF-8") + "\">").append("\r\n");
                if (dl_token != null) {
                    formString.append("<input type=\"text\" id=\"dl_token\" name=\"dl_token\" value=\"" + URLEncoder.encode(dl_token, "UTF-8") + "\">").append("\r\n");
                }
                formString.append("<input type=\"text\" id=\"referer\" name=\"referer\" value=\"" + URLEncoder.encode(referer, "UTF-8") + "\">").append("\r\n");
                formString.append("<input type=\"text\" id=\"method_free\" name=\"method_free\" value=\"" + URLEncoder.encode(freeMethod, "UTF-8") + "\">").append("\r\n");
                formString.append("<input type=\"text\" id=\"method_premium\" name=\"method_premium\" value=\"" + URLEncoder.encode("", "UTF-8") + "\">").append("\r\n");
                final String captcha_html = br.getRegex("captcha-html=\"(.*?)\"").getMatch(0);
                if (captcha_html != null) {
                    formString.append(Encoding.htmlOnlyDecode(captcha_html));
                }
                formString.append("</form>").append("\r\n");
                form = new Form(formString.toString());
            } catch (IOException e) {
                throw new WTFException(e);
            }
        }
        return form;
    }

    @Override
    protected void fetchAccountInfoWebsiteStorage(final Browser br, final Account account, final AccountInfo ai) throws Exception {
        /*
         * Example 1: "Used space</p> <p ...>1911.40 <span ...>GB</span></p> <p ...>193 files &middot; unlimited space</p>"<br> Example 2
         * (with storage limit): "Used space</p> <p ...>0.00 <span ...>/ 1024 GB</span></p>"
         */
        final String[] space = br.getRegex(">\\s*Used space\\s*</p>.*?<p[^>]*>\\s*([0-9\\.]+)\\s*<span[^>]*>\\s*(?:/\\s*[0-9\\.]+\\s*)?(KB|MB|GB|TB)\\s*</span>").getRow(0);
        if (space == null) {
            super.fetchAccountInfoWebsiteStorage(br, account, ai);
            return;
        }
        ai.setUsedSpace(SizeFormatter.getSize(space[0] + " " + space[1]));
        final String filesNumStr = br.getRegex(">\\s*(\\d+)\\s*files\\s*&middot;").getMatch(0);
        if (filesNumStr != null) {
            ai.setFilesNum(Long.parseLong(filesNumStr));
        }
    }

    @Override
    protected String findExpireDate(Browser br) throws Exception {
        /*
         * <p class="text-paper/92 text-base md:text-lg leading-relaxed m-0">51 days left. Add more time below: a new plan is added on top
         * of what you have.</p>
         */
        final String left = br.getRegex(">\\s*(.*?)\\s*left.\\s*Add more").getMatch(0);
        if (left != null) {
            return left;
        }
        return super.findExpireDate(br);
    }

    @Override
    protected Long fetchAccountInfoWebsiteExpireDate(final Browser br, final Account account, final AccountInfo ai) throws Exception {
        if (!StringUtils.endsWithCaseInsensitive(br.getURL(), "/?op=my_account")) {
            getPage("/?op=my_account");
        }
        /* Example: "Valid until <span class="font-medium text-gray-700">Feb 10, 2027</span>" */
        String expireDateStr = br.getRegex("Valid until\\s*<span[^>]*>\\s*([A-Za-z]+ \\d{1,2}, \\d{4})\\s*</span>").getMatch(0);
        if (expireDateStr == null) {
            /* <span class="menu-account-plan" data-plan-line data-premium="1" data-dated="1">Premium until Feb 10, 2027</span> */
            expireDateStr = br.getRegex(">\\s*Premium until ([A-Za-z]+ \\d{1,2}, \\d{4})\\s*<").getMatch(0);
        }
        if (expireDateStr != null) {
            final long timestamp = TimeFormatter.getMilliSeconds(expireDateStr, "MMM dd, yyyy", Locale.ENGLISH);
            if (timestamp > 0) {
                return timestamp;
            }
        }
        return super.fetchAccountInfoWebsiteExpireDate(br, account, ai);
    }

    @Override
    protected String regexWaittime(final Browser br) {
        final String waitSecondsStr = br.getRegex("countdown=\"(\\d+)\"").getMatch(0);
        if (waitSecondsStr != null) {
            return waitSecondsStr;
        } else {
            return super.regexWaittime(br);
        }
    }

    @Override
    protected void checkErrors(final Browser br, final String html, final DownloadLink link, final Account account) throws NumberFormatException, PluginException {
        if (br.containsHTML(">\\s*Not allowed from domain you")) {
            /* 2023-02-21 */
            throw new PluginException(LinkStatus.ERROR_FATAL, "Not allowed from domain you're coming from");
        }
        super.checkErrors(br, html, link, account);
    }

    @Override
    public Browser prepBrowser(final Browser prepBr, final String host) {
        if (!(this.browserPrepped.containsKey(prepBr) && this.browserPrepped.get(prepBr) == Boolean.TRUE)) {
            super.prepBrowser(prepBr, host);
            /* 2023-02-21: Bypasses their simple "referer protection" */
            prepBr.getHeaders().put("Referer", "https://datanodes.to/users");
            prepBr.getHeaders().put(HTTPConstants.HEADER_REQUEST_USER_AGENT, UserAgents.generate().getUserAgentString());
        }
        return prepBr;
    }

    @Override
    public void handleCaptcha(final DownloadLink link, Browser br, final Form captchaForm) throws Exception {
        if (captchaForm != null && br.containsHTML("g-recaptcha-response")) {
            final CaptchaHelperHostPluginRecaptchaV2 rc2 = getCaptchaHelperHostPluginRecaptchaV2(this, br, captchaForm);
            logger.info("Detected captcha method \"RecaptchaV2\" type '" + rc2.getType() + "' for this host");
            final CaptchaHosterHelperInterface captchaHelper = rc2;
            this.waitBeforeInteractiveCaptcha(link, rc2.getSolutionTimeout());
            final String captchaResponse = captchaHelper.getToken();
            captchaForm.put("g-recaptcha-response", Encoding.urlEncode(captchaResponse));
        } else {
            super.handleCaptcha(link, br, captchaForm);
        }
    }

    @Override
    public boolean isPremiumOnly(final Browser br) {
        Form download1 = null;
        Form download2 = null;
        try {
            download1 = this.findFormDownload1Free(br);
            download2 = this.findFormDownload2Free(br);
        } catch (final Exception ignore) {
            ignore.printStackTrace();
        }
        if (br.containsHTML("/premium") && (download1 == null && download2 == null)) {
            return true;
        } else {
            return super.isPremiumOnly(br);
        }
    }

    @Override
    protected String getDllink(final DownloadLink link, final Account account, final Browser br, String src) {
        if (src != null && src.startsWith("{")) {
            extract_url_from_json: try {
                /* Parse json response */
                final Map<String, Object> entries = restoreFromString(src, TypeRef.MAP);
                String url = (String) entries.get("url");
                if (StringUtils.isEmpty(url)) {
                    logger.warning("Failed to find directurl in json");
                    /* Do not return here, return at the end of the function!! */
                    break extract_url_from_json;
                }
                /* Check for encoded value and decode it if needed. */
                if (StringUtils.startsWithCaseInsensitive(url, "https%3A%2F")) {
                    url = Encoding.htmlDecode(url);
                }
                /* url might have newlines in it */
                url = url.replace("\r", "").replace("\n", "");
                return url;
            } catch (final Throwable ignore) {
                logger.log(ignore);
            }
        }
        return super.getDllink(link, account, br, src);
    }
}