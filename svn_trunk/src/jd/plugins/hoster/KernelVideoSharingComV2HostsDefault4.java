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
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.regex.Pattern;

import jd.PluginWrapper;
import jd.http.Browser;
import jd.nutils.encoding.Encoding;
import jd.plugins.DownloadLink;
import jd.plugins.HostPlugin;
import jd.plugins.PluginException;

import org.appwork.utils.Regex;
import org.jdownloader.plugins.components.config.KVSConfig;

@HostPlugin(revision = "$Revision: 54343 $", interfaceVersion = 3, names = {}, urls = {})
public class KernelVideoSharingComV2HostsDefault4 extends KernelVideoSharingComV2 {
    public KernelVideoSharingComV2HostsDefault4(final PluginWrapper wrapper) {
        super(wrapper);
    }

    public static List<String[]> getPluginDomains() {
        final List<String[]> ret = new ArrayList<String[]>();
        ret.add(new String[] { "watcherotic.com" });
        ret.add(new String[] { "pimpbunny.com" });
        return ret;
    }

    @Override
    protected String getDllink(DownloadLink link, Browser br) throws PluginException, IOException {
        final String props[] = br.getRegex("props\\s*=\\s*\"(\\{.*?\\})\"").getColumn(0);
        for (String prop : props) {
            if (!prop.contains("initialSource")) {
                continue;
            }
            prop = Encoding.htmlOnlyDecode(prop);
            final String urls[] = new Regex(prop, "(https:[^\"]*/get_video/[^\"]+)").getColumn(0);
            if (urls == null) {
                continue;
            }
            final Map<Integer, String> qualityMap = new HashMap<Integer, String>();
            for (String url : urls) {
                if (!isValidDirectURL(br, url)) {
                    logger.info("Skipping invalid directurl: " + url);
                    continue;
                }
                String resolution = new Regex(url, "_(\\d+)p").getMatch(0);
                if (resolution == null) {
                    resolution = new Regex(prop, "0,\"(\\d+)p\"\\],\"quality\":\\[0,null\\],\"src\":\\[0,\"" + Pattern.quote(url)).getMatch(0);
                }
                if (resolution == null) {
                    logger.info("Skipping invalid directurl: " + url);
                    continue;
                }
                qualityMap.put(Integer.parseInt(resolution), url);
            }
            final String ret = handleQualitySelection(br, link, qualityMap);
            if (ret != null) {
                return ret;
            }
        }
        return super.getDllink(link, br);
    }

    public static String[] getAnnotationNames() {
        return buildAnnotationNames(getPluginDomains());
    }

    @Override
    public String[] siteSupportedNames() {
        return buildSupportedNames(getPluginDomains());
    }

    public static String[] getAnnotationUrls() {
        return KernelVideoSharingComV2.buildAnnotationUrlsDefaultVideosPatternWithoutFileID(getPluginDomains());
    }

    @Override
    protected KVSUrlType[] getKVSUrlType(String url) {
        // wrong KVSUrlType can lead for false FUID
        return new KVSUrlType[] { KVSUrlType.EMBED, KVSUrlType.VIDEOS_SLUG_NO_FUID };
    }

    @Override
    protected boolean hasFUIDInsideURL(final String url) {
        return false;
    }

    @Override
    public Class<? extends KVSConfig> getConfigInterface() {
        if (!"pimpbunny.com".equals(getHost())) {
            return null;
        }
        return KVSConfig.class;
    }

    @Override
    protected String generateContentURL(final String host, final String fuid, final String urlTitle) {
        return generateContentURLDefaultVideoPatternWithoutFileID(host, fuid, urlTitle);
    }
}