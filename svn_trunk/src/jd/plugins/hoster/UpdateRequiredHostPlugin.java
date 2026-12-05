package jd.plugins.hoster;

import java.util.concurrent.TimeUnit;

import org.jdownloader.plugins.controller.LazyPlugin;
import org.jdownloader.plugins.controller.UpdateRequiredClassNotFoundException;
import org.jdownloader.plugins.controller.host.LazyHostPlugin;
import org.jdownloader.plugins.controller.host.PluginFinder;

import jd.PluginWrapper;
import jd.plugins.Account;
import jd.plugins.AccountInfo;
import jd.plugins.DownloadLink;
import jd.plugins.DownloadLink.AvailableStatus;
import jd.plugins.HostPlugin;
import jd.plugins.LinkStatus;
import jd.plugins.PluginException;
import jd.plugins.PluginForHost;

/**
 * This plugin only serves as a FallBack in case another plugin could not be initiated
 *
 * @author daniel
 *
 */
@HostPlugin(revision = "$Revision: 54236 $", interfaceVersion = 3, names = { "UpdateRequired" }, urls = { "LXISAWESOME" })
public class UpdateRequiredHostPlugin extends PluginForHost {
    public UpdateRequiredHostPlugin(PluginWrapper wrapper) {
        super(wrapper);
    }

    @Override
    public String getAGBLink() {
        return null;
    }

    public String getHost(DownloadLink link, Account account, boolean includeSubdomain) {
        if (link != null) {
            return link.getHost();
        } else if (account != null) {
            return account.getHoster();
        } else {
            return null;
        }
    };

    @Override
    public AccountInfo fetchAccountInfo(Account account) throws Exception {
        AccountInfo ai = new AccountInfo();
        ai.setStatus("Update required:" + account.getHoster());
        return ai;
    }

    @Override
    public AvailableStatus requestFileInformation(DownloadLink parameter) throws Exception {
        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Update required:" + parameter.getHost());
    }

    @Override
    public void handleFree(DownloadLink link) throws Exception {
        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Update required:" + link.getHost());
    }

    @Override
    public void handlePremium(DownloadLink link, Account account) throws Exception {
        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Update required:" + link.getHost());
    }

    @Override
    public void handleMultiHost(DownloadLink downloadLink, Account account) throws Exception {
        throw new PluginException(LinkStatus.ERROR_PLUGIN_DEFECT, "Update required:" + downloadLink.getHost());
    }

    private final String PROPERTY_FIRST_ASSIGN_TIMESTAMP = "UpdateRequiredHostPlugin_ts";
    private final long   autoOfflineTimeout              = TimeUnit.DAYS.toMillis(30);

    @Override
    public PluginForHost assignPlugin(PluginFinder pluginFinder, final DownloadLink link) {
        if (link != null) {
            link.setDefaultPlugin(this);
            final long firstAssignTimestamp = link.getLongProperty(PROPERTY_FIRST_ASSIGN_TIMESTAMP, -1);
            if (firstAssignTimestamp == -1) {
                link.setProperty(PROPERTY_FIRST_ASSIGN_TIMESTAMP, System.currentTimeMillis());
            } else if (System.currentTimeMillis() - firstAssignTimestamp > autoOfflineTimeout) {
                final LazyHostPlugin lazyPlugin = pluginFinder._assignHost("jd.plugins.hoster.Offline.org");
                final PluginForHost offlinePlugin;
                try {
                    if (lazyPlugin != null && (offlinePlugin = pluginFinder.getPlugin(lazyPlugin)) != null) {
                        link.setProperty(Offline.PROPERTY_OLD_HOST, link.getHost());
                        link.setHost(lazyPlugin.getHost());
                        return offlinePlugin.assignPlugin(pluginFinder, link);
                    }
                } catch (UpdateRequiredClassNotFoundException e) {
                    e.printStackTrace();
                }
            }
            return this;
        } else {
            return null;
        }
    }

    @Override
    public boolean assignPlugin(Account account) {
        if (account != null) {
            account.setPlugin(this);
            return true;
        } else {
            return false;
        }
    }

    @Override
    public LazyPlugin.FEATURE[] getFeatures() {
        return new LazyPlugin.FEATURE[] { LazyPlugin.FEATURE.INTERNAL };
    }

    @Override
    public void reset() {
    }

    @Override
    public void resetDownloadlink(DownloadLink link) {
    }
}
