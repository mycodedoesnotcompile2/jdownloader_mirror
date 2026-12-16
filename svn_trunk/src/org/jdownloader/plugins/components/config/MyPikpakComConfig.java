package org.jdownloader.plugins.components.config;

import org.appwork.storage.config.annotations.AboutConfig;
import org.appwork.storage.config.annotations.DefaultBooleanValue;
import org.appwork.storage.config.annotations.DescriptionForConfigEntry;
import org.jdownloader.plugins.config.Order;
import org.jdownloader.plugins.config.PluginConfigInterface;
import org.jdownloader.plugins.config.PluginHost;
import org.jdownloader.plugins.config.Type;

@PluginHost(host = "mypikpak.com", type = Type.HOSTER)
public interface MyPikpakComConfig extends PluginConfigInterface {
    @AboutConfig
    @DescriptionForConfigEntry("Allow preview download? Anonymous users only get a preview of some files. If disabled, such files will fail instead of downloading an incomplete file.")
    @DefaultBooleanValue(false)
    @Order(10)
    boolean isAllowPreviewDownload();

    void setAllowPreviewDownload(boolean b);
}
