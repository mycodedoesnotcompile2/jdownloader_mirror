package org.jdownloader.plugins.components.config;

import org.appwork.storage.config.annotations.AboutConfig;
import org.appwork.storage.config.annotations.DefaultEnumValue;
import org.appwork.storage.config.annotations.DefaultOnNull;
import org.appwork.storage.config.annotations.DescriptionForConfigEntry;
import org.appwork.storage.config.annotations.LabelInterface;
import org.jdownloader.plugins.config.Order;
import org.jdownloader.plugins.config.PluginConfigInterface;
import org.jdownloader.plugins.config.PluginHost;
import org.jdownloader.plugins.config.Type;

@PluginHost(host = "kinox.fast", type = Type.CRAWLER)
public interface KinoxToConfig extends PluginConfigInterface {
    public static final TRANSLATION TRANSLATION = new TRANSLATION();

    public static class TRANSLATION {
        public String getHosterPriorityString_label() {
            return "Hoster-Präferenz";
        }

        public String getMirrorCrawlMode_label() {
            return "Wenn ein bevorzugter Hoster gefunden wurde";
        }
    }

    @AboutConfig
    @DescriptionForConfigEntry("Lege die Priorität der Hoster fest, z.B. 'voe, vidara'. Gemeint ist die Domain des Hosters (nicht die Anzeigenamen der Webseite wie Sirius oder Polaris). Es wird nur der erste verfügbare Hoster dieser Liste verwendet. Wenn keiner der bevorzugten Hoster gefunden wird, werden alle Mirrors hinzugefügt! Das reduziert die Anzahl der Captcha-Abfragen.")
    @Order(100)
    String getHosterPriorityString();

    void setHosterPriorityString(final String str);

    public static enum MirrorCrawlMode implements LabelInterface {
        FIRST_MATCHING {
            @Override
            public String getLabel() {
                return "Nur den ersten passenden Mirror crawlen";
            }
        },
        ALL_MATCHING {
            @Override
            public String getLabel() {
                return "Alle passenden Mirrors crawlen";
            }
        };
    }

    @AboutConfig
    @DefaultEnumValue("FIRST_MATCHING")
    @DescriptionForConfigEntry("Gilt nur, wenn ein bevorzugter Hoster gefunden wurde. Ohne Treffer werden immer alle Mirrors gecrawlt.")
    @Order(200)
    @DefaultOnNull
    MirrorCrawlMode getMirrorCrawlMode();

    void setMirrorCrawlMode(final MirrorCrawlMode mode);
}
