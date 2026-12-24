package org.jdownloader.plugins.controller.host;

import java.util.EnumSet;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;

import org.jdownloader.plugins.controller.LazyPlugin.FEATURE;

/**
 * Filter class to query plugins with specific criteria
 */
public class LazyHostPluginFilter {
    /**
     * Ready-made filter matching all multihoster plugins ({@link FEATURE#MULTIHOST}). Shared instance; treat it as read-only and do not
     * reconfigure it (create a new {@link LazyHostPluginFilter} instead if other criteria are needed).
     */
    public static final LazyHostPluginFilter ALL_MULTIHOSTERS    = new LazyHostPluginFilter().setFeatures(FEATURE.MULTIHOST).lock();
    /**
     * Ready-made filter matching all captcha solver plugins ({@link FEATURE#CAPTCHA_SOLVER}). Shared instance; treat it as read-only and do
     * not reconfigure it (create a new {@link LazyHostPluginFilter} instead if other criteria are needed).
     */
    public static final LazyHostPluginFilter ALL_CAPTCHA_SOLVERS = new LazyHostPluginFilter().setFeatures(FEATURE.CAPTCHA_SOLVER).lock();
    protected Set<String>                    hosts               = null;
    protected Boolean                        premium             = null;
    protected EnumSet<FEATURE>               features            = null;
    protected EnumSet<FEATURE>               featuresNot         = null;
    protected Integer                        maxResultsNum       = null;

    /**
     * Creates a new plugin filter with no criteria (matches all plugins)
     */
    public LazyHostPluginFilter() {
        // Default constructor with no criteria
    }

    public LazyHostPluginFilter(LazyHostPluginFilter source) {
        if (source != null) {
            this.hosts = source.hosts;
            this.premium = source.premium;
            this.maxResultsNum = source.maxResultsNum;
            this.features = source.features;
            this.featuresNot = source.featuresNot;
        }
    }

    /**
     * Creates a new plugin filter for multiple hosts
     *
     * @param hosts
     *            the list of hosts to filter for
     */
    public LazyHostPluginFilter(List<String> hosts) {
        this(hosts != null ? hosts.toArray(new String[0]) : null);
    }

    public LazyHostPluginFilter lock() {
        return new LazyHostPluginFilter(this) {
            @Override
            public boolean isLocked() {
                return true;
            }
        };
    }

    protected void checkLockedStatus() throws IllegalStateException {
        if (isLocked()) {
            throw new IllegalStateException("cannot modify locked filter");
        }
    }

    public boolean isLocked() {
        return false;
    }

    /**
     * Creates a new plugin filter for multiple hosts using varargs
     *
     * @param hosts
     *            variable number of hosts to filter for
     */
    public LazyHostPluginFilter(String... hosts) {
        setHosts(hosts);
    }

    /**
     * Filter plugins by premium capability
     *
     * @param premium
     *            true to match only premium-enabled plugins, false to match only non-premium plugins
     * @return this filter for chaining
     */
    public LazyHostPluginFilter setPremium(Boolean premium) {
        checkLockedStatus();
        this.premium = premium;
        return this;
    }

    /**
     * Filter plugins by features
     *
     * @param features
     *            variable number of features that the plugin must have
     * @return this filter for chaining
     */
    public LazyHostPluginFilter setFeatures(FEATURE... features) {
        checkLockedStatus();
        if (features != null && features.length > 0) {
            this.features = FEATURE.of(features);
        } else {
            this.features = null;
        }
        return this;
    }

    public LazyHostPluginFilter setFeaturesNot(FEATURE... featuresNot) {
        checkLockedStatus();
        if (featuresNot != null && featuresNot.length > 0) {
            this.featuresNot = FEATURE.of(featuresNot);
        } else {
            this.featuresNot = null;
        }
        return this;
    }

    public EnumSet<FEATURE> getFeatures() {
        return features;
    }

    public EnumSet<FEATURE> getFeaturesNot() {
        return featuresNot;
    }

    /**
     * Set the list of hosts to filter for
     *
     * @param hosts
     *            list of hosts to filter for
     * @return this filter for chaining
     */
    public LazyHostPluginFilter setHosts(String... hosts) {
        checkLockedStatus();
        if (hosts != null && hosts.length > 0) {
            this.hosts = new HashSet<String>(hosts.length);
            for (final String host : hosts) {
                this.hosts.add(host.toLowerCase(Locale.ROOT));
            }
        } else {
            this.hosts = null;
        }
        return this;
    }

    /**
     * Get the hosts list to filter for
     *
     * @return the list of hosts
     */
    public Set<String> getHosts() {
        return hosts;
    }

    /**
     * Limit the maximum number of results returned by the filter
     *
     * @param maxResultsNum
     *            maximum number of results to return, or null for unlimited results
     * @return this filter for chaining
     */
    public LazyHostPluginFilter setMaxResultsNum(Integer maxResultsNum) {
        checkLockedStatus();
        this.maxResultsNum = maxResultsNum;
        return this;
    }

    public Integer getMaxResultsNum() {
        return maxResultsNum;
    }

    protected boolean matchesFeatures(LazyHostPlugin plugin) {
        final Set<FEATURE> features = this.getFeatures();
        if (features == null || features.isEmpty()) {
            return true;
        }
        final Set<FEATURE> pluginFeatures = plugin.getFeatures();
        if (pluginFeatures == null || pluginFeatures.size() == 0) {
            return false;
        }
        return pluginFeatures.containsAll(features);
    }

    protected boolean matchesFeaturesNot(LazyHostPlugin plugin) {
        final Set<FEATURE> featuresNot = this.getFeaturesNot();
        if (featuresNot == null || featuresNot.isEmpty()) {
            return true;
        }
        final Set<FEATURE> pluginFeatures = plugin.getFeatures();
        if (pluginFeatures == null || pluginFeatures.size() == 0) {
            return true;
        }
        for (final FEATURE featureNot : featuresNot) {
            if (pluginFeatures.contains(featureNot)) {
                return false;
            }
        }
        return true;
    }

    protected boolean matchesHost(final LazyHostPlugin plugin) {
        final Set<String> hosts = getHosts();
        if (hosts == null || hosts.isEmpty()) {
            return true;
        }
        final String pluginHost = plugin.getDisplayName();
        return pluginHost != null && hosts.contains(pluginHost.toLowerCase(Locale.ROOT));
    }

    /**
     * Check if a plugin matches the filter criteria
     *
     * @param plugin
     *            the plugin to check
     * @return true if the plugin matches all filter criteria, false otherwise
     */
    public boolean matches(final LazyHostPlugin plugin) {
        if (plugin == null) {
            return false;
        }
        // Check premium
        final Boolean premium = this.premium;
        if (premium != null && premium.booleanValue() != plugin.isPremium()) {
            return false;
        }
        // Check features not
        if (!matchesFeaturesNot(plugin)) {
            return false;
        }
        // Check features
        if (!matchesFeatures(plugin)) {
            return false;
        }
        // Check hosts list
        if (!matchesHost(plugin)) {
            return false;
        }
        return true;
    }
}