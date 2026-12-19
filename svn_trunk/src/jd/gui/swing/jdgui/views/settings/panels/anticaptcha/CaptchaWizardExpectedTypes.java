package jd.gui.swing.jdgui.views.settings.panels.anticaptcha;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.EnumSet;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicBoolean;

import org.appwork.utils.StringUtils;
import org.appwork.utils.Time;
import org.jdownloader.captcha.v2.CaptchaHistoryEntry;
import org.jdownloader.captcha.v2.CaptchaHistoryManager;
import org.jdownloader.logging.LogController;
import org.jdownloader.plugins.controller.UpdateRequiredClassNotFoundException;
import org.jdownloader.plugins.controller.host.LazyHostPlugin;

import jd.plugins.CaptchaType;
import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.PluginForHost;

/**
 * Finds the captcha types a hoster is expected to request, for the captcha wizard. Sources, the first one with a result wins:
 * <ol>
 * <li>The types the auto handling learned in this session, see {@link PluginForHost#getLearnedCaptchaTypes(String)}. An empty result there
 * means that no captcha was requested, so no other source is asked.</li>
 * <li>The types the plugin declares itself, see {@link jd.plugins.Plugin#getExpectedCaptchaTypes()}.</li>
 * <li>The types of the local captcha history of the domain.</li>
 * </ol>
 * Only types JDownloader can process are returned. The history is read once and the results are cached, so an instance is meant to live as
 * long as the wizard is open.
 */
public class CaptchaWizardExpectedTypes {
    private final Map<String, Set<CAPTCHA_TYPE>> history = new HashMap<String, Set<CAPTCHA_TYPE>>();
    /* Filled by the EDT and by the preload thread. */
    private final Map<String, Set<CAPTCHA_TYPE>> cache   = new ConcurrentHashMap<String, Set<CAPTCHA_TYPE>>();
    private final AtomicBoolean                  preloading = new AtomicBoolean(false);

    public CaptchaWizardExpectedTypes() {
        final Set<CAPTCHA_TYPE> processable = CaptchaType.getProcessableCaptchaTypes();
        for (final CaptchaHistoryEntry entry : CaptchaHistoryManager.getInstance().getAllEntries()) {
            final CAPTCHA_TYPE type = entry.getCaptcha_type();
            if (type != null && processable.contains(type) && StringUtils.isNotEmpty(entry.getDomain())) {
                final String key = entry.getDomain().toLowerCase(Locale.ENGLISH);
                Set<CAPTCHA_TYPE> types = history.get(key);
                if (types == null) {
                    types = EnumSet.noneOf(CAPTCHA_TYPE.class);
                    history.put(key, types);
                }
                types.add(type);
            }
        }
    }

    /**
     * Resolves the captcha types of all given hosters in a background thread, so {@link #get(LazyHostPlugin)} finds them in the cache later.
     * Loading the plugins of all hosters takes a while. Only the first call starts the thread. A hoster which is requested before the
     * thread reaches it is simply resolved by the caller.
     */
    public void preload(final Collection<LazyHostPlugin> plugins) {
        if (!preloading.compareAndSet(false, true)) {
            return;
        }
        final List<LazyHostPlugin> copy = new ArrayList<LazyHostPlugin>(plugins);
        final Thread thread = new Thread("CaptchaWizardExpectedTypes:preload") {
            @Override
            public void run() {
                final long start = Time.systemIndependentCurrentJVMTimeMillis();
                for (final LazyHostPlugin lazy : copy) {
                    get(lazy);
                }
                LogController.CL().info("Captcha wizard: Loaded the expected captcha types of " + copy.size() + " hosters in " + (Time.systemIndependentCurrentJVMTimeMillis() - start) + "ms");
            }
        };
        thread.setDaemon(true);
        thread.start();
    }

    /**
     * @return the expected and processable captcha types in the order of {@link CAPTCHA_TYPE}. Shared set which must not be modified,
     *         empty if none are known. Never null.
     */
    public Set<CAPTCHA_TYPE> get(final LazyHostPlugin lazy) {
        final String key = lazy.getHost().toLowerCase(Locale.ENGLISH);
        Set<CAPTCHA_TYPE> ret = cache.get(key);
        if (ret == null) {
            ret = Collections.unmodifiableSet(resolve(lazy, key));
            cache.put(key, ret);
        }
        return ret;
    }

    private Set<CAPTCHA_TYPE> resolve(final LazyHostPlugin lazy, final String key) {
        final Set<CAPTCHA_TYPE> processable = CaptchaType.getProcessableCaptchaTypes();
        final Set<CAPTCHA_TYPE> ret = EnumSet.noneOf(CAPTCHA_TYPE.class);
        final Set<CAPTCHA_TYPE> learned = PluginForHost.getLearnedCaptchaTypes(lazy.getHost());
        if (learned != null) {
            ret.addAll(learned);
            ret.retainAll(processable);
            return ret;
        }
        try {
            final PluginForHost plugin = lazy.getPrototype(null);
            /* The plugin returns null if it expects no captcha (or does not know its types). */
            final Set<CAPTCHA_TYPE> declared = plugin == null ? null : plugin.getExpectedCaptchaTypes();
            if (declared != null) {
                ret.addAll(declared);
                ret.retainAll(processable);
            }
        } catch (final UpdateRequiredClassNotFoundException e) {
            /* The plugin cannot be loaded: its captcha types are unknown. */
            LogController.CL().log(e);
        }
        if (ret.isEmpty()) {
            final Set<CAPTCHA_TYPE> fromHistory = history.get(key);
            if (fromHistory != null) {
                ret.addAll(fromHistory);
            }
        }
        return ret;
    }
}
