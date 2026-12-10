package org.jdownloader.gui.notify.captcha;

import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

import org.appwork.utils.Application;
import org.appwork.utils.swing.EDTRunner;
import org.jdownloader.captcha.v2.ChallengeSolver;
import org.jdownloader.captcha.v2.solverjob.SolverJob;
import org.jdownloader.gui.notify.AbstractBubbleSupport;
import org.jdownloader.gui.notify.BubbleNotify.AbstractNotifyWindowFactory;
import org.jdownloader.gui.notify.Element;
import org.jdownloader.gui.notify.gui.AbstractNotifyWindow;
import org.jdownloader.gui.translate._GUI;
import org.jdownloader.settings.staticreferences.CFG_CAPTCHA;

public class CESBubbleSupport extends AbstractBubbleSupport {

    private static final CESBubbleSupport INSTANCE = new CESBubbleSupport();

    /**
     * get the only existing instance of CESBubbleSupport. This is a singleton
     * 
     * @return
     */
    public static CESBubbleSupport getInstance() {
        return CESBubbleSupport.INSTANCE;
    }

    private CESBubbleSupport() {
        super(_GUI.T.CESBubbleSupport_CESBubbleSupport(), CFG_CAPTCHA.REMOTE_CAPTCHA_BUBBLE_ENABLED);
    }

    @Override
    public List<Element> getElements() {
        return null;
    }

    /* Bubbles by their job, until they are disposed. */
    private final Map<SolverJob<?>, CESBubble> bubbles = new ConcurrentHashMap<SolverJob<?>, CESBubble>();

    /**
     * Offers to send the captcha of a new job to an external solver before it is that solver's turn. The bubble does not delay anything. It is
     * only shown if there is something to offer: an external solver and a solver which needs the user, because without the latter the external
     * solver starts right away anyway.
     */
    public <T> void offer(final SolverJob<T> job) {
        if (Application.isHeadless() || !isEnabled()) {
            return;
        }
        boolean external = false;
        boolean manual = false;
        for (final ChallengeSolver<T> solver : job.getSolverList()) {
            external |= ChallengeSolver.SolverType.EXTERNAL.equals(solver.getSolverType());
            manual |= solver.getSolverType().requiresHuman();
        }
        if (!external || !manual) {
            return;
        }
        final EDTRunner runner = new EDTRunner() {
            @Override
            protected void runInEDT() {
                show(new AbstractNotifyWindowFactory() {
                    @Override
                    public AbstractNotifyWindow<?> buildAbstractNotifyWindow() {
                        final CESBubble bubble = new CESBubble(job);
                        bubbles.put(job, bubble);
                        return bubble;
                    }
                });
            }
        };
        runner.waitForEDT();
        if (runner.getInterruptException() != null) {
            /* waitForEDT swallows the interrupt. */
            Thread.currentThread().interrupt();
        }
    }

    /** The bubble of the given job or null. */
    public CESBubble getBubble(final SolverJob<?> job) {
        return bubbles.get(job);
    }

    void remove(final SolverJob<?> job) {
        bubbles.remove(job);
    }
}
