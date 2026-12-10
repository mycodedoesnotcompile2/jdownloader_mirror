package org.jdownloader.gui.notify.captcha;

import java.awt.event.ActionEvent;
import java.awt.event.ActionListener;
import java.util.ArrayList;
import java.util.List;

import javax.swing.Timer;

import org.appwork.utils.swing.EDTRunner;
import org.jdownloader.captcha.v2.ChallengeSolver;
import org.jdownloader.captcha.v2.solver.CESSolverJob;
import org.jdownloader.captcha.v2.solverjob.SolverJob;
import org.jdownloader.gui.notify.gui.AbstractNotifyWindow;
import org.jdownloader.gui.translate._GUI;

/**
 * One bubble per captcha job: As long as no external solver works on it, the bubble offers to send the captcha right away. Afterwards it shows
 * the status of the external solver. Nothing waits for the bubble, closing it only hides it.
 */
public class CESBubble extends AbstractNotifyWindow<CESBubbleContent> {

    private final SolverJob<?>          job;
    private final Timer                 updateTimer;
    /* External solvers which currently work on the captcha, the bubble shows the one which started last. Only used in the EDT. */
    private final List<CESSolverJob<?>> running = new ArrayList<CESSolverJob<?>>();

    public CESBubble(final SolverJob<?> job) {
        super(getCaption(job.getPendingExternalSolvers().get(0)), new CESBubbleContent(job, job.getPendingExternalSolvers().get(0)));
        this.job = job;
        getContentComponent().setBubble(this);
        updateTimer = new Timer(200, new ActionListener() {

            @Override
            public void actionPerformed(ActionEvent e) {
                if (!isClosed()) {
                    getContentComponent().update();
                }
            }
        });
        updateTimer.setRepeats(true);
        updateTimer.start();
    }

    static String getCaption(final ChallengeSolver<?> solver) {
        return _GUI.T.CESBubble_CESBubble2(solver.getService().getName(), solver.getService().getType().getLabel());
    }

    @Override
    protected int getTimeout() {
        return 0;
    }

    @Override
    public void dispose() {
        try {
            updateTimer.stop();
            CESBubbleSupport.getInstance().remove(job);
        } finally {
            super.dispose();
        }
    }

    @Override
    public void hideBubble(final int timeout) {
        new EDTRunner() {

            @Override
            protected void runInEDT() {
                updateTimer.stop();
                CESBubble.super.hideBubble(timeout);
            }
        };
    }

    /** The given solver sends the captcha now: Show its status instead of the offer. */
    public void attach(final CESSolverJob<?> solverJob) {
        new EDTRunner() {
            @Override
            protected void runInEDT() {
                running.add(solverJob);
                getContentComponent().showSolver(solverJob);
            }
        };
    }

    /** The given solver is done with the captcha. */
    public void finished(final CESSolverJob<?> solverJob) {
        new EDTRunner() {
            @Override
            protected void runInEDT() {
                final boolean shown = getContentComponent().getShownSolver() == solverJob;
                running.remove(solverJob);
                if (!shown || isClosed()) {
                    return;
                } else if (!running.isEmpty()) {
                    getContentComponent().showSolver(running.get(running.size() - 1));
                } else if (!job.isSolved() && job.isAlive() && !job.getPendingExternalSolvers().isEmpty()) {
                    /* Offer the next one. */
                    getContentComponent().showSolver(null);
                } else {
                    hideBubble(5000);
                }
            }
        };
    }

    public void update() {
        new EDTRunner() {

            @Override
            protected void runInEDT() {
                getContentComponent().update();
            }
        };
    }
}
