package org.jdownloader.captcha.v2;

import java.util.EnumMap;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

import jd.plugins.CaptchaType.CAPTCHA_TYPE;
import jd.plugins.DownloadLink;

import org.jdownloader.captcha.v2.solverjob.SolverJob;
import org.jdownloader.captcha.v2.solverjob.SolverJob.SolverOutcome;

/**
 * Statistics of the solvers for the current session (only in the RAM, nothing is stored): For every solver and captcha type it counts how
 * many challenges were sent to the solver (it started working on them), how they ended (answered, timeout, aborted, failed), whether the
 * answers turned out to be correct or incorrect, and how long the solver needed to deliver its answers. A solver counts a challenge only
 * once it was actually started: Solvers that were only listed for a challenge but never used are not counted. The counting itself is done
 * by {@link CaptchaCounters} and {@link CaptchaSolveTimes}.
 */
public class CaptchaSolverStatistics {
    private static final CaptchaSolverStatistics INSTANCE = new CaptchaSolverStatistics();

    public static CaptchaSolverStatistics getInstance() {
        return INSTANCE;
    }

    /** Everything that is counted for one solver and one captcha type (or for several of them added up). */
    public static final class Bucket {
        private final CaptchaCounters  counters   = new CaptchaCounters();
        private final CaptchaSolveTimes solveTimes = new CaptchaSolveTimes();

        public CaptchaCounters getCounters() {
            return counters;
        }

        /** How long the solver needed from its start to its answer, see {@link CaptchaSolverStatistics#onSolveTime}. */
        public CaptchaSolveTimes getSolveTimes() {
            return solveTimes;
        }

        private void add(final Bucket other) {
            counters.add(other.counters);
            solveTimes.add(other.solveTimes);
        }
    }

    /** Solver id (see {@link SolverService#getID()}) -> captcha type -> statistics. */
    private final ConcurrentHashMap<String, ConcurrentHashMap<CAPTCHA_TYPE, Bucket>> solvers = new ConcurrentHashMap<String, ConcurrentHashMap<CAPTCHA_TYPE, Bucket>>();

    private CaptchaSolverStatistics() {
    }

    private Bucket getBucket(final ChallengeSolver<?> solver, final CAPTCHA_TYPE type) {
        final String id = solver.getService().getID();
        ConcurrentHashMap<CAPTCHA_TYPE, Bucket> byType = solvers.get(id);
        if (byType == null) {
            final ConcurrentHashMap<CAPTCHA_TYPE, Bucket> created = new ConcurrentHashMap<CAPTCHA_TYPE, Bucket>();
            byType = solvers.putIfAbsent(id, created);
            if (byType == null) {
                byType = created;
            }
        }
        Bucket bucket = byType.get(type);
        if (bucket == null) {
            final Bucket created = new Bucket();
            bucket = byType.putIfAbsent(type, created);
            if (bucket == null) {
                bucket = created;
            }
        }
        return bucket;
    }

    /**
     * The solver started working on the job (it passed its wait times and got its captcha slot). Also remembers the solver for the link
     * of the challenge.
     */
    public void onSolverStarted(final SolverJob<?> job, final ChallengeSolver<?> solver) {
        final CAPTCHA_TYPE type = job.getCaptchaType();
        if (type == null) {
            return;
        }
        getBucket(solver, type).counters.increment(CaptchaCounter.REQUESTED);
        final DownloadLink link = job.getChallenge().getDownloadLink();
        if (link != null) {
            CaptchaAttemptStats.getOrCreate(link).setLastSolverName(solver.getService().getName());
        }
    }

    /** The solver delivered an answer (accepted or not). */
    public void onSolverAnswered(final SolverJob<?> job, final ChallengeSolver<?> solver) {
        final CAPTCHA_TYPE type = job.getCaptchaType();
        if (type != null) {
            getBucket(solver, type).counters.increment(CaptchaCounter.ANSWERED);
        }
    }

    /**
     * The solver delivered an answer which was not rejected by the validation: Counts how long it needed from the moment it started
     * working on the challenge (not from the start of the job, so the time other solvers were given first does not count) until the
     * answer. Skips, timeouts, aborts and failures are not counted here. It does not matter whether the answer was correct: The time is
     * counted for every answer, also for the ones that came too late to be used.
     *
     * @param millis
     *            the time in ms, a negative value (solver never started) is ignored
     */
    public void onSolveTime(final SolverJob<?> job, final ChallengeSolver<?> solver, final long millis) {
        final CAPTCHA_TYPE type = job.getCaptchaType();
        if (type != null && millis >= 0) {
            getBucket(solver, type).solveTimes.add(millis);
        }
    }

    /**
     * The solver is done and did not deliver an answer: Counts how it ended. Only call this for solvers that were started.
     *
     * @param outcome
     *            what was recorded for the solver in the job, null if nothing was recorded
     * @param timedOut
     *            true if the solver or the job ran into a timeout
     */
    public void onSolverEndedWithoutAnswer(final SolverJob<?> job, final ChallengeSolver<?> solver, final SolverOutcome outcome, final boolean timedOut) {
        final CAPTCHA_TYPE type = job.getCaptchaType();
        if (type == null) {
            return;
        }
        final CaptchaCounters counters = getBucket(solver, type).counters;
        if (outcome == null) {
            counters.increment(timedOut ? CaptchaCounter.TIMEOUT : CaptchaCounter.ABORTED);
            return;
        }
        switch (outcome) {
        case TIMED_OUT:
            counters.increment(CaptchaCounter.TIMEOUT);
            break;
        case ABORTED:
        case ABORTED_USER_CHOSE_OTHER_SOLVER:
        case SILENT_MODE:
            counters.increment(CaptchaCounter.ABORTED);
            break;
        case UNSOLVABLE:
        case SOLVER_ERROR_ACCOUNT:
        case SOLVER_ERROR:
            counters.increment(CaptchaCounter.FAILED);
            break;
        case ANSWERED:
        case ANSWER_REJECTED:
        case NOT_STARTED:
        default:
            /* Answers are counted when they arrive, a solver which was not started is not counted at all. */
            break;
        }
    }

    /** The answer of the solver was validated (accepted by the website, or rejected). Unused answers are not counted. */
    public void onValidated(final ChallengeSolver<?> solver, final Challenge<?> challenge, final ValidationResult validation) {
        final CAPTCHA_TYPE type = CAPTCHA_TYPE.getCaptchaTypeForChallenge(challenge);
        if (type == null) {
            return;
        }
        switch (validation) {
        case VALID:
            getBucket(solver, type).counters.increment(CaptchaCounter.CORRECT);
            break;
        case UNUSED:
            break;
        default:
            /* All other results are reasons why the answer was incorrect. */
            getBucket(solver, type).counters.increment(CaptchaCounter.INCORRECT);
            break;
        }
    }

    /** The statistics of the solver per captcha type (the buckets stay live), empty if the solver was never used. */
    public Map<CAPTCHA_TYPE, Bucket> getBucketsByType(final String solverId) {
        final Map<CAPTCHA_TYPE, Bucket> ret = new EnumMap<CAPTCHA_TYPE, Bucket>(CAPTCHA_TYPE.class);
        final ConcurrentHashMap<CAPTCHA_TYPE, Bucket> byType = solvers.get(solverId);
        if (byType != null) {
            ret.putAll(byType);
        }
        return ret;
    }

    /** The statistics of the solver over all captcha types (a new object, not live). */
    public Bucket getTotal(final String solverId) {
        return getTotal(solverId, null);
    }

    /**
     * The statistics of the solver added up over the given captcha types (a new object, not live).
     *
     * @param types
     *            the captcha types, null = all of them
     */
    public Bucket getTotal(final String solverId, final Set<CAPTCHA_TYPE> types) {
        final Bucket total = new Bucket();
        for (final Map.Entry<CAPTCHA_TYPE, Bucket> entry : getBucketsByType(solverId).entrySet()) {
            if (types == null || types.contains(entry.getKey())) {
                total.add(entry.getValue());
            }
        }
        return total;
    }

    /** True if the solver was used for at least one challenge in this session. */
    public boolean hasStatistics(final String solverId) {
        return getTotal(solverId).counters.get(CaptchaCounter.REQUESTED) > 0;
    }
}
