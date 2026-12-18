package org.jdownloader.captcha.v2;

/**
 * The things that are counted about captchas, see {@link CaptchaCounters}. The same counters are used for a download link (how its captcha
 * requests ended, see {@link CaptchaAttemptStats}) and for a solver (what happened to the challenges it worked on, see
 * {@link CaptchaSolverStatistics}).
 */
public enum CaptchaCounter {
    /** Link: a captcha was requested for it. Solver: a challenge was sent to it, i.e. it actually started working on it. */
    REQUESTED,
    /** An answer was delivered (no matter if it was accepted or used). */
    ANSWERED,
    /** An answer which turned out to be correct (the captcha was accepted by the website). */
    CORRECT,
    /** An answer which turned out to be incorrect (rejected by the validation or by the website). */
    INCORRECT,
    /** Link only: The request was skipped (by the user, the black list, the silent mode, ...), except timeouts and refreshes. */
    SKIPPED,
    /** The request ran into a timeout. */
    TIMEOUT,
    /** Link only: The request was refreshed (a new captcha was requested). */
    REFRESH,
    /** The request was aborted before it was answered (e.g. downloads stopped, solved by another solver, skipped by the user). */
    ABORTED,
    /** Solver only: The solver failed (error of the solver or its service, unsolvable captcha, account problem). */
    FAILED
}
