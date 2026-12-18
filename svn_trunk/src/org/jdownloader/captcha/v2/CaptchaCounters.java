package org.jdownloader.captcha.v2;

import java.util.concurrent.atomic.AtomicIntegerArray;

/**
 * A thread safe set of {@link CaptchaCounter}s (all start at 0). Used by the statistics of download links and of solvers, so the counting
 * itself exists only once.
 */
public class CaptchaCounters {
    private final AtomicIntegerArray values = new AtomicIntegerArray(CaptchaCounter.values().length);

    public int increment(final CaptchaCounter counter) {
        return values.incrementAndGet(counter.ordinal());
    }

    public int get(final CaptchaCounter counter) {
        return values.get(counter.ordinal());
    }

    /** Adds the values of the other counters to this one. */
    public void add(final CaptchaCounters other) {
        for (final CaptchaCounter counter : CaptchaCounter.values()) {
            values.addAndGet(counter.ordinal(), other.get(counter));
        }
    }

    /** Sets all counters back to 0. */
    public void reset() {
        for (final CaptchaCounter counter : CaptchaCounter.values()) {
            values.set(counter.ordinal(), 0);
        }
    }

    /** True if nothing was counted. */
    public boolean isEmpty() {
        for (final CaptchaCounter counter : CaptchaCounter.values()) {
            if (values.get(counter.ordinal()) != 0) {
                return false;
            }
        }
        return true;
    }
}
