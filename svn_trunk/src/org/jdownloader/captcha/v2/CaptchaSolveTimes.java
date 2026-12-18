package org.jdownloader.captcha.v2;

/**
 * Thread safe statistics of how long solvers needed to deliver an answer: number of answers, sum, shortest and longest time. The average is
 * calculated from the sum when it is needed. Used by {@link CaptchaSolverStatistics}.
 */
public class CaptchaSolveTimes {
    private long count     = 0;
    private long sumMillis = 0;
    private long minMillis = Long.MAX_VALUE;
    private long maxMillis = 0;

    /** Adds the time (in ms) a solver needed from its start to its answer. */
    public synchronized void add(final long millis) {
        count++;
        sumMillis += millis;
        minMillis = Math.min(minMillis, millis);
        maxMillis = Math.max(maxMillis, millis);
    }

    /** Adds the values of the other statistics to this one. */
    public void add(final CaptchaSolveTimes other) {
        final long otherCount;
        final long otherSum;
        final long otherMin;
        final long otherMax;
        synchronized (other) {
            otherCount = other.count;
            otherSum = other.sumMillis;
            otherMin = other.minMillis;
            otherMax = other.maxMillis;
        }
        if (otherCount == 0) {
            return;
        }
        synchronized (this) {
            count += otherCount;
            sumMillis += otherSum;
            minMillis = Math.min(minMillis, otherMin);
            maxMillis = Math.max(maxMillis, otherMax);
        }
    }

    /** The number of answers the times are based on. */
    public synchronized long getCount() {
        return count;
    }

    /** True if there is at least one time. */
    public synchronized boolean hasData() {
        return count > 0;
    }

    /** The average time in ms, -1 if there is no data. */
    public synchronized long getAverageMillis() {
        return count == 0 ? -1 : sumMillis / count;
    }

    /** The shortest time in ms, -1 if there is no data. */
    public synchronized long getMinMillis() {
        return count == 0 ? -1 : minMillis;
    }

    /** The longest time in ms, -1 if there is no data. */
    public synchronized long getMaxMillis() {
        return count == 0 ? -1 : maxMillis;
    }

    /** Formats a time in ms as seconds with one decimal place, e.g. "3.4 s". */
    public static String formatSeconds(final long millis) {
        return (Math.round(millis / 100d) / 10d) + " s";
    }
}
