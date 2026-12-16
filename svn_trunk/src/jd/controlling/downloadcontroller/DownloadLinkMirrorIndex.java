package jd.controlling.downloadcontroller;

import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;

import jd.plugins.DownloadLink;
import jd.plugins.PluginForHost;
import jd.plugins.download.HashInfo;

/**
 * Finds the links that can be a mirror of a given link without comparing it with every other link.
 *
 * The mirror detection of the {@link DownloadWatchDog} decides by the mirror ID (if both plugins provide one), the file name and, for
 * {@link org.jdownloader.settings.MirrorDetectionDecision#AUTO}, the hash. Two links can only be mirrors if they have the same mirror ID,
 * the same file name or the same hash. This index groups the links by exactly these three values once, so the links with the same value
 * are found with a lookup. The result is a superset of the real mirrors: the caller still decides with its own, unchanged check (size,
 * hash, detection mode, ...) which of them really are mirrors.
 *
 * It is a snapshot of the links and their values at the time it was created, meant for one selection round. Not thread-safe.
 */
final class DownloadLinkMirrorIndex {
    private static final class Entry {
        private final int          position;
        private final DownloadLink link;

        private Entry(final int position, final DownloadLink link) {
            this.position = position;
            this.link = link;
        }
    }

    private static final Comparator<Entry>      POSITION_ORDER = new Comparator<Entry>() {
                                                                   @Override
                                                                   public int compare(final Entry o1, final Entry o2) {
                                                                       return o1.position < o2.position ? -1 : (o1.position == o2.position ? 0 : 1);
                                                                   }
                                                               };
    private final HashMap<String, List<Entry>>  byMirrorID     = new HashMap<String, List<Entry>>();
    private final HashMap<String, List<Entry>>  byName         = new HashMap<String, List<Entry>>();
    private final HashMap<String, List<Entry>>  byHash         = new HashMap<String, List<Entry>>();
    private final boolean                       nameIgnoreCase;
    private final boolean                       useHash;

    /**
     * @param links
     *            the links to search in, in the order the results shall have
     * @param nameIgnoreCase
     *            true if file names are compared case insensitive (same rule as the mirror detection)
     * @param useHash
     *            true if links with the same hash can be mirrors even with different names (only the case for
     *            {@link org.jdownloader.settings.MirrorDetectionDecision#AUTO})
     */
    DownloadLinkMirrorIndex(final List<DownloadLink> links, final boolean nameIgnoreCase, final boolean useHash) {
        this.nameIgnoreCase = nameIgnoreCase;
        this.useHash = useHash;
        int position = 0;
        for (final DownloadLink link : links) {
            final Entry entry = new Entry(position++, link);
            final PluginForHost plugin = link.getDefaultPlugin();
            if (plugin == null) {
                /* Links without plugin are removed from the activation requests, they can never be a mirror candidate */
                continue;
            }
            final String mirrorID = plugin.getMirrorID(link);
            if (mirrorID != null) {
                add(byMirrorID, mirrorID, entry);
            }
            final String name = link.getView().getDisplayName();
            if (name != null) {
                add(byName, getNameKey(name), entry);
            }
            if (useHash) {
                final String hashKey = getHashKey(link);
                if (hashKey != null) {
                    add(byHash, hashKey, entry);
                }
            }
        }
    }

    private static void add(final HashMap<String, List<Entry>> map, final String key, final Entry entry) {
        List<Entry> list = map.get(key);
        if (list == null) {
            list = new ArrayList<Entry>();
            map.put(key, list);
        }
        list.add(entry);
    }

    /**
     * Same equality as {@link String#equalsIgnoreCase(String)} when ignoring the case: two names are equal exactly if their keys are
     * equal.
     */
    private String getNameKey(final String name) {
        if (!nameIgnoreCase) {
            return name;
        }
        final StringBuilder sb = new StringBuilder(name.length());
        for (int index = 0; index < name.length(); index++) {
            sb.append(Character.toLowerCase(Character.toUpperCase(name.charAt(index))));
        }
        return sb.toString();
    }

    /** Same equality as {@link HashInfo#equals(Object)}: same type and same hash */
    private static String getHashKey(final DownloadLink link) {
        final HashInfo hashInfo = link.getHashInfo();
        if (hashInfo == null) {
            return null;
        }
        return hashInfo.getType() + "|" + hashInfo.getHash();
    }

    /**
     * Returns the links that have the same mirror ID, the same file name or (if enabled) the same hash as the given link, in the order of
     * the list this index was created from. The link itself is not part of the result. These are only the possible mirrors, the caller has
     * to check whether they really are mirrors.
     */
    List<DownloadLink> getPossibleMirrors(final DownloadLink link) {
        final PluginForHost plugin = link.getDefaultPlugin();
        if (plugin == null) {
            return Collections.emptyList();
        }
        final List<List<Entry>> buckets = new ArrayList<List<Entry>>(3);
        final String mirrorID = plugin.getMirrorID(link);
        if (mirrorID != null) {
            addBucket(buckets, byMirrorID.get(mirrorID));
        }
        final String name = link.getView().getDisplayName();
        if (name != null) {
            addBucket(buckets, byName.get(getNameKey(name)));
        }
        if (useHash) {
            final String hashKey = getHashKey(link);
            if (hashKey != null) {
                addBucket(buckets, byHash.get(hashKey));
            }
        }
        if (buckets.size() == 0) {
            return Collections.emptyList();
        }
        final List<Entry> entries;
        if (buckets.size() == 1) {
            /* already in the order of the list */
            entries = buckets.get(0);
        } else {
            /* a link can be in several buckets, so merge them in list order without duplicates */
            entries = new ArrayList<Entry>();
            for (final List<Entry> bucket : buckets) {
                entries.addAll(bucket);
            }
            Collections.sort(entries, POSITION_ORDER);
        }
        final List<DownloadLink> ret = new ArrayList<DownloadLink>();
        Entry previous = null;
        for (final Entry entry : entries) {
            if (previous != null && previous.position == entry.position) {
                continue;
            }
            previous = entry;
            if (entry.link != link) {
                ret.add(entry.link);
            }
        }
        return ret;
    }

    private static void addBucket(final List<List<Entry>> buckets, final List<Entry> bucket) {
        if (bucket != null) {
            buckets.add(bucket);
        }
    }
}
