package org.jdownloader.utils;

import java.io.File;
import java.util.HashMap;
import java.util.HashSet;

/**
 * Small helper that caches file-system existence lookups to keep the number of {@link File#exists()} calls to a minimum. It also
 * covers the case where the same path is checked more than once (e.g. the same file referenced by two different sources).
 *
 * Two caches are combined:
 * <ul>
 * <li>a per-file cache (absolute path -> existence), and</li>
 * <li>a per-directory cache (parent path -> "may contain existing files").</li>
 * </ul>
 * A single {@code dir.list()} call determines both existence and emptiness of a directory: {@code null} means the directory does
 * not exist, an empty array means it is empty. In both cases none of the files inside can exist, so the per-file
 * {@link File#exists()} call is skipped entirely. This is correct on all platforms (no case-sensitivity assumptions): when the
 * directory is present and non-empty, the actual positive check is still delegated to {@link File#exists()}, which respects the
 * platform's case semantics.
 *
 * Not thread-safe: an instance is intended to be used from a single thread (e.g. one scan run).
 */
public class FileIoCache {
    /* Cache of absolute file path -> existence, to minimize File.exists calls for duplicate paths. */
    private final HashMap<String, Boolean> existsCache    = new HashMap<String, Boolean>();
    /*
     * Cache of parent directory path -> "may contain existing files". A single dir.list() call determines both existence and
     * emptiness of the directory: null means the directory does not exist, an empty array means it is empty. In both cases none of
     * the files inside can exist, so we can skip the per-file File.exists() call entirely. This is correct on all platforms (no
     * case-sensitivity assumptions).
     */
    private final HashMap<String, Boolean> dirUsableCache = new HashMap<String, Boolean>();
    /*
     * Cache of directory path -> number of entries still inside, or -1 if the directory is missing / gone. Taken from the same single
     * dir.list() call as dirUsableCache, then reduced by every deletion done through this cache. It answers "is this directory empty
     * now?" without touching the disk. Entries removed by someone else are not noticed (the count stays too high, the directory is then
     * simply not deleted). Entries added by someone else are not noticed either (the count is too low, a delete attempt then fails
     * harmlessly because the directory is not empty).
     */
    private final HashMap<String, Integer> dirEntryCountCache = new HashMap<String, Integer>();
    /* Directories for which File#delete() already failed once. They are not tried again. */
    private final HashSet<String>          dirDeleteFailed    = new HashSet<String>();

    public static enum DirectoryDeleteResult {
        /** The directory was empty and has been deleted now. */
        DELETED,
        /** The directory was empty, but File#delete() failed (e.g. missing permission). Only returned for the first failed attempt. */
        FAILED,
        /** Nothing was deleted: the directory is missing, not empty yet (according to the cache), or a previous attempt already failed. */
        NOT_DELETED
    }

    /**
     * Returns the number of entries of the given directory (single dir.list() call, then cached), or -1 if it is missing or not
     * readable.
     */
    private int getEntryCount(final File dir) {
        final String path = dir.getAbsolutePath();
        Integer count = dirEntryCountCache.get(path);
        if (count == null) {
            final String[] entries = dir.list();
            count = Integer.valueOf(entries == null ? -1 : entries.length);
            dirEntryCountCache.put(path, count);
        }
        return count.intValue();
    }

    private void decreaseEntryCount(final File dir) {
        if (dir == null) {
            return;
        }
        final String path = dir.getAbsolutePath();
        final Integer count = dirEntryCountCache.get(path);
        if (count != null && count.intValue() > 0) {
            dirEntryCountCache.put(path, Integer.valueOf(count.intValue() - 1));
        }
    }

    /**
     * Deletes the given directory if - according to the cache - it is empty now. The directory is listed once (shared with
     * {@link #exists(File)}), every deletion done through {@link #delete(File)} or reported by {@link #markDeleted(File)} reduces its
     * entry count, and only when the count reaches 0 one real {@link File#delete()} is done. It never deletes a non-empty directory
     * (File#delete() refuses that).
     */
    public DirectoryDeleteResult deleteEmptyDirectory(final File dir) {
        final String path = dir.getAbsolutePath();
        if (dirDeleteFailed.contains(path) || getEntryCount(dir) != 0) {
            /* missing, not empty yet, or already failed once */
            return DirectoryDeleteResult.NOT_DELETED;
        }
        if (dir.delete()) {
            dirEntryCountCache.put(path, Integer.valueOf(-1));
            existsCache.put(path, Boolean.FALSE);
            decreaseEntryCount(dir.getParentFile());
            return DirectoryDeleteResult.DELETED;
        }
        dirDeleteFailed.add(path);
        return DirectoryDeleteResult.FAILED;
    }

    /**
     * Tells the cache that the given file has been removed by other means (e.g. moved to the trash). Like {@link #delete(File)} it
     * remembers the file as non-existent and reduces the entry count of its directory.
     */
    public void markDeleted(final File file) {
        final Boolean before = existsCache.put(file.getAbsolutePath(), Boolean.FALSE);
        if (!Boolean.FALSE.equals(before)) {
            decreaseEntryCount(file.getParentFile());
        }
    }

    /**
     * Drops everything known about the given file and its directory, so the next lookup reads the disk again. Use it when the file may
     * have been created after the cache looked at its directory (e.g. a download that was still running).
     */
    public void forget(final File file) {
        existsCache.remove(file.getAbsolutePath());
        final File parent = file.getParentFile();
        if (parent != null) {
            final String parentPath = parent.getAbsolutePath();
            dirUsableCache.remove(parentPath);
            dirEntryCountCache.remove(parentPath);
            dirDeleteFailed.remove(parentPath);
        }
    }

    /**
     * Checks whether the given file exists, using both a per-file existence cache and a per-directory cache. When the parent
     * directory is missing or empty, the result is derived from the (cached) directory listing without an extra
     * {@link File#exists()} call.
     */
    public boolean exists(final File file) {
        final String path = file.getAbsolutePath();
        final Boolean cachedExists = existsCache.get(path);
        if (cachedExists != null) {
            return cachedExists.booleanValue();
        }
        final File parent = file.getParentFile();
        boolean exists;
        if (parent == null) {
            exists = file.exists();
        } else {
            final String parentPath = parent.getAbsolutePath();
            Boolean dirUsable = dirUsableCache.get(parentPath);
            if (dirUsable == null) {
                dirUsable = Boolean.valueOf(getEntryCount(parent) > 0);
                dirUsableCache.put(parentPath, dirUsable);
            }
            if (dirUsable.booleanValue()) {
                exists = file.exists();
            } else {
                /* Parent directory is missing or empty -> the file cannot exist. */
                exists = false;
            }
        }
        existsCache.put(path, Boolean.valueOf(exists));
        return exists;
    }

    /**
     * Deletes the given file. First consults the cache: if the file is known not to exist, nothing is deleted and false is
     * returned. Otherwise {@link File#delete()} is called and its result is returned unchanged - true only if the file was really
     * deleted, false otherwise. On a successful deletion the cache is updated so a later {@link #exists(File)} no longer reports
     * the file as present.
     */
    public boolean delete(final File file) {
        if (!exists(file)) {
            /* Cache says the file is not there -> nothing to delete. */
            return false;
        }
        final boolean deleted = file.delete();
        if (deleted) {
            /*
             * File is gone now: remember it as non-existent. The parent's dirUsableCache entry is intentionally left untouched - a
             * stale "usable" flag only means exists() falls back to a real File.exists() check, which stays correct.
             */
            markDeleted(file);
        }
        return deleted;
    }

    /**
     * Drops all cached results. Use this when the underlying file system may have changed and the next lookup must hit disk again.
     */
    public void clear() {
        existsCache.clear();
        dirUsableCache.clear();
        dirEntryCountCache.clear();
        dirDeleteFailed.clear();
    }
}
