package jd.plugins.download.raf;

import java.io.File;
import java.io.IOException;
import java.io.RandomAccessFile;
import java.util.WeakHashMap;
import java.util.concurrent.CopyOnWriteArrayList;

import org.appwork.utils.Application;
import org.appwork.utils.IO;

import jd.plugins.download.SparseFile;

public class BytesMappedFile implements FileBytesCacheFlusher {
    public static interface BytesMappedFileCallback {
        public void onFlush(BytesMappedFile bytesMappedFile, IOException ioException);
    }

    protected final File                                          file;
    protected final FileBytesMap                                  bytesMap;
    protected volatile RandomAccessFile                           raf         = null;
    protected final CopyOnWriteArrayList<BytesMappedFileCallback> callBacks   = new CopyOnWriteArrayList<BytesMappedFileCallback>();
    protected final WeakHashMap<Thread, Object>                   locks       = new WeakHashMap<Thread, Object>();
    protected volatile IOException                                ioException = null;
    protected volatile boolean                                    flushFlag   = false;
    private final boolean                                         trySparse;

    public BytesMappedFile(File file) {
        this(file, new FileBytesMap(), true);
    }

    public BytesMappedFile(File file, boolean trySparse) {
        this(file, new FileBytesMap(), trySparse);
    }

    public BytesMappedFile(File file, FileBytesMap fileBytesMap, boolean trySparse) {
        this.file = file;
        bytesMap = fileBytesMap;
        this.trySparse = trySparse;
        final long fileSize = file.length();
        final long finalFileSize = fileBytesMap.getFinalSize();
        final long markedBytes = fileBytesMap.getMarkedBytes();
        if (fileSize < markedBytes || (finalFileSize >= 0 && fileSize > finalFileSize)) {
            //
            throw new IllegalStateException("File:" + file + "|Length:" + file.length() + "|FileBytesMap:" + fileBytesMap);
        }
    }

    public synchronized boolean lock() {
        return locks.put(Thread.currentThread(), this) == null;
    }

    public synchronized boolean unlock() {
        return locks.remove(Thread.currentThread()) != null;
    }

    public synchronized boolean open(BytesMappedFileCallback callback) throws IOException {
        if (raf == null) {
            try {
                if (trySparse && Application.getJavaVersion() >= Application.JAVA17) {
                    SparseFile.createSparseFile(file);
                }
            } catch (IOException e) {
            }
            raf = IO.open(file, "rw");
            callBacks.add(callback);
            return true;
        } else {
            callBacks.add(callback);
            return false;
        }
    }

    public synchronized boolean isOpen() {
        return raf != null && callBacks.size() > 0;
    }

    public synchronized boolean isLocked() {
        return locks.size() > 0;
    }

    public File getFile() {
        return file;
    }

    public FileBytesMap getFileBytesMap() {
        return bytesMap;
    }

    public synchronized boolean close(BytesMappedFileCallback callback) throws IOException {
        if (!callBacks.remove(callback) || callBacks.size() > 0) {
            return false;
        }
        try {
            final RandomAccessFile raf = this.raf;
            if (raf != null) {
                try {
                    raf.getChannel().force(true);
                } finally {
                    raf.close();
                }
            }
            return true;
        } finally {
            ioException = null;
            raf = null;
        }
    }

    @Override
    public synchronized void flushed() {
        final RandomAccessFile raf = this.raf;
        if (raf == null || !flushFlag) {
            return;
        }
        try {
            if (ioException == null) {
                raf.getChannel().force(true);
                onFlushed();
            }
        } catch (IOException e) {
            if (this.ioException == null) {
                this.ioException = e;
            }
        } finally {
            flushFlag = false;
            for (BytesMappedFileCallback callback : callBacks) {
                if (callback != null) {
                    callback.onFlush(this, this.ioException);
                }
            }
        }
    }

    public synchronized boolean reset() throws IOException {
        final RandomAccessFile raf = this.raf;
        if (raf == null) {
            return false;
        }
        final IOException ioException = this.ioException;
        if (ioException != null) {
            throw ioException;
        }
        /* truncate first: if this fails, the map still matches the file */
        try {
            raf.setLength(0);
        } catch (IOException e) {
            throw this.ioException = e;
        }
        bytesMap.reset();
        return true;
    }

    protected void onFlushed() throws IOException {
    }

    @Override
    public synchronized void flush(byte[] writeCache, int writeCachePosition, int length, long fileWritePosition) {
        final RandomAccessFile raf = this.raf;
        if (raf == null || ioException != null) {
            return;
        }
        try {
            final long skippable = bytesMap.skippable(fileWritePosition, length);
            if (skippable >= length) {
                return;
            }
            final int cachePosition = writeCachePosition + (int) skippable;
            final int writeLength = length - (int) skippable;
            final long filePosition = fileWritePosition + skippable;
            raf.seek(filePosition);
            raf.write(writeCache, cachePosition, writeLength);
            bytesMap.mark(filePosition, writeLength);
            flushFlag = true;
        } catch (IOException e) {
            ioException = e;
            /* flushed() only informs the callbacks if flushFlag is set, also needed if the first write already fails */
            flushFlag = true;
        }
    }
}
