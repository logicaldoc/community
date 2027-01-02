package com.logicaldoc.web;

import java.io.File;
import java.io.IOException;
import java.io.OutputStream;

import org.apache.commons.io.FileUtils;

import com.logicaldoc.util.io.FileUtil;

public final class UploadQuotaManager {

    private static final Object LOCK = new Object();

    private UploadQuotaManager() {
    }

    public static void execute(long maxStorage, UploadOperation operation) throws Exception {

        synchronized (LOCK) {
            File root = new File(FileUtil.tempDir(), "upload");

            if (!root.isDirectory() && !root.mkdirs())
                throw new IOException("Cannot create upload directory");

            if (maxStorage <= 0)
                throw new IllegalArgumentException("Invalid upload storage quota");

            long used = FileUtils.sizeOfDirectory(root);

            if (used > maxStorage)
                throw new UploadQuotaExceededException();

            Quota quota = new Quota(maxStorage - used);
            operation.execute(quota);
        }
    }

    public static void withUploadLock(Runnable operation) {
        synchronized (LOCK) {
            operation.run();
        }
    }

    @FunctionalInterface
    public interface UploadOperation {
        void execute(Quota quota) throws Exception;
    }

    public static final class Quota {
        private long remaining;
        
        private Quota(long remaining) {
            this.remaining = remaining;
        }

        public void copy(java.io.InputStream input, OutputStream output) throws IOException {

            byte[] buffer = new byte[8192];
            int read;

            while ((read = input.read(buffer)) != -1) {
                if (read > remaining)
                    throw new UploadQuotaExceededException();
                output.write(buffer, 0, read);
                remaining -= read;
            }
        }

        public long getRemaining() {
            return remaining;
        }
    }

    public static class UploadQuotaExceededException extends IOException {

        private static final long serialVersionUID = 1L;

        public UploadQuotaExceededException() {
            super("Temporary upload storage quota exceeded");
        }
    }
}