package com.logicaldoc.web;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.time.Instant;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;

import org.apache.commons.io.FileUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.logicaldoc.util.io.FileUtil;

/**
 * Takes care of cleaning the upload folder in order to prevent disk exhaustion
 * due to high number of abandoned uploaded files
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public class UploadCleanupService {

    private static final Logger log = LoggerFactory.getLogger(UploadCleanupService.class);

    private static final long EXPIRATION_MINUTES = 60;

    private static final long CLEANUP_INTERVAL_MINUTES = 10;

    private ScheduledExecutorService scheduler;

    public synchronized void start() {
        if (scheduler != null)
            return;

        scheduler = Executors.newSingleThreadScheduledExecutor(r -> {
            Thread thread = new Thread(r, "upload-cleanup");
            thread.setDaemon(true);
            return thread;
        });

        scheduler.scheduleWithFixedDelay(this::cleanupSafely, CLEANUP_INTERVAL_MINUTES, CLEANUP_INTERVAL_MINUTES,
                TimeUnit.MINUTES);

        log.info("Upload cleanup service started");
    }

    public synchronized void stop() {
        if (scheduler != null) {
            scheduler.shutdownNow();
            scheduler = null;
        }
    }

    private void cleanupSafely() {
        try {
            cleanup();
        } catch (Exception e) {
            log.error("Error during upload cleanup", e);
        }
    }

    public void cleanup() {
        UploadQuotaManager.withUploadLock(this::cleanupExpiredDirectories);
    }

    private void cleanupExpiredDirectories() {
        File root = new File(FileUtil.tempDir(), "upload");
        if (!root.isDirectory())
            return;

        File[] directories = root.listFiles(File::isDirectory);

        if (directories == null)
            return;

        Instant expiration = Instant.now().minus(Duration.ofMinutes(EXPIRATION_MINUTES));
        for (File directory : directories) {

            try {
                Path path = directory.toPath();

                if (Files.isSymbolicLink(path))
                    continue;

                Instant lastModified = getLastModified(directory);

                if (lastModified.isBefore(expiration)) {
                    log.info("Removing expired upload directory {}", directory.getAbsolutePath());
                    FileUtils.deleteDirectory(directory);
                }

            } catch (IOException | SecurityException e) {
                log.warn("Unable to cleanup upload directory {}", directory.getAbsolutePath(), e);
            }
        }
    }

    private Instant getLastModified(File directory) {
        long lastModified = directory.lastModified();
        File[] files = directory.listFiles();
        if (files != null) {
            for (File file : files) {
                lastModified = Math.max(lastModified, file.lastModified());
            }
        }
        return Instant.ofEpochMilli(lastModified);
    }
}