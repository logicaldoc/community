package com.logicaldoc.core.document.lock;

import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Timestamp;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.TimeUnit;

import javax.sql.DataSource;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Qualifier;

import com.logicaldoc.core.document.lock.LocalDocumentLockManager.ThrowingRunnable;

import jakarta.annotation.PostConstruct;
import jakarta.annotation.PreDestroy;

/**
 * Provides distributed, reentrant locking for documents across multiple
 * application threads and cluster nodes.
 *
 * <p>
 * Locks are coordinated through a shared database using a dedicated lock table,
 * without relying on database-specific locking mechanisms. Each document is
 * identified by its ID and can be locked independently, allowing concurrent
 * operations on different documents while serialising operations targeting the
 * same document.
 * </p>
 *
 * <p>
 * Locks are implemented as renewable leases with automatic expiration. Active
 * leases are periodically renewed by a background scheduler, while abandoned
 * locks eventually expire, allowing other nodes to acquire them. Database
 * operations use short-lived transactions, avoiding long-running transactions
 * during document processing.
 *
 * <p>
 * The implementation supports reentrant locking within the same thread,
 * allowing nested operations on the same document without deadlocking. Lock
 * ownership is tracked using unique owner identifiers and monotonically
 * increasing fencing tokens.
 *
 * <p>
 * Lock acquisition supports configurable timeouts and retries. Locks are
 * automatically released when the protected operation completes, including when
 * an exception occurs.
 *
 * <p>
 * <strong>Note:</strong> Lease-based locking does not guarantee strict mutual
 * exclusion if an operation continues executing after losing its lease.
 * Applications requiring stronger consistency must enforce fencing tokens at
 * the document storage or modification layer.
 * <p>
 *
 * This class is thread-safe and intended to be used as a singleton shared by
 * all document-processing components within an application node.
 *
 * @see java.util.concurrent.locks.ReentrantLock
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public class DistributedDocumentLockManager extends AbstractDocumentLockManager {

    private static final Logger log = LoggerFactory.getLogger(DistributedDocumentLockManager.class);

    /**
     * The duration, in milliseconds, for which a document lock remains valid
     * without renewal
     */
    private long lease = 120_000L;

    /**
     * The interval between automatic renewals of an acquired document lock
     */
    private long renew = 20_000L;

    /**
     * The interval, in milliseconds, between consecutive attempts to acquire a
     * lock
     */
    private long retry = 250L;

    @Autowired
    @Qualifier("dataSource")
    private DataSource dataSource;

    private final ScheduledExecutorService scheduler = Executors.newScheduledThreadPool(4, task -> {
        Thread thread = new Thread(task, "document-lock-renewal");
        thread.setDaemon(true);
        return thread;
    });

    private final ThreadLocal<Map<Long, HeldLock>> heldLocks = ThreadLocal.withInitial(HashMap::new);

    @PostConstruct
    @Override
    public void init() {
        super.init();
        lease = getLong("lease", 120_000L);
        renew = getLong("renew", 20_000L);
        retry = getLong("retry", 250L);
    }

    /**
     * A lock held by a thread
     * 
     * @author Marco Meschieri - LogicalDOC
     * @since 9.3.2
     */
    private static class HeldLock {
        // Identifier of the document
        final long docId;

        // Identifier of the thread holding the lock
        final String owner;

        // A counter that increases each time a new owner acquires the lock
        final long fence;

        // indicates whether the current thread has lost ownership of the
        // distributed lock
        volatile boolean lost;

        // the scheduled background task responsible for periodically extending
        // the lock's expiration time
        ScheduledFuture<?> renewal;

        HeldLock(long docId, String owner, long fence) {
            this.docId = docId;
            this.owner = owner;
            this.fence = fence;
        }
    }

    /**
     * Executes a task while holding an exclusive distributed lock on the
     * specified document.
     *
     * <p>
     * If the document is already locked by another thread or cluster node, the
     * calling thread waits until the lock becomes available or the configured
     * acquisition timeout is reached. Operations targeting different documents
     * can execute concurrently.
     * </p>
     *
     * <p>
     * The lock is reentrant within the same Java thread, allowing nested calls
     * for the same document without acquiring another database lock.
     * </p>
     *
     * <p>
     * While the task executes, the lock lease is periodically renewed to
     * prevent expiration during long-running operations. The lock is
     * automatically released when the task completes, even if an exception
     * occurs.
     * </p>
     *
     * <p>
     * If lock ownership is lost or the lease expires, a LockException is thrown
     * when the loss is detected. The running task is not automatically
     * interrupted or cancelled.
     * </p>
     *
     * <p>
     * <strong>Note:</strong> Lease-based locking cannot guarantee strict mutual
     * exclusion if a task continues executing after losing its lease. Stronger
     * consistency requires fencing enforcement at the document modification or
     * storage layer.
     * </p>
     *
     * @param <E> the type of checked exception thrown by the task
     * @param docId the identifier of the document to lock
     * @param task the operation to execute while holding the document lock
     *
     * @throws E if the task throws an exception
     * @throws LockException if the lock cannot be acquired within the
     *         configured timeout, the waiting thread is interrupted, or lock
     *         ownership is lost
     */
    @Override
    protected <E extends Exception> void executeInternal(long docId, ThrowingRunnable<E> task) throws E, LockException {
        Objects.requireNonNull(task);

        Map<Long, HeldLock> localLocks = heldLocks.get();

        // Reentrant acquisition by the same Java thread
        HeldLock existing = localLocks.get(docId);

        if (existing != null) {
            assertValid(existing);
            task.run();
            assertValid(existing);
            return;
        }

        HeldLock lock = acquire(docId);
        localLocks.put(docId, lock);

        try {
            startRenewal(lock);

            task.run();

            // Detect ownership loss before reporting success
            assertValid(lock);
        } finally {
            if (lock.renewal != null)
                lock.renewal.cancel(false);

            localLocks.remove(docId);

            if (localLocks.isEmpty())
                heldLocks.remove();

            release(lock);
        }
    }

    private HeldLock acquire(long docId) throws LockException {
        String owner = UUID.randomUUID().toString();

        long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(wait);

        while (true) {
            try {
                long fence = tryAcquire(docId, owner);

                if (fence >= 0)
                    return new HeldLock(docId, owner, fence);
            } catch (SQLException e) {
                throw new LockException("Unable to acquire document lock %d".formatted(docId), e);
            }

            if (System.nanoTime() >= deadline)
                throw new LockException("Timeout acquiring document lock %d".formatted(docId));

            try {
                Thread.sleep(retry);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                throw new LockException("Interrupted while waiting for document lock %d".formatted(docId), e);
            }
        }
    }

    private long tryAcquire(long docId, String owner) throws SQLException {
        try (Connection connection = openConnection()) {
            long now = databaseTime(connection);
            long expires = now + lease;

            // First try taking over an expired or released lock
            try (PreparedStatement stmt = connection.prepareStatement("""
                                                                      UPDATE ld_document_lock
                                                                      SET ld_owner = ?,
                                                                          ld_expires = ?,
                                                                          ld_fence = ld_fence + 1
                                                                      WHERE ld_docid = ?
                                                                        AND ld_expires <= ?
                                                                      """)) {

                stmt.setString(1, owner);
                stmt.setLong(2, expires);
                stmt.setLong(3, docId);
                stmt.setLong(4, now);

                if (stmt.executeUpdate() == 1)
                    return readFence(connection, docId, owner);
            }

            // No expired row was updated. Try creating it.
            try (PreparedStatement stmt = connection.prepareStatement("""
                                                                      INSERT INTO ld_document_lock
                                                                          (ld_docid, ld_owner, ld_expires, ld_fence)
                                                                      VALUES (?, ?, ?, 1)
                                                                      """)) {

                stmt.setLong(1, docId);
                stmt.setString(2, owner);
                stmt.setLong(3, expires);
                stmt.executeUpdate();
                return 1L;
            } catch (SQLException e) {

                // Another node may have inserted this document lock.
                // SQLState class 23 indicates an integrity violation.
                if (e.getSQLState() != null && e.getSQLState().startsWith("23"))
                    return -1L;

                throw e;
            }
        }
    }

    private long readFence(Connection connection, long docId, String owner) throws SQLException {
        try (PreparedStatement stmt = connection.prepareStatement("""
                                                                  SELECT ld_fence
                                                                  FROM ld_document_lock
                                                                  WHERE ld_docid = ?
                                                                    AND ld_owner = ?
                                                                  """)) {

            stmt.setLong(1, docId);
            stmt.setString(2, owner);
            try (ResultSet rs = stmt.executeQuery()) {
                if (!rs.next())
                    throw new SQLException("Document lock ownership changed during acquisition");

                return rs.getLong(1);
            }
        }
    }

    private void startRenewal(HeldLock lock) {
        lock.renewal = scheduler.scheduleWithFixedDelay(() -> renew(lock), renew, renew, TimeUnit.MILLISECONDS);
    }

    private void renew(HeldLock lock) {
        if (lock.lost)
            return;

        try (Connection connection = openConnection();
                PreparedStatement stmt = connection.prepareStatement("""
                                                                     UPDATE ld_document_lock
                                                                     SET ld_expires = ?
                                                                     WHERE ld_docid = ?
                                                                       AND ld_owner = ?
                                                                       AND ld_fence = ?
                                                                       AND ld_expires > ?
                                                                     """)) {

            long now = databaseTime(connection);
            stmt.setLong(1, now + lease);
            stmt.setLong(2, lock.docId);
            stmt.setString(3, lock.owner);
            stmt.setLong(4, lock.fence);
            stmt.setLong(5, now);

            if (stmt.executeUpdate() != 1) {
                lock.lost = true;
                log.warn("Lost document lock %s".formatted(lock.docId));
            }
        } catch (Exception e) {
            // Fail closed: an uncertain renewal must not be
            // considered proof that ownership remains valid.
            lock.lost = true;
            log.error("Unable to renew document lock %d".formatted(lock.docId), e);
        }
    }

    private void assertValid(HeldLock lock) throws LockException {
        if (lock.lost)
            throw new LockException("Document lock has been lost: %d".formatted(lock.docId));

        try (Connection connection = openConnection();
                PreparedStatement stmt = connection.prepareStatement("""
                                                                     SELECT ld_expires
                                                                     FROM ld_document_lock
                                                                     WHERE ld_docid = ?
                                                                       AND ld_owner = ?
                                                                       AND ld_fence = ?
                                                                     """)) {

            stmt.setLong(1, lock.docId);
            stmt.setString(2, lock.owner);
            stmt.setLong(3, lock.fence);
            long now = databaseTime(connection);

            try (ResultSet rs = stmt.executeQuery()) {
                if (!rs.next() || rs.getLong(1) <= now) {
                    lock.lost = true;
                    throw new LockException("Document lock has expired: %d".formatted(lock.docId));
                }
            }
        } catch (SQLException e) {
            lock.lost = true;
            throw new LockException("Unable to verify document lock %d".formatted(lock.docId), e);
        }

        if (lock.lost)
            throw new LockException("Document lock has been lost: %d".formatted(lock.docId));
    }

    private void release(HeldLock lock) {
        try (Connection connection = openConnection();
                PreparedStatement stmt = connection.prepareStatement("""
                                                                     UPDATE ld_document_lock
                                                                     SET ld_owner = '',
                                                                         ld_expires = 0
                                                                     WHERE ld_docid = ?
                                                                       AND ld_owner = ?
                                                                       AND ld_fence = ?
                                                                     """)) {

            stmt.setLong(1, lock.docId);
            stmt.setString(2, lock.owner);
            stmt.setLong(3, lock.fence);

            stmt.executeUpdate();
        } catch (SQLException e) {

            // Preserve any exception thrown by the protected task.
            // The lease will eventually expire.
            log.error("Unable to release document lock %d".formatted(lock.docId), e);
        }
    }

    private Connection openConnection() throws SQLException {
        Connection connection = dataSource.getConnection();

        try {
            // Must be a dedicated, non-transaction-enlisted data source.
            connection.setAutoCommit(true);
            return connection;
        } catch (SQLException e) {
            closeConnectionOnError(connection, e);
            throw e;
        }
    }

    private void closeConnectionOnError(Connection connection, SQLException e) {
        try {
            connection.close();
        } catch (SQLException closeException) {
            e.addSuppressed(closeException);
        }
    }

    private long databaseTime(Connection connection) throws SQLException {
        try (PreparedStatement stmt = connection.prepareStatement("SELECT CURRENT_TIMESTAMP");
                ResultSet rs = stmt.executeQuery()) {
            if (!rs.next())
                throw new SQLException("Unable to retrieve database time");

            Timestamp timestamp = rs.getTimestamp(1);

            if (timestamp == null)
                throw new SQLException("Database returned null timestamp");

            return timestamp.getTime();
        }
    }

    @PreDestroy
    @Override
    public void close() {
        scheduler.shutdownNow();
    }
}