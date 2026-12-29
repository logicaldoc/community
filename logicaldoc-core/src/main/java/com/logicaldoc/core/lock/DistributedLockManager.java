package com.logicaldoc.core.lock;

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

import jakarta.annotation.PostConstruct;
import jakarta.annotation.PreDestroy;

/**
 * Provides distributed, reentrant locking for objects across multiple
 * application threads and cluster nodes.
 *
 * <p>
 * Locks are coordinated through a shared database using a dedicated lock table,
 * without relying on database-specific locking mechanisms. Each object is
 * identified by its ID and can be locked independently, allowing concurrent
 * operations on different objects while serialising operations targeting the
 * same object.
 * </p>
 *
 * <p>
 * Locks are implemented as renewable leases with automatic expiration. Active
 * leases are periodically renewed by a background scheduler, while abandoned
 * locks eventually expire, allowing other nodes to acquire them. Database
 * operations use short-lived transactions, avoiding long-running transactions
 * during object processing.
 *
 * <p>
 * The implementation supports reentrant locking within the same thread,
 * allowing nested operations on the same object without deadlocking. Lock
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
 * the object storage or modification layer.
 * <p>
 *
 * This class is thread-safe and intended to be used as a singleton shared by
 * all object-processing components within an application node.
 *
 * @param <K> the type of the key that identifies each object
 *
 * @see java.util.concurrent.locks.ReentrantLock
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public class DistributedLockManager<K> extends AbstractLockManager<K> {

    private static final Logger log = LoggerFactory.getLogger(DistributedLockManager.class);

    /**
     * The duration, in milliseconds, for which a lock remains valid without
     * renewal
     */
    protected long lease = 120_000L;

    /**
     * The interval, in milliseconds, between automatic renewals of an acquired
     * lock
     */
    protected long renew = 20_000L;

    /**
     * The interval, in milliseconds, between consecutive attempts to acquire a
     * lock
     */
    protected long retry = 250L;

    /**
     * Name of the table that stores the locks
     */
    protected String table = "ld_lock";

    /**
     * Name of the column that stores the object's identifier
     */
    protected String column = "ld_key";

    @Autowired
    @Qualifier("dataSource")
    private DataSource dataSource;

    private final ScheduledExecutorService scheduler = Executors.newScheduledThreadPool(4, task -> {
        Thread thread = new Thread(task, "%s-lock-renewal".formatted(this.getClass().getSimpleName().toLowerCase()));
        thread.setDaemon(true);
        return thread;
    });

    private final ThreadLocal<Map<K, HeldLock<K>>> heldLocks = ThreadLocal.withInitial(HashMap::new);

    @PostConstruct
    @Override
    public void init() {
        super.init();
        lease = getLong("lease", 120_000L);
        renew = getLong("renew", 20_000L);
        retry = getLong("retry", 250L);
        if (lease <= 0 || renew <= 0 || retry <= 0 || renew >= lease)
            throw new IllegalArgumentException("Invalid lock timing configuration");
    }

    /**
     * A lock held by a thread
     * 
     * @author Marco Meschieri - LogicalDOC
     * @since 9.3.2
     */
    private static class HeldLock<K> {
        // Identifier of the object
        final K key;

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

        HeldLock(K key, String owner, long fence) {
            this.key = key;
            this.owner = owner;
            this.fence = fence;
        }
    }

    /**
     * Executes a task while holding an exclusive distributed lock on the
     * specified object.
     *
     * <p>
     * If the object is already locked by another thread or cluster node, the
     * calling thread waits until the lock becomes available or the configured
     * acquisition timeout is reached. Operations targeting different objects
     * can execute concurrently.
     * </p>
     *
     * <p>
     * The lock is reentrant within the same Java thread, allowing nested calls
     * for the same object without acquiring another database lock.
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
     * consistency requires fencing enforcement at the object modification or
     * storage layer.
     * </p>
     *
     * @param <E> the type of checked exception thrown by the task
     * @param key the identifier of the object to lock
     * @param task the operation to execute while holding the lock
     *
     * @throws E if the task throws an exception
     * @throws LockException if the lock cannot be acquired within the
     *         configured timeout, the waiting thread is interrupted, or lock
     *         ownership is lost
     */
    @Override
    protected <E extends Exception> void executeInternal(K key, ThrowingRunnable<E> task) throws E, LockException {
        Objects.requireNonNull(task);

        Map<K, HeldLock<K>> localLocks = heldLocks.get();

        // Reentrant acquisition by the same Java thread
        HeldLock<K> existing = localLocks.get(key);

        if (existing != null) {
            assertValid(existing);
            task.run();
            assertValid(existing);
            return;
        }

        HeldLock<K> lock = acquire(key);
        localLocks.put(key, lock);

        try {
            startRenewal(lock);

            task.run();

            // Detect ownership loss before reporting success
            assertValid(lock);
        } finally {
            if (lock.renewal != null)
                lock.renewal.cancel(false);

            localLocks.remove(key);

            if (localLocks.isEmpty())
                heldLocks.remove();

            release(lock);
        }
    }

    private HeldLock<K> acquire(K key) throws LockException {
        String owner = UUID.randomUUID().toString();

        long deadline = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(wait);

        while (true) {
            try {
                long fence = tryAcquire(key, owner);

                if (fence >= 0)
                    return new HeldLock<K>(key, owner, fence);
            } catch (SQLException e) {
                throw new LockException("Unable to acquire lock %s".formatted(key), e);
            }

            if (System.nanoTime() >= deadline)
                throw new LockException("Timeout acquiring lock %s".formatted(key));

            try {
                Thread.sleep(retry);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                throw new LockException("Interrupted while waiting for lock %s".formatted(key), e);
            }
        }
    }

    private long tryAcquire(K key, String owner) throws SQLException {
        try (Connection connection = openConnection()) {
            long now = databaseTime(connection);
            long expires = now + lease;

            // First try taking over an expired or released lock
            try (PreparedStatement stmt = connection
                    .prepareStatement("""
                                      UPDATE %s
                                         SET ld_owner = ?,
                                             ld_expires = ?,
                                             ld_fence = ld_fence + 1
                                       WHERE %s = ?
                                         AND ld_expires <= ?
                                      """.formatted(validateTableName(table), validateIdentifier(column)))) {

                stmt.setString(1, owner);
                stmt.setLong(2, expires);
                stmt.setObject(3, key);
                stmt.setLong(4, now);

                if (stmt.executeUpdate() == 1)
                    return readFence(connection, key, owner);
            }

            // No expired row was updated. Try creating it.
            try (PreparedStatement stmt = connection
                    .prepareStatement("""
                                      INSERT INTO %s
                                          (%s, ld_owner, ld_expires, ld_fence)
                                      VALUES (?, ?, ?, 1)
                                      """.formatted(validateTableName(table), validateIdentifier(column)))) {

                stmt.setObject(1, key);
                stmt.setString(2, owner);
                stmt.setLong(3, expires);
                stmt.executeUpdate();
                return 1L;
            } catch (SQLException e) {

                // Another node may have inserted this lock.
                // SQLState class 23 indicates an integrity violation.
                if (e.getSQLState() != null && e.getSQLState().startsWith("23"))
                    return -1L;

                throw e;
            }
        }
    }

    private long readFence(Connection connection, K key, String owner) throws SQLException {
        try (PreparedStatement stmt = connection
                .prepareStatement("""
                                  SELECT ld_fence
                                    FROM %s
                                   WHERE %s = ?
                                     AND ld_owner = ?
                                  """.formatted(validateTableName(table), validateIdentifier(column)))) {

            stmt.setObject(1, key);
            stmt.setString(2, owner);
            try (ResultSet rs = stmt.executeQuery()) {
                if (!rs.next())
                    throw new SQLException("Lock ownership changed during acquisition");

                return rs.getLong(1);
            }
        }
    }

    private void startRenewal(HeldLock<K> lock) {
        lock.renewal = scheduler.scheduleWithFixedDelay(() -> renew(lock), renew, renew, TimeUnit.MILLISECONDS);
    }

    private void renew(HeldLock<K> lock) {
        if (lock.lost)
            return;

        try (Connection connection = openConnection();
                PreparedStatement stmt = connection
                        .prepareStatement("""
                                          UPDATE %s
                                             SET ld_expires = ?
                                           WHERE %s = ?
                                             AND ld_owner = ?
                                             AND ld_fence = ?
                                             AND ld_expires > ?
                                          """.formatted(validateTableName(table), validateIdentifier(column)))) {

            long now = databaseTime(connection);
            stmt.setLong(1, now + lease);
            stmt.setObject(2, lock.key);
            stmt.setString(3, lock.owner);
            stmt.setLong(4, lock.fence);
            stmt.setLong(5, now);

            if (stmt.executeUpdate() != 1) {
                lock.lost = true;
                log.warn("Lost lock %s".formatted(lock.key));
            }
        } catch (Exception e) {
            // Fail closed: an uncertain renewal must not be
            // considered proof that ownership remains valid.
            lock.lost = true;
            log.error("Unable to renew lock %s".formatted(lock.key), e);
        }
    }

    private void assertValid(HeldLock<K> lock) throws LockException {
        if (lock.lost)
            throw new LockException("Lock has been lost: %s".formatted(lock.key));

        try (Connection connection = openConnection();
                PreparedStatement stmt = connection
                        .prepareStatement("""
                                          SELECT ld_expires
                                            FROM %s
                                           WHERE %s = ?
                                             AND ld_owner = ?
                                             AND ld_fence = ?
                                          """.formatted(validateTableName(table), validateIdentifier(column)))) {

            stmt.setObject(1, lock.key);
            stmt.setString(2, lock.owner);
            stmt.setLong(3, lock.fence);
            long now = databaseTime(connection);

            try (ResultSet rs = stmt.executeQuery()) {
                if (!rs.next() || rs.getLong(1) <= now) {
                    lock.lost = true;
                    throw new LockException("Lock has expired: %s".formatted(lock.key));
                }
            }
        } catch (SQLException e) {
            lock.lost = true;
            throw new LockException("Unable to verify lock %s".formatted(lock.key), e);
        }

        if (lock.lost)
            throw new LockException("Lock has been lost: %s".formatted(lock.key));
    }

    private void release(HeldLock<K> lock) {
        try (Connection connection = openConnection();
                PreparedStatement stmt = connection
                        .prepareStatement("""
                                          UPDATE %s
                                          SET ld_owner = '',
                                              ld_expires = 0
                                          WHERE %s = ?
                                            AND ld_owner = ?
                                            AND ld_fence = ?
                                          """.formatted(validateTableName(table), validateIdentifier(column)))) {

            stmt.setObject(1, lock.key);
            stmt.setString(2, lock.owner);
            stmt.setLong(3, lock.fence);

            stmt.executeUpdate();
        } catch (SQLException e) {

            // Preserve any exception thrown by the protected task.
            // The lease will eventually expire.
            log.error("Unable to release lock %s".formatted(lock.key), e);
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

    /**
     * Enforces dynamic identifiers in SQL code(table name, column name)
     * 
     * @param identifier name of the identifier
     * 
     * @return the same identifier if it is valid
     */
    private String validateIdentifier(String identifier) {
        if (identifier == null || !identifier.matches("[a-zA-Z_][a-zA-Z0-9_]*"))
            throw new IllegalArgumentException("Invalid SQL identifier: %s".formatted(identifier));
        return identifier;
    }

    /**
     * Enforces dynamic table name in SQL code(it must end in _lock)
     * 
     * @param tableName name of the identifier
     * 
     * @return the same table name if it is valid
     */
    private String validateTableName(String tableName) {
        if (tableName == null || !tableName.endsWith("_lock"))
            throw new IllegalArgumentException("Invalid table name: %s".formatted(tableName));
        return validateIdentifier(tableName);
    }

    @PreDestroy
    @Override
    public void close() {
        scheduler.shutdownNow();
    }
}