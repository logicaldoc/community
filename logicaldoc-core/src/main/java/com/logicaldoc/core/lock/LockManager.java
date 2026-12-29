package com.logicaldoc.core.lock;

/**
 * Provides reentrant locking for objects.
 *
 * <p>
 * Locks are coordinated through a reentrant lock. Each object is identified by
 * its key and can be locked independently, allowing concurrent operations on
 * different objects while serialising operations targeting the same key.
 * </p>
 *
 * <p>
 * The implementation must support reentrant locking within the same thread,
 * allowing nested operations on the same object without deadlocking.
 * </p>
 * 
 * <p>
 * Lock acquisition supports configurable timeouts and retries. Locks are
 * automatically released when the protected operation completes, including when
 * an exception occurs.
 * </p>
 *
 * <p>
 * Implementations must be thread-safe and intended to be used as a singleton
 * shared by all object-processing components within the application.
 * </p>
 *
 * @see java.util.concurrent.locks.ReentrantLock
 * 
 * @param <K> the type of the key that identifies each object
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public interface LockManager<K> extends AutoCloseable {

    /**
     * Executes a task while holding an exclusive lock associated with the
     * specified key.
     *
     * The lock is reentrant within the same Java thread. Locks associated with
     * different keys are independent.
     *
     * The lock is automatically released when the task completes, even if an
     * exception occurs.
     *
     * @param <E> the type of checked exception
     * @param key the resource identifier
     * @param task the operation to execute
     *
     * @throws E if the task throws an exception
     * @throws LockException if the lock cannot be acquired or ownership is lost
     */
    public <E extends Exception> void execute(K key, ThrowingRunnable<E> task) throws E, LockException;

    @FunctionalInterface
    public interface ThrowingRunnable<E extends Exception> {
        void run() throws E;
    }
}