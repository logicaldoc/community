package com.logicaldoc.core.lock;

import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.ReentrantLock;

import jakarta.annotation.PreDestroy;

/**
 * Provides a local, reentrant locking for objects across multiple application
 * threads in the same JVM.
 *
 * <p>
 * Locks are coordinated through a {@link ReentrantLock}. Each object is
 * identified by its key and can be locked independently, allowing concurrent
 * operations on different objects while serialising operations targeting the
 * same object.
 * </p>
 *
 * <p>
 * The implementation supports reentrant locking within the same thread,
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
 * This class is thread-safe and intended to be used as a singleton shared by
 * all object-processing components within the application.
 * </p>
 *
 * @see java.util.concurrent.locks.ReentrantLock
 * 
 * @param <K> the type of the key that identifies each object
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public class LocalLockManager<K> extends AbstractLockManager<K> {

    private final ConcurrentMap<K, ReentrantLock> locks = new ConcurrentHashMap<>();

    /**
     * Executes a task while holding an exclusive lock on the specified object
     * within the same JVM.
     *
     * <p>
     * If the object is already locked by another thread, the calling thread
     * waits until the lock becomes available or the configured acquisition
     * timeout is reached. Operations targeting different objects can execute
     * concurrently.
     * </p>
     *
     * <p>
     * The lock is reentrant within the same Java thread, allowing nested calls
     * for the same object without acquiring another database lock.
     * </p>
     *
     * @param <E> the type of checked exception thrown by the task
     * @param key the identifier of the object to lock
     * @param task the operation to execute while holding the object lock
     *
     * @throws E if the task throws an exception
     * @throws LockException if the lock cannot be acquired within the
     *         configured timeout, the waiting thread is interrupted, or lock
     *         ownership is lost
     */
    protected <E extends Exception> void executeInternal(K key, ThrowingRunnable<E> task) throws E {
        ReentrantLock lock = locks.computeIfAbsent(key, _ -> new ReentrantLock());

        try {
            if (!lock.tryLock(wait, TimeUnit.MILLISECONDS))
                throw new IllegalStateException("Cannot acquire lock within %d milliseconds".formatted(wait));

            task.run();
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IllegalStateException("Interrupted while waiting for lock", e);
        } finally {
            lock.unlock();

            if (!lock.hasQueuedThreads())
                locks.remove(key, lock);
        }
    }

    @PreDestroy
    @Override
    public void close() throws Exception {
        locks.clear();
    }
}