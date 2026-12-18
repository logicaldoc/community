package com.logicaldoc.core.document.lock;

import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.locks.ReentrantLock;

import com.logicaldoc.util.spring.Context;

import jakarta.annotation.PreDestroy;

/**
 * Provides a local, reentrant locking for documents across multiple application
 * threads in the same JVM.
 *
 * <p>
 * Locks are coordinated through a {@link ReentrantLock}. Each document is
 * identified by its ID and can be locked independently, allowing concurrent
 * operations on different documents while serialising operations targeting the
 * same document.
 * </p>
 *
 * <p>
 * The implementation supports reentrant locking within the same thread,
 * allowing nested operations on the same document without deadlocking.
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
 * all document-processing components within the application.
 * </p>
 *
 * @see java.util.concurrent.locks.ReentrantLock
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public class LocalDocumentLockManager extends AbstractDocumentLockManager {

    private final ConcurrentMap<Long, ReentrantLock> locks = new ConcurrentHashMap<>();

    @FunctionalInterface
    public interface ThrowingRunnable<E extends Exception> {
        void run() throws E;
    }

    /**
     * Gets the object available in the application context
     * 
     * @return the instance of this object in the application context
     */
    public static LocalDocumentLockManager get() {
        return Context.get(LocalDocumentLockManager.class);
    }

    /**
     * Executes a task while holding an exclusive lock on the specified document
     * within the same JVM.
     *
     * <p>
     * If the document is already locked by another thread, the calling thread
     * waits until the lock becomes available or the configured acquisition
     * timeout is reached. Operations targeting different documents can execute
     * concurrently.
     * </p>
     *
     * <p>
     * The lock is reentrant within the same Java thread, allowing nested calls
     * for the same document without acquiring another database lock.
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
    protected <E extends Exception> void executeInternal(long docId, ThrowingRunnable<E> task) throws E {
        ReentrantLock lock = locks.computeIfAbsent(docId, _ -> new ReentrantLock());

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
                locks.remove(docId, lock);
        }
    }

    @PreDestroy
    @Override
    public void close() throws Exception {
        locks.clear();
    }
}