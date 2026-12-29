package com.logicaldoc.core.document.lock;

import com.logicaldoc.core.lock.LockManager;
import com.logicaldoc.util.spring.Context;

/**
 * Provides reentrant locking for documents.
 *
 * <p>
 * Locks are coordinated through a reentrant lock. Each document is identified
 * by its ID and can be locked independently, allowing concurrent operations on
 * different documents while serialising operations targeting the same document.
 * </p>
 *
 * <p>
 * The implementation must support reentrant locking within the same thread,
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
 * Implementations must be thread-safe and intended to be used as a singleton
 * shared by all document-processing components within the application.
 * </p>
 *
 * @see java.util.concurrent.locks.ReentrantLock
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public interface DocumentLockManager extends LockManager<Long> {

    /**
     * Gets the object available in the application context
     * 
     * @return the instance of this object in the application context
     */
    public static DocumentLockManager get() {
        return Context.get(DocumentLockManager.class);
    }
}