package com.logicaldoc.core.document.lock;

import java.util.concurrent.locks.ReentrantLock;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.logicaldoc.core.lock.LocalLockManager;
import com.logicaldoc.core.lock.LockException;
import com.logicaldoc.core.runtime.Aspect;
import com.logicaldoc.core.runtime.RunLevel;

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
public class LocalDocumentLockManager extends LocalLockManager<Long> implements DocumentLockManager {

    private static final Logger log = LoggerFactory.getLogger(LocalDocumentLockManager.class);

    public LocalDocumentLockManager() {
        settingsPrefix = "document.lockmanager";
    }

    @Override
    public final <E extends Exception> void execute(Long docId, ThrowingRunnable<E> task) throws E, LockException {
        if (RunLevel.current().aspectEnabled(Aspect.DOCUMENTLOCK)) {
            executeInternal(docId, task);
        } else {
            log.debug("Aspect {} is not enabled, run the task immediately", Aspect.DOCUMENTLOCK);
            task.run();
        }
    }
}