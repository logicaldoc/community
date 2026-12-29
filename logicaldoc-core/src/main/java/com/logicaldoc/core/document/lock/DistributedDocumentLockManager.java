package com.logicaldoc.core.document.lock;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.logicaldoc.core.lock.DistributedLockManager;
import com.logicaldoc.core.lock.LockException;
import com.logicaldoc.core.runtime.Aspect;
import com.logicaldoc.core.runtime.RunLevel;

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
public class DistributedDocumentLockManager extends DistributedLockManager<Long> implements DocumentLockManager {

    private static final Logger log = LoggerFactory.getLogger(DistributedDocumentLockManager.class);

    public DistributedDocumentLockManager() {
        settingsPrefix = "document.lockmanager";
        table = "ld_document_lock";
        column = "ld_docid";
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