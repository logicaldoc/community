package com.logicaldoc.core.document.lock;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.logicaldoc.core.document.lock.LocalDocumentLockManager.ThrowingRunnable;
import com.logicaldoc.core.runtime.Aspect;
import com.logicaldoc.core.runtime.RunLevel;

/**
 * A base class for all lock managers, provides common logic
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public abstract class AbstractDocumentLockManager implements DocumentLockManager {

    private static final Logger log = LoggerFactory.getLogger(DistributedDocumentLockManager.class);

    @Override
    public final <E extends Exception> void execute(long docId, ThrowingRunnable<E> task) throws E, LockException {
        if (RunLevel.current().aspectEnabled(Aspect.DOCUMENTLOCK)) {
            executeInternal(docId, task);
        } else {
            log.debug("Aspect {} is not enabled, run the task immediately", Aspect.DOCUMENTLOCK);
            task.run();
        }
    }

    protected abstract <E extends Exception> void executeInternal(long docId, ThrowingRunnable<E> task)
            throws E, LockException;
}