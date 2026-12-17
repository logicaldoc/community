package com.logicaldoc.core.document.lock;

/**
 * An error that prevents to acquire a lock.
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public class LockException extends Exception {
    private static final long serialVersionUID = 1L;

    public LockException(String message) {
        super(message);
    }

    public LockException(String message, Throwable cause) {
        super(message, cause);
    }
}