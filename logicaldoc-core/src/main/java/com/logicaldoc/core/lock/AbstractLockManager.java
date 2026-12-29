package com.logicaldoc.core.lock;

import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.beans.factory.annotation.Qualifier;

import com.logicaldoc.util.config.ContextProperties;

import jakarta.annotation.PostConstruct;

/**
 * A base class for all lock managers, provides common logic
 * 
 * @param <K> the type of the key that identifies each object
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public abstract class AbstractLockManager<K> implements LockManager<K> {

    /**
     * The maximum time, in milliseconds, that a thread waits to acquire a
     * object lock
     */
    protected long wait = 180_000L;

    protected String settingsPrefix = "lockmanager";

    @Autowired
    @Qualifier("config")
    private ContextProperties config;

    @Override
    public <E extends Exception> void execute(K key, ThrowingRunnable<E> task) throws E, LockException {
        executeInternal(key, task);
    }

    protected abstract <E extends Exception> void executeInternal(K key, ThrowingRunnable<E> task)
            throws E, LockException;

    @PostConstruct
    public void init() {
        wait = getLong("wait", 180_000L);
    }

    protected long getLong(String setting, long defaultValue) {
        return config.getLong("%s.%s".formatted(settingsPrefix, setting), defaultValue);
    }
}