package com.logicaldoc.core.task;

import static org.junit.Assert.assertFalse;
import static org.junit.Assert.assertNotNull;
import static org.junit.Assert.assertNull;
import static org.junit.Assert.assertTrue;

import java.io.IOException;
import java.sql.SQLException;

import org.junit.Before;
import org.junit.Test;

import com.logicaldoc.core.AbstractCoreTestCase;
import com.logicaldoc.core.PersistenceException;
import com.logicaldoc.core.generic.Generic;
import com.logicaldoc.core.generic.GenericDAO;
import com.logicaldoc.core.security.Tenant;
import com.logicaldoc.util.config.ContextProperties;
import com.logicaldoc.util.plugin.PluginException;
import com.logicaldoc.util.spring.Context;

/**
 * Test case for <code>LockManager</code>
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 6.5
 */
public class TaskLockManagerTest extends AbstractCoreTestCase {

    private TaskLockManager testSubject;

    private GenericDAO dao;

    private ContextProperties config;

    @Before
    @Override
    public void setUp() throws IOException, SQLException, PluginException {
        super.setUp();

        testSubject = Context.get(TaskLockManager.class);
        dao = GenericDAO.get();
        config = Context.get().getConfig();
    }

    @Test
    public void testGet() throws PersistenceException {
        assertTrue(testSubject.get("test", "t1"));
        assertTrue(testSubject.get("test", "t1"));
        assertFalse(testSubject.get("test", "t2"));

        synchronized (this) {
            try {
                wait(3000);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
            }
        }

        assertTrue(testSubject.get("test", "t2"));
        testSubject.release("test", "t2");

        Generic lock = dao.findByAlternateKey("lock", "test-%s".formatted(config.getProperty("id")), null,
                Tenant.DEFAULT_ID);
        assertNotNull(lock);
        assertNull(lock.getString1());
        assertNull(lock.getDate1());
    }
}
