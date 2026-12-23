package com.logicaldoc.util.encryption;

import static org.junit.Assert.assertNotEquals;

import org.junit.Test;

import junit.framework.TestCase;

/**
 * Test case for {@link Encryption}
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public class EncryptionTest extends TestCase {

    private Encryption testSubject;

    @Override
    protected void setUp() throws EncryptionException {
        testSubject = new Encryption("9J850QhmZwz-Y*L)-.0g]Z&R,7I2d1f/");
    }

    @Test
    public void testEncrypt() throws EncryptionException {
        String clearString = "ciao mamma";
        String encryptedString = testSubject.encrypt(clearString);
        assertNotEquals(clearString, encryptedString);
        assertEquals(clearString, testSubject.decrypt(encryptedString));
    }
}