package com.logicaldoc.util.encryption;

/**
 * An error during encryption or decryption operations
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public class EncryptionException extends Exception {
    private static final long serialVersionUID = 1L;

    public EncryptionException(Throwable t) {
        super(t);
    }
}