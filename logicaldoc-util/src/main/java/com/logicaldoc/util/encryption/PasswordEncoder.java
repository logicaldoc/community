package com.logicaldoc.util.encryption;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.security.SecureRandom;
import java.security.spec.InvalidKeySpecException;
import java.util.Arrays;
import java.util.Base64;
import java.util.HexFormat;
import java.util.Objects;
import java.util.regex.Pattern;

import javax.crypto.SecretKeyFactory;
import javax.crypto.spec.PBEKeySpec;

/**
 * Password hashing and verification utility for LogicalDOC.
 *
 * Supports: - PBKDF2-HMAC-SHA256 password hashing - Legacy SHA-256 password
 * verification - Detection of hashes requiring migration
 *
 * New password format:
 *
 * {PBKDF2-SHA256}$iterations$salt$hash
 *
 * Salt and hash are Base64 encoded without padding.
 *
 * This class is thread-safe.
 * 
 * @author Marco Meschieri - LogicalDOC
 * @since 9.3.2
 */
public final class PasswordEncoder {

    private static final String ALGORITHM = "PBKDF2WithHmacSHA256";

    private static final String PREFIX = "{PBKDF2-SHA256}";

    private static final int ITERATIONS = 600_000;

    private static final int MAX_ITERATIONS = 2_000_000;

    private static final int SALT_LENGTH = 16;

    private static final int HASH_LENGTH = 32;

    private static final int KEY_LENGTH = HASH_LENGTH * 8;

    private static final int MAX_PASSWORD_LENGTH = 4096;

    private static final int MAX_STORED_LENGTH = 256;

    private static final SecureRandom RANDOM = new SecureRandom();

    private static final Base64.Encoder ENCODER = Base64.getEncoder().withoutPadding();

    private static final Base64.Decoder DECODER = Base64.getDecoder();

    private static final Pattern LEGACY_PATTERN = Pattern.compile("[0-9A-Fa-f]{64}");

    private PasswordEncoder() {
        // Utility class
    }

    /**
     * Encodes a password using PBKDF2-HMAC-SHA256.
     *
     * @param password plaintext password
     * @return encoded password
     * @throws NullPointerException if password is null
     * @throws IllegalArgumentException if password is too long
     * @throws IllegalStateException if PBKDF2 is unavailable
     */
    public static String encode(String password) {

        Objects.requireNonNull(password, "password");

        validatePassword(password);

        byte[] salt = new byte[SALT_LENGTH];
        byte[] hash = null;

        try {
            RANDOM.nextBytes(salt);

            hash = deriveKey(password.toCharArray(), salt, ITERATIONS);

            return PREFIX + "$" + ITERATIONS + "$" + ENCODER.encodeToString(salt) + "$" + ENCODER.encodeToString(hash);

        } finally {

            if (hash != null) {
                Arrays.fill(hash, (byte) 0);
            }

            Arrays.fill(salt, (byte) 0);
        }
    }

    /**
     * Verifies a plaintext password against a stored hash.
     *
     * Supports PBKDF2-HMAC-SHA256 and legacy SHA-256.
     *
     * @param password plaintext password
     * @param storedHash stored password hash
     * @return true if the password matches
     */
    public static boolean matches(String password, String storedHash) {

        if (password == null || storedHash == null) {
            return false;
        }

        if (password.length() > MAX_PASSWORD_LENGTH || storedHash.length() > MAX_STORED_LENGTH) {
            return false;
        }

        if (storedHash.startsWith(PREFIX + "$")) {
            return matchesPBKDF2(password, storedHash);
        }

        if (LEGACY_PATTERN.matcher(storedHash).matches()) {
            return matchesLegacySHA256(password, storedHash);
        }

        return false;
    }

    /**
     * Determines whether a stored password hash requires migration.
     *
     * Only legacy SHA-256 hashes require migration.
     *
     * PBKDF2 hashes with fewer than 600,000 iterations are rejected during
     * verification.
     *
     * @param storedHash stored password hash
     * @return true if the hash uses legacy SHA-256
     */
    public static boolean needsUpgrade(String storedHash) {
        return isLegacy(storedHash);
    }

    /**
     * Determines whether the stored password uses the legacy LogicalDOC SHA-256
     * format.
     *
     * @param storedHash stored password hash
     * @return true if the hash is a legacy SHA-256 hash
     */
    public static boolean isLegacy(String storedHash) {

        return storedHash != null && LEGACY_PATTERN.matcher(storedHash).matches();
    }

    /**
     * Verifies a PBKDF2 password hash.
     */
    private static boolean matchesPBKDF2(String password, String storedHash) {

        ParsedHash parsed = parse(storedHash);

        if (parsed == null) {
            return false;
        }

        byte[] calculated = null;

        try {
            calculated = deriveKey(password.toCharArray(), parsed.salt(), parsed.iterations());

            return MessageDigest.isEqual(parsed.hash(), calculated);

        } finally {

            if (calculated != null) {
                Arrays.fill(calculated, (byte) 0);
            }

            Arrays.fill(parsed.salt(), (byte) 0);
            Arrays.fill(parsed.hash(), (byte) 0);
        }
    }

    /**
     * Verifies an existing LogicalDOC SHA-256 hash.
     *
     * Legacy format: SHA-256 of UTF-8 password bytes, represented as 64
     * hexadecimal characters.
     */
    private static boolean matchesLegacySHA256(String password, String storedHash) {

        byte[] calculated = null;
        byte[] expected = null;

        try {
            MessageDigest md = MessageDigest.getInstance("SHA-256");

            calculated = md.digest(password.getBytes(StandardCharsets.UTF_8));

            expected = HexFormat.of().parseHex(storedHash);

            return MessageDigest.isEqual(expected, calculated);

        } catch (NoSuchAlgorithmException e) {

            throw new IllegalStateException("SHA-256 algorithm unavailable", e);

        } finally {

            if (calculated != null) {
                Arrays.fill(calculated, (byte) 0);
            }

            if (expected != null) {
                Arrays.fill(expected, (byte) 0);
            }
        }
    }

    /**
     * Derives a PBKDF2 key from the supplied password.
     *
     * The password character array is cleared after the operation.
     *
     * @param password password characters
     * @param salt random salt
     * @param iterations PBKDF2 iterations
     * @return derived key
     */
    private static byte[] deriveKey(char[] password, byte[] salt, int iterations) {

        PBEKeySpec spec = null;

        try {
            spec = new PBEKeySpec(password, salt, iterations, KEY_LENGTH);

            SecretKeyFactory factory = SecretKeyFactory.getInstance(ALGORITHM);

            return factory.generateSecret(spec).getEncoded();

        } catch (NoSuchAlgorithmException | InvalidKeySpecException e) {

            throw new IllegalStateException("Unable to derive password hash", e);

        } finally {

            if (spec != null) {
                spec.clearPassword();
            }

            Arrays.fill(password, '\0');
        }
    }

    /**
     * Parses and validates a stored PBKDF2 hash.
     *
     * Expected format:
     *
     * {PBKDF2-SHA256}$iterations$salt$hash
     *
     * PBKDF2 hashes with fewer than 600,000 iterations are rejected.
     *
     * @param storedHash stored password hash
     * @return parsed hash or null if malformed
     */
    private static ParsedHash parse(String storedHash) {

        if (storedHash == null || storedHash.length() > MAX_STORED_LENGTH) {
            return null;
        }

        String[] parts = storedHash.split("\\$", -1);

        if (parts.length != 4 || !PREFIX.equals(parts[0])) {
            return null;
        }

        byte[] salt = null;
        byte[] hash = null;
        boolean valid = false;

        try {
            int iterations = Integer.parseInt(parts[1]);

            /*
             * Reject PBKDF2 hashes using fewer iterations than the current
             * security configuration.
             */
            if (iterations < ITERATIONS || iterations > MAX_ITERATIONS) {
                return null;
            }

            salt = DECODER.decode(parts[2]);
            hash = DECODER.decode(parts[3]);

            if (salt.length != SALT_LENGTH || hash.length != HASH_LENGTH) {
                return null;
            }

            ParsedHash result = new ParsedHash(iterations, salt, hash);

            valid = true;

            return result;

        } catch (IllegalArgumentException e) {

            return null;

        } finally {

            /*
             * Clear temporary arrays if parsing fails.
             *
             * If parsing succeeds, ownership of the arrays passes to
             * ParsedHash.
             */
            if (!valid) {

                if (salt != null) {
                    Arrays.fill(salt, (byte) 0);
                }

                if (hash != null) {
                    Arrays.fill(hash, (byte) 0);
                }
            }
        }
    }

    /**
     * Validates the password length.
     *
     * Does not modify the password.
     */
    private static void validatePassword(String password) {

        if (password.length() > MAX_PASSWORD_LENGTH) {
            throw new IllegalArgumentException("Password exceeds maximum allowed length");
        }
    }

    /**
     * Parsed PBKDF2 hash representation.
     *
     * The arrays are mutable and must be cleared by the caller after use.
     */
    private record ParsedHash(int iterations, byte[] salt, byte[] hash) {
    }
}