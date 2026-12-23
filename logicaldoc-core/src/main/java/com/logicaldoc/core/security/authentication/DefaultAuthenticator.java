package com.logicaldoc.core.security.authentication;

import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.stereotype.Component;

import com.logicaldoc.core.PersistenceException;
import com.logicaldoc.core.security.Client;
import com.logicaldoc.core.security.TenantDAO;
import com.logicaldoc.core.security.user.User;
import com.logicaldoc.core.security.user.User.Type;
import com.logicaldoc.core.security.user.UserDAO;
import com.logicaldoc.core.security.user.UserSource;
import com.logicaldoc.util.encryption.PasswordEncoder;
import com.logicaldoc.util.spring.Context;

import jakarta.annotation.Resource;

/**
 * This is the basic authentication mechanism, that searches for the user in the
 * LogicalDOC database.
 * 
 * @author Sebastian Wenzky
 * @since 4.5
 */
@Component("defaultAuthenticator")
public class DefaultAuthenticator extends AbstractAuthenticator {

    private static final Logger log = LoggerFactory.getLogger(DefaultAuthenticator.class);

    @Resource(name = "userDAO")
    protected UserDAO userDAO;

    @Override
    public User authenticate(String username, String password) throws AuthenticationException {
        return authenticate(username, password, null, null);
    }

    @Override
    public User authenticate(String username, String password, String key, Client client)
            throws AuthenticationException {
        User user;
        try {
            user = pickUser(username);
        } catch (PersistenceException e) {
            throw new AuthenticationException(this, "dataerror", e);
        }

        if (user == null)
            throw new AccountNotFoundException();

        // Check the password match with one of the current or legacy algorithm
        String storedHash = user.getPassword();
        if (!PasswordEncoder.matches(password, storedHash))
            throw new WrongPasswordException(this);

        validateUser(user);

        if (PasswordEncoder.needsUpgrade(storedHash)) {
            log.debug("User {} needs upgrading password", username);
            try {
                User usr = userDAO.getUser(username, true);
                usr.setDecodedPassword(password);
                user = usr;
                log.debug("Password upgraded for user {}", username);
            } catch (PersistenceException e) {
                log.error(e.getMessage(), e);
            }
        }

        return user;
    }

    @Override
    public User pickUser(String username) throws PersistenceException {
        return userDAO.getUser(username);
    }

    /**
     * Perform some security validations on the user but does not check the
     * password.
     * 
     * @param user The user to validate
     * 
     * @throws AuthenticationException I something did not pass
     */
    public void validateUser(User user) throws AuthenticationException {
        if (user == null)
            throw new AccountNotFoundException(this);

        // Check the type
        if (user.getType() != Type.DEFAULT && user.getType() != Type.READONLY)
            throw new AccountTypeNotAllowedException();

        try {
            user = userDAO.initialize(user);
        } catch (PersistenceException e) {
            log.error(e.getMessage(), e);
        }

        if (!user.isEnabled())
            throw new AccountDisabledException(this);

        if (userDAO.isPasswordExpired(user.getUsername()))
            throw new PasswordExpiredException(this);

        if (user.isExpired())
            throw new AccountExpiredException(user.getExpire());

        try {
            if (userDAO.isInactive(user.getUsername()))
                throw new AccountInactiveException(this);
        } catch (PersistenceException e) {
            log.error(e.getMessage(), e);
        }

        if (user.isEnforceWorkingTime() && !user.isInWorkingTime())
            throw new OutsideWorkingTimeException(this);

        validatePasswordStrongness(user);

        validateLegals(user);
    }

    /**
     * Checks if the password is strong enough
     * 
     * @param user The user to validate
     * 
     * @throws PasswordWeakException If the password is too weak
     */
    private void validatePasswordStrongness(User user) throws PasswordWeakException {
        // Check if the password is too weak
        if (user.getSource().equals(UserSource.DEFAULT))
            try {
                String tenantName = TenantDAO.get().getTenantName(user.getTenantId());
                if (Context.get().getConfig().getTenantBoolean(tenantName, "password.checklogin", false))
                    UserDAO.get().checkPasswordCompliance(user);
            } catch (PasswordWeakException pwe) {
                // In case of password too week, mark it as expired in the DB
                markPasswordExpired(user);
                throw pwe;
            } catch (PersistenceException e) {
                log.error(e.getMessage(), e);
            }
    }

    /**
     * Checks if there are legals not yet confirmed
     * 
     * @param user The user to validate
     * 
     * @throws UnconfirmedLegalsException If one or more legals are not
     *         confirmed yet
     */
    private void validateLegals(User user) throws UnconfirmedLegalsException {
        if (user.isLegals()) {
            try {
                List<String> unconfirmedLegals = userDAO.queryForList(
                        "select ld_name from ld_legal where not exists (select * from ld_legal_confirmation where ld_username = :username and ld_legal = ld_name)",
                        Map.of("username", user.getUsername()), String.class, null);
                if (!unconfirmedLegals.isEmpty()) {
                    if (log.isErrorEnabled())
                        log.error("User {} did not confirm {} legals: {}", user, unconfirmedLegals.size(),
                                unconfirmedLegals.stream().collect(Collectors.joining(",")));
                    throw new UnconfirmedLegalsException();
                }
            } catch (PersistenceException e) {
                log.warn("Cannot check legals to confirm", e);
            }
        }
    }

    private void markPasswordExpired(User user) {
        try {
            // Just update the column because we do not want to save the entire
            // object(the password may have been cleared)
            userDAO.jdbcUpdate("update ld_user set ld_passwordexpired = 1 where ld_id = %d".formatted(user.getId()));
        } catch (PersistenceException e) {
            log.error(e.getMessage(), e);
        }
    }
}