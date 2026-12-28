package com.logicaldoc.web.service;

import java.io.File;
import java.io.IOException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Base64;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.StringTokenizer;
import java.util.stream.Collectors;

import org.apache.commons.io.FileUtils;
import org.apache.commons.lang.StringUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.logicaldoc.core.PersistenceException;
import com.logicaldoc.core.PersistentObject;
import com.logicaldoc.core.document.AbstractDocument;
import com.logicaldoc.core.document.Document;
import com.logicaldoc.core.document.DocumentDAO;
import com.logicaldoc.core.document.DocumentEvent;
import com.logicaldoc.core.document.DocumentHistory;
import com.logicaldoc.core.document.DocumentManager;
import com.logicaldoc.core.document.DocumentStatus;
import com.logicaldoc.core.document.FolderAccessControlEntry;
import com.logicaldoc.core.filler.Fillable.FillMode;
import com.logicaldoc.core.folder.Folder;
import com.logicaldoc.core.folder.FolderDAO;
import com.logicaldoc.core.folder.FolderEvent;
import com.logicaldoc.core.folder.FolderHistory;
import com.logicaldoc.core.metadata.Attribute;
import com.logicaldoc.core.metadata.Template;
import com.logicaldoc.core.metadata.TemplateDAO;
import com.logicaldoc.core.security.Permission;
import com.logicaldoc.core.security.Session;
import com.logicaldoc.core.security.authorization.PermissionException;
import com.logicaldoc.core.security.user.User;
import com.logicaldoc.core.sequence.SequenceDAO;
import com.logicaldoc.gui.common.client.AccessDeniedException;
import com.logicaldoc.gui.common.client.Constants;
import com.logicaldoc.gui.common.client.ServerException;
import com.logicaldoc.gui.common.client.beans.GUIAccessControlEntry;
import com.logicaldoc.gui.common.client.beans.GUIAttribute;
import com.logicaldoc.gui.common.client.beans.GUIFolder;
import com.logicaldoc.gui.common.client.beans.GUIValue;
import com.logicaldoc.gui.frontend.client.clipboard.Clipboard;
import com.logicaldoc.gui.frontend.client.services.FolderService;
import com.logicaldoc.i18n.I18N;
import com.logicaldoc.util.CollectionUtil;
import com.logicaldoc.util.io.FileUtil;
import com.logicaldoc.web.data.FoldersDataServlet;

/**
 * Implementation of the FolderService
 * 
 * @author Matteo Caruso - LogicalDOC
 * @since 6.0
 */
public class FolderServiceImpl extends AbstractRemoteService implements FolderService {

    private static final String KEY = "%s:%d";

    private static final String FOLDER = "Folder ";

    private static final long serialVersionUID = 1L;

    private static final Logger log = LoggerFactory.getLogger(FolderServiceImpl.class);

    @Override
    public GUIFolder inheritACL(long folderId, long rightsFolderId) throws ServerException {
        Session session = validateSession();

        /*
         * Just apply the current security settings to the whole subtree
         */
        FolderHistory transaction = new FolderHistory();
        transaction.setSession(session);

        try {
            FolderDAO fdao = FolderDAO.get();
            fdao.updateSecurityRef(folderId, rightsFolderId, transaction);
        } catch (PersistenceException e) {
            throwServerException(session, log, e);
        }

        return getFolder(session, folderId);
    }

    @Override
    public void saveACL(GUIFolder guiFolder, boolean subtree) throws ServerException {
        Session session = validateSession();

        FolderDAO fdao = FolderDAO.get();
        try {
            Folder folder = fdao.findById(guiFolder.getId(), true);

            if (subtree) {
                /*
                 * Just apply the current security settings to the whole subtree
                 */
                executeLongRunningOperation("Apply Rights to Tree", () -> {
                    FolderHistory history = new FolderHistory();
                    history.setSession(session);
                    history.setEvent(FolderEvent.PERMISSION);
                    try {
                        fdao.applySecurityToTree(guiFolder.getId(), history);
                    } catch (PersistenceException e) {
                        log.error(e.getMessage(), e);
                    }
                    return null;
                }, session);
            } else {
                saveACL(session, folder, guiFolder.getAccessControlList());
            }
        } catch (PersistenceException e) {
            throwServerException(session, log, e);
        }
    }

    @Override
    public void applyMetadata(long parentId) throws ServerException {
        Session session = validateSession();

        executeLongRunningOperation("Apply Metadata to Tree", () -> {
            FolderDAO fdao = FolderDAO.get();
            FolderHistory transaction = new FolderHistory();
            transaction.setSession(session);

            try {
                fdao.applyMetadataToTree(parentId, transaction);
            } catch (PersistenceException e) {
                log.error(e.getMessage(), e);
            }
            return null;
        }, session);
    }

    @Override
    public void delete(List<Long> folderIds) throws ServerException {
        Session session = validateSession();
        for (long folderId : folderIds)
            try {
                delete(session, folderId);
            } catch (PersistenceException | PermissionException e) {
                throwServerException(session, log, e);
            }
    }

    private void delete(Session session, final long folderId) throws PermissionException, PersistenceException {
        FolderDAO dao = FolderDAO.get();
        if (!dao.isPermissionAllowed(Permission.DELETE, folderId, session.getUserId()))
            throw new PermissionException(session.getUsername(), FOLDER + folderId, Permission.DELETE);

        // Add a folder history entry
        FolderHistory transaction = new FolderHistory();
        transaction.setSession(session);
        transaction.setEvent(FolderEvent.DELETED);
        dao.deleteTree(folderId, PersistentObject.DELETED_CODE_DEFAULT, transaction);
    }

    public GUIFolder fromFolder(Folder folder, boolean computePath) throws PersistenceException {
        if (folder.getId() != 0L)
            folder = FolderDAO.get().findById(folder.getId(), true);

        if (folder == null)
            return null;

        GUIFolder guiFolder = new GUIFolder();
        guiFolder.setId(folder.getId());
        guiFolder.setName(folder.getId() != Constants.DOCUMENTS_FOLDERID ? folder.getName() : "/");
        guiFolder.setParentId(folder.getParentId());
        guiFolder.setDescription(folder.getDescription());
        guiFolder.setCreation(folder.getCreation());
        guiFolder.setCreator(folder.getCreator());
        guiFolder.setCreatorId(folder.getCreatorId());
        guiFolder.setType(folder.getType());
        guiFolder.setPosition(folder.getPosition());
        guiFolder.setDocumentsQuota(folder.getDocumentsQuota());
        guiFolder.setPagesQuota(folder.getPagesQuota());
        guiFolder.setStorageQuota(folder.getStorageQuota());
        guiFolder.setQuotaThreshold(folder.getQuotaThreshold());
        guiFolder.setQuotaAlertRecipients(folder.getQuotaAlertRecipientsAsList());
        guiFolder.setFoldRef(folder.getFoldRef());
        guiFolder.setStore(folder.getStore());
        guiFolder.setVersionsQuota(folder.getVersionsQuota());
        guiFolder.setColor(folder.getColor());
        guiFolder.setTile(folder.getTile());
        guiFolder.setGrid(folder.getGrid());
        guiFolder.setFillerId(folder.getFillerId());
        guiFolder.setFillMode(folder.getFillMode().ordinal());

        if (computePath)
            guiFolder.setPathExtended(FolderDAO.get().computePathExtended(folder.getId()));

        if (folder.getSecurityRef() != null) {
            GUIFolder secRef = new GUIFolder();
            secRef.setId(folder.getSecurityRef());
            if (computePath)
                secRef.setPathExtended(FolderDAO.get().computePathExtended(folder.getSecurityRef()));
            guiFolder.setSecurityRef(secRef);
        }

        if (folder.getTemplate() != null) {
            guiFolder.setTemplateId(folder.getTemplate().getId());
            guiFolder.setTemplate(folder.getTemplate().getName());
            guiFolder.setTemplateLocked(folder.isTemplateLocked());
            guiFolder.setAttributes(prepareGUIAttributes(folder.getTemplate(), folder));
        }

        guiFolder.setTags(new ArrayList<>(folder.getTagsAsWords()));
        guiFolder.setColor(folder.getColor());
        return guiFolder;
    }

    @Override
    public List<Long> computeStats(long folderId) throws ServerException {
        Session session = validateSession();
        checkPermission(Permission.READ, session.getUser(), folderId);
        try {
            long[] docs = countDocsInTree(folderId, session.getUser());
            return Arrays.asList(docs[0], countSubfoldersInTree(folderId, session.getUser()), docs[1]);
        } catch (PersistenceException e) {
            return throwServerException(session, log, e);
        }
    }

    /**
     * Counts the documents inside a tree and also calculate the total size
     * 
     * @param folderId identifier of the tree's root
     * @param user the current user, documents hidden to him are not counted
     * 
     * @return first element is the documents count, second element is the total
     *         size
     * 
     * @throws PersistenceException Error in the database layer
     */
    private static long[] countDocsInTree(long folderId, User user) throws PersistenceException {
        FolderDAO dao = FolderDAO.get();
        Folder root = dao.findById(folderId);
        String pathPrefix = root.getPath();
        long[] stats = new long[] { 0L, 0L };
        dao.queryForResultSet("""
                                  select count(D.ld_id), sum(D.ld_filesize)
                                    from ld_document D, ld_folder F
                                   where D.ld_deleted = 0
                                     and F.ld_deleted = 0
                                     and D.ld_folderid = F.ld_id
                                     and (F.ld_id = :folderId or F.ld_path like :path)
                                     and not ld_status = :status
                              """ + hiddenDocumentsFilter(user) + inaccessibleFoldersFilter(user), Map.of("folderId", folderId, "path", "%s/%%".formatted(pathPrefix), "status",
                DocumentStatus.ARCHIVED.ordinal()), null, rows -> {
                    if (rows.next()) {
                        stats[0] = rows.getLong(1);
                        stats[1] = rows.getLong(2);
                    }
                });
        return stats;
    }

    private static long countSubfoldersInTree(long folderId, User user) throws PersistenceException {
        FolderDAO dao = FolderDAO.get();
        Folder root = dao.findById(folderId);
        String pathPrefix = root.getPath();

        return dao.queryForLong(
                "select count(F.ld_id) from ld_folder F where F.ld_deleted = 0 and (F.ld_parentid = :folderId or F.ld_path like :path)"
                        + inaccessibleFoldersFilter(user),
                Map.of("folderId", folderId, "path", "%s/%%".formatted(pathPrefix)));
    }

    /**
     * Builds the condition that excludes the folders the user cannot read,
     * taking into account the security references. The query must use the alias
     * F for the folders table.
     * 
     * @param user the current user
     * 
     * @return the condition to append to the query, empty for administrators
     */
    private static String inaccessibleFoldersFilter(User user) {
        if (user.isAdmin())
            return "";

        return (" and coalesce(F.ld_securityref, F.ld_id) in (select FA.ld_folderid from ld_folder_acl FA where"
                + " FA.ld_read = 1"
                + " and FA.ld_groupid in (select UG.ld_groupid from ld_usergroup UG where UG.ld_userid = %d))")
                        .formatted(user.getId());
    }

    private static int countDirectDocs(long folderId, User user) throws PersistenceException {
        FolderDAO dao = FolderDAO.get();
        return dao.queryForInt("select count(D.ld_id) from ld_document D where D.ld_deleted=0 and D.ld_folderid="
                + folderId + " and not D.ld_status=" + DocumentStatus.ARCHIVED.ordinal() + hiddenDocumentsFilter(user));
    }

    /**
     * Builds the condition that excludes the documents the user cannot see
     * because of the document-level security. The query must use the alias D
     * for the documents table.
     * 
     * @param user the current user
     * 
     * @return the condition to append to the query, empty for administrators
     */
    private static String hiddenDocumentsFilter(User user) {
        if (user.isAdmin())
            return "";

        return (" and not exists (select 1 from ld_document_acl A where A.ld_docid = D.ld_id and A.ld_read = 0"
                + " and A.ld_groupid in (select G.ld_groupid from ld_usergroup G where G.ld_userid = %d))")
                        .formatted(user.getId());
    }

    private static int countDirectSubfolders(long folderId) throws PersistenceException {
        int count = 0;
        FolderDAO dao = FolderDAO.get();
        count = dao.queryForInt(
                "select count(ld_id) from ld_folder where not ld_id = ld_parentid and ld_deleted = 0 and ld_parentid = :folderId",
                Map.of("folderId", folderId));
        return count;
    }

    public GUIFolder getFolder(Session session, long folderId) throws ServerException {
        return getFolder(session, folderId, false);
    }

    public GUIFolder getFolder(Session session, long folderId, boolean computePath) throws ServerException {
        if (session != null)
            validateSession(session.getSid());

        FolderDAO dao = FolderDAO.get();

        try {
            if (session != null)
                checkPermission(Permission.READ, session.getUser(), folderId);

            Folder folder = null;
            Folder test = dao.findById(folderId, true);
            if (test == null)
                throw new ServerException("Unexisting folder %d".formatted(folderId));

            GUIFolder guiFolder = null;
            // Check if it is an alias
            if (test.getFoldRef() != null) {
                folder = dao.findById(test.getFoldRef(), true);
                guiFolder = fromFolder(folder, computePath);
                setWorkspaceCounters(session, folder, guiFolder);

                // The alias rewrite some properties
                guiFolder.setName(test.getName());
                guiFolder.setDescription(test.getDescription());
                guiFolder.setColor(test.getColor());
                guiFolder.setTile(test.getTile());
                guiFolder.setPosition(test.getPosition());
                guiFolder.setFoldRef(test.getFoldRef());
                guiFolder.setId(test.getId());
                guiFolder.setType(Folder.TYPE_ALIAS);

                setSecurityRef(session, test, guiFolder);
            } else {
                folder = test;
                guiFolder = fromFolder(folder, computePath);
                setWorkspaceCounters(session, folder, guiFolder);
            }

            setAllowedPermissions(session, folderId, guiFolder);

            Folder securityRef = folder;
            if (test.getSecurityRef() != null) {
                Folder f = dao.findById(test.getSecurityRef(), true);
                if (f != null)
                    securityRef = f;
            }

            setACL(securityRef, guiFolder);
            return guiFolder;
        } catch (Exception e) {
            log.error(e.getMessage(), e);
        }
        return null;
    }

    /**
     * The workspace counters include documents and folders that a user may not be
     * allowed to see, so they are sent to administrators only.
     */
    private static void setWorkspaceCounters(Session session, Folder folder, GUIFolder guiFolder)
            throws PersistenceException {
        if (session == null || !session.getUser().isAdmin() || !guiFolder.isWorkspace())
            return;

        SequenceDAO seqDao = SequenceDAO.get();
        guiFolder.setDocuments(seqDao.getCurrentValue("wsdocs", folder.getId(), folder.getTenantId()));
        guiFolder.setPages(seqDao.getCurrentValue("wspages", folder.getId(), folder.getTenantId()));
        guiFolder.setStorage(seqDao.getCurrentValue("wssize", folder.getId(), folder.getTenantId()));
    }

    private void setSecurityRef(Session session, Folder test, GUIFolder guiFolder) throws ServerException {
        if (test.getSecurityRef() != null)
            guiFolder.setSecurityRef(getFolder(session, test.getSecurityRef()));
        else
            guiFolder.setSecurityRef(null);
    }

    private static void setACL(Folder securityRef, GUIFolder guiFolder) {
        List<GUIAccessControlEntry> acl = new ArrayList<>();
        if (securityRef != null && securityRef.getAccessControlList() != null)
            for (FolderAccessControlEntry ace : securityRef.getAccessControlList()) {
                GUIAccessControlEntry guiAce = new GUIAccessControlEntry();
                guiAce.setEntityId(ace.getGroupId());
                guiAce.setAdd(ace.isAdd());
                guiAce.setWrite(ace.isWrite());
                guiAce.setCustomid(ace.isCustomid());
                guiAce.setRevision(ace.isRevision());
                guiAce.setSecurity(ace.isSecurity());
                guiAce.setImmutable(ace.isImmutable());
                guiAce.setDelete(ace.isDelete());
                guiAce.setRename(ace.isRename());
                guiAce.setImport(ace.isImport());
                guiAce.setExport(ace.isExport());
                guiAce.setSign(ace.isSign());
                guiAce.setArchive(ace.isArchive());
                guiAce.setWorkflow(ace.isWorkflow());
                guiAce.setDownload(ace.isDownload());
                guiAce.setCalendar(ace.isCalendar());
                guiAce.setSubscription(ace.isSubscription());
                guiAce.setPassword(ace.isPassword());
                guiAce.setMove(ace.isMove());
                guiAce.setEmail(ace.isEmail());
                guiAce.setAutomation(ace.isAutomation());
                guiAce.setStore(ace.isStore());

                acl.add(guiAce);
            }
        guiFolder.setAccessControlList(acl);
    }

    private static void setAllowedPermissions(Session session, long folderId, GUIFolder guiFolder)
            throws PersistenceException {
        if (session != null) {
            FolderDAO dao = FolderDAO.get();
            Set<Permission> permissions = dao.getAllowedPermissions(folderId, session.getUserId());
            guiFolder.setAllowedPermissions(new GUIAccessControlEntry(
                    permissions.stream().map(p -> p.name().toLowerCase()).toList().toArray(new String[0])));
        }
    }

    @Override
    public GUIFolder getFolder(long folderId, boolean computePath, boolean computeDocs, boolean computeSubfolders)
            throws ServerException {
        Session session = validateSession();

        GUIFolder folder = getFolder(session, folderId);
        if (folder == null)
            return null;

        try {
            if (computeDocs)
                folder.setDocumentCount(countDirectDocs(folder.getId(), session.getUser()));
            if (computeSubfolders)
                folder.setSubfolderCount(countDirectSubfolders(folder.getId()));
            if (computePath)
                folder.setPath(computePath(folderId, session.getTenantId(), computeSubfolders));
            return folder;
        } catch (PersistenceException e) {
            return throwServerException(session, log, e);
        }
    }

    private List<GUIFolder> computePath(long folderId, long tenantId, boolean computeSubfolders)
            throws PersistenceException, ServerException {
        FolderDAO dao = FolderDAO.get();
        String pathExtended = dao.computePathExtended(folderId);

        StringTokenizer st = new StringTokenizer(pathExtended, "/", false);
        List<GUIFolder> path = new ArrayList<>();
        Folder parent = dao.findRoot(tenantId);
        while (st.hasMoreTokens()) {
            String text = st.nextToken();
            List<Folder> list = dao.findByName(parent, text, null, true);
            if (list.isEmpty())
                return path;

            if (parent.getId() == Folder.ROOTID || parent.getId() == parent.getParentId()) {
                GUIFolder f = new GUIFolder(parent.getId());
                f.setName("/");
                f.setParentId(parent.getId());
                if (computeSubfolders)
                    f.setSubfolderCount(countDirectSubfolders(f.getId()));
                path.add(f);
            } else {
                path.add(getFolder(parent.getId(), false, false, computeSubfolders));
            }
            parent = list.get(0);
        }

        return path;
    }

    @Override
    public void copyFolders(
            List<Long> folderIds,
            long targetId,
            boolean foldersOnly,
            String securityOption,
            GUIFolder model) throws ServerException {
        Session session = validateSession();

        try {
            for (long folderId : folderIds)
                copyFolder(session, folderId, targetId, foldersOnly, securityOption, model);
        } catch (PersistenceException | SecurityException e) {
            throwServerException(session, log, e);
        }
    }

    private void copyFolder(
            Session session,
            long folderId,
            long targetId,
            boolean foldersOnly,
            String securityOption,
            GUIFolder model) throws PersistenceException, ServerException {
        FolderDAO folderDao = FolderDAO.get();
        Folder folderToCopy = folderDao.findById(folderId, true);

        Folder destParentFolder = folderDao.findFolder(targetId);

        // Check destParentId MUST BE <> 0 (initial value)
        if (targetId == 0 || folderDao.isInPath(folderToCopy.getId(), destParentFolder.getId())) {
            return;
        }

        // Check destParentId: Must be different from the current folder
        // parentId
        if (destParentFolder.getId() == folderToCopy.getParentId())
            throw new SecurityException("Not Allowed");

        // Check destParentId: Must be different from the current folderId
        // A folder cannot be children of herself
        if (destParentFolder.getId() == folderToCopy.getId())
            throw new SecurityException("Not Allowed");

        // Check addChild permission on destParentFolder
        boolean addchildEnabled = folderDao.isPermissionAllowed(Permission.ADD, destParentFolder.getId(),
                session.getUserId());
        if (!addchildEnabled)
            throw new SecurityException("Add Child body not granted to this user in the target folder");

        // Add a folder history entry
        FolderHistory transaction = new FolderHistory();
        transaction.setSession(session);

        String modelName = (model == null ? null : model.getName());
        Folder createdFolder = folderDao.copy(folderToCopy, destParentFolder, modelName, foldersOnly, securityOption,
                transaction);
        if (model != null) {
            model.setId(createdFolder.getId());
            folderDao.initialize(createdFolder);
            save(model);
        }
    }

    @Override
    public void move(List<Long> folderIds, long targetId) throws ServerException {
        Session session = validateSession();

        try {
            for (long folderId : folderIds)
                move(session, folderId, targetId);
        } catch (PersistenceException e) {
            throwServerException(session, log, e);
        }
    }

    private void move(Session session, long folderId, long targetId) throws PersistenceException {
        FolderDAO folderDao = FolderDAO.get();

        Folder folderToMove = folderDao.findById(folderId);

        // Check destParentId MUST BE <> 0 (initial value)
        if (targetId == 0 || folderDao.isInPath(folderToMove.getId(), targetId)) {
            return;
        }

        Folder destParentFolder = folderDao.findFolder(targetId);

        // Check destParentId: Must be different from the current folder
        // parentId
        if (targetId == folderToMove.getParentId())
            throw new SecurityException("No Changes");

        // Check destParentId: Must be different from the current folderId
        // A folder cannot be children of herself
        if (targetId == folderToMove.getId())
            throw new SecurityException("Not Allowed");

        // Check move permission on the folder parent of folderToMove
        Folder sourceParent = folderDao.findById(folderToMove.getParentId());
        boolean sourceParentMoveEnabled = folderDao.isPermissionAllowed(Permission.MOVE, sourceParent.getId(),
                session.getUserId());
        if (!sourceParentMoveEnabled)
            throw new SecurityException(String.format("User %s has not the MOVE permission on folder %s",
                    session.getUsername(), sourceParent.getName()));

        // Check addChild permission on destParentFolder
        boolean addchildEnabled = folderDao.isPermissionAllowed(Permission.ADD, destParentFolder.getId(),
                session.getUserId());
        if (!addchildEnabled)
            throw new SecurityException(String.format("User %s has not the ADD CHILD permission on folder %s",
                    session.getUsername(), sourceParent.getName()));

        // Add a folder history entry
        FolderHistory transaction = new FolderHistory();
        transaction.setSession(session);

        folderDao.move(folderToMove, destParentFolder, transaction);
    }

    @Override
    public void rename(long folderId, String name) throws ServerException {
        Session session = validateSession();

        FolderDAO dao = FolderDAO.get();

        try {
            List<Folder> folders = dao.findByNameAndParentId(name, dao.findById(folderId).getParentId());
            if (!folders.isEmpty() && folders.get(0).getId() != folderId) {
                return;
            }
            // To avoid a 'org.hibernate.StaleObjectStateException', we
            // must retrieve the folder from database.
            Folder folder = dao.findById(folderId, true);

            // Add a folder history entry
            FolderHistory history = new FolderHistory();
            history.setFilenameOld(folder.getName());
            history.setPathOld(dao.computePathExtended(folderId));
            history.setEvent(FolderEvent.RENAMED);
            history.setSession(session);

            folder.setName(name.trim());
            dao.store(folder, history);
        } catch (PersistenceException e) {
            throwServerException(session, log, e);
        }
    }

    @Override
    public GUIFolder save(GUIFolder guiFolder) throws ServerException {
        Session session = validateSession();

        FolderDAO folderDao = FolderDAO.get();

        try {
            Folder folder = folderDao.findById(guiFolder.getId(), true);

            FolderHistory saveTransaction = new FolderHistory();
            saveTransaction.setSession(session);

            FolderHistory renameTransaction = null;

            String folderName = guiFolder.getName().replace("/", "");

            if (guiFolder.getFoldRef() != null) {
                // The user is editing an alias
                folder.setName(folderName);
                folder.setPosition(guiFolder.getPosition());
                folder.setColor(guiFolder.getColor());
                folderDao.store(folder);

                folder = folderDao.findById(guiFolder.getFoldRef(), true);
            } else {
                // The user is editing a real folder
                folder.setType(guiFolder.getType());
                folder.setStore(guiFolder.getStore());
                folder.setPosition(guiFolder.getPosition());
                folder.setColor(guiFolder.getColor());

                if (folder.isWorkspace()) {
                    folder.setVersionsQuota(guiFolder.getVersionsQuota());
                }

                saveTransaction.setEvent(FolderEvent.CHANGED);

                if (!folder.getName().trim().equals(folderName)) {
                    folder.setName(folderName.trim());

                    renameTransaction = new FolderHistory();
                    renameTransaction.setEvent(FolderEvent.RENAMED);
                    renameTransaction.setFilenameOld(folder.getName());
                    renameTransaction.setPathOld(folderDao.computePathExtended(folder.getId()));
                    renameTransaction.setSession(session);
                    renameTransaction.setNotifyEvent(true);
                }

                folder.setName(folderName);
            }

            folder.setDescription(guiFolder.getDescription());
            folder.setTile(guiFolder.getTile());
            folder.setTemplateLocked(guiFolder.isTemplateLocked());
            folder.setDocumentsQuota(guiFolder.getDocumentsQuota());
            folder.setPagesQuota(guiFolder.getPagesQuota());
            folder.setStorageQuota(guiFolder.getStorageQuota());
            folder.setQuotaThreshold(guiFolder.getQuotaThreshold());
            folder.setQuotaAlertRecipients(guiFolder.getQuotaAlertRecipientsAsString());
            folder.setGrid(guiFolder.getGrid());
            folder.setFillerId(guiFolder.getFillerId());
            folder.setFillMode(FillMode.values()[guiFolder.getFillMode()]);

            updateExtendedAttributes(folder, guiFolder);

            if (!guiFolder.getTags().isEmpty())
                folder.setTagsFromWords(new HashSet<>(guiFolder.getTags()));
            else
                folder.getTags().clear();

            folderDao.store(folder, saveTransaction);
            if (renameTransaction != null)
                folderDao.saveFolderHistory(folder, renameTransaction);
        } catch (PersistenceException e) {
            throwServerException(session, log, e);
        }

        return getFolder(session, guiFolder.getId());
    }

    @Override
    public GUIFolder create(GUIFolder newFolder, boolean inheritSecurity) throws ServerException {
        Session session = validateSession();

        FolderDAO folderDao = FolderDAO.get();

        String folderName = newFolder.getName().replace("/", "");

        FolderHistory transaction = new FolderHistory();
        transaction.setSession(session);
        transaction.setEvent(FolderEvent.CREATED);

        Folder folderVO = new Folder();
        folderVO.setName(folderName);
        folderVO.setType(newFolder.getType());
        folderVO.setTenantId(session.getTenantId());

        Folder root = null;
        try {
            root = folderDao.findRoot(session.getTenantId());
        } catch (PersistenceException e) {
            return throwServerException(session, log, e);
        }

        if (newFolder.getType() == Folder.TYPE_WORKSPACE)
            newFolder.setParentId(root.getId());

        Folder f = null;
        try {
            Folder parent = folderDao.findById(newFolder.getParentId());
            if (parent.getFoldRef() != null)
                folderVO.setParentId(parent.getFoldRef());

            if (newFolder.getType() == Folder.TYPE_WORKSPACE)
                f = folderDao.create(root, folderVO, inheritSecurity, transaction);
            else
                f = folderDao.create(folderDao.findById(newFolder.getParentId()), folderVO, inheritSecurity,
                        transaction);
        } catch (PersistenceException e) {
            return throwServerException(session, log, e);
        }

        if (f == null)
            throw new ServerException("Folder not stored");

        return getFolder(session, f.getId());

    }

    @Override
    public GUIFolder createAlias(long parentId, long foldRef) throws ServerException {
        Session session = validateSession();

        FolderDAO folderDao = FolderDAO.get();

        // Prepare the transaction
        FolderHistory transaction = new FolderHistory();
        transaction.setSession(session);
        transaction.setEvent(FolderEvent.CREATED);

        // Finally create the alias
        Folder f;
        try {
            f = folderDao.createAlias(parentId, foldRef, transaction);
        } catch (PersistenceException e) {
            return throwServerException(session, log, e);
        }

        return getFolder(session, f.getId());

    }

    private void saveACL(Session session, Folder folder, List<GUIAccessControlEntry> acl) throws PersistenceException {
        FolderDAO fdao = FolderDAO.get();

        log.info("Applying {} aces to folder {}", acl.size(), folder.getId());

        folder.setSecurityRef(null);
        Set<FolderAccessControlEntry> grps = new HashSet<>();
        for (GUIAccessControlEntry ace : acl) {
            FolderAccessControlEntry fg = new FolderAccessControlEntry();
            fg.setGroupId(ace.getEntityId());
            grps.add(fg);

            fg.setRead(ace.isRead());
            fg.setPreview(ace.isPreview());
            fg.setPrint(ace.isPrint());
            fg.setWrite(ace.isWrite());
            fg.setAdd(ace.isAdd());
            fg.setSecurity(ace.isSecurity());
            fg.setImmutable(ace.isImmutable());
            fg.setDelete(ace.isDelete());
            fg.setRename(ace.isRename());
            fg.setImport(ace.isImport());
            fg.setExport(ace.isExport());
            fg.setArchive(ace.isArchive());
            fg.setWorkflow(ace.isWorkflow());
            fg.setSign(ace.isSign());
            fg.setDownload(ace.isDownload());
            fg.setCalendar(ace.isCalendar());
            fg.setSubscription(ace.isSubscription());
            fg.setPassword(ace.isPassword());
            fg.setMove(ace.isMove());
            fg.setEmail(ace.isEmail());
            fg.setAutomation(ace.isAutomation());
            fg.setStore(ace.isStore());
            fg.setReadingreq(ace.isReadingreq());
            fg.setCustomid(ace.isCustomid());
            fg.setRevision(ace.isRevision());
        }

        folder.getAccessControlList().clear();
        folder.getAccessControlList().addAll(grps);

        // Add a folder history entry
        FolderHistory history = new FolderHistory();
        history.setEvent(FolderEvent.PERMISSION);
        history.setSession(session);
        fdao.store(folder, history);
    }

    @Override
    public void paste(List<Long> docIds, long folderId, String action, boolean links, boolean notes, boolean security)
            throws ServerException {
        Session session = validateSession();

        FolderDAO fdao = FolderDAO.get();

        Folder folder;
        try {
            folder = fdao.findFolder(folderId, true);

            if (!fdao.isWriteAllowed(folder.getId(), session.getUserId()))
                throw new ServerException("Cannot write in folder %s".formatted(folder.getName()));

            if (action.equals(Clipboard.CUT))
                cut(session, docIds, folder.getId());
            else if (action.equals(Clipboard.COPY))
                copy(session, docIds, folder.getId(), links, notes, security);
        } catch (PersistenceException e) {
            log.error("Exception moving documents", e);
            throwServerException(session, null, e);
        }
    }

    private void cut(Session session, List<Long> docIds, long folderId) throws ServerException {
        DocumentManager docManager = DocumentManager.get();
        FolderDAO folderDao = FolderDAO.get();
        DocumentDAO docDao = DocumentDAO.get();

        try {
            Folder selectedFolderFolder = folderDao.findById(folderId);

            for (long id : docIds) {
                Document doc = docDao.findById(id);

                // The MOVE permission must be granted in the source folder
                checkPermission(Permission.MOVE, session.getUser(), doc.getFolder().getId());

                // Create the document history event
                DocumentHistory transaction = new DocumentHistory();
                transaction.setSession(session);

                // Check if the selected document is a shortcut
                if (doc.getDocRef() != null) {
                    if (doc.getFolder().getId() != selectedFolderFolder.getId()) {
                        transaction.setEvent(DocumentEvent.SHORTCUT_MOVED);
                        docManager.moveToFolder(doc, selectedFolderFolder, transaction);
                    } else
                        continue;
                }

                // The document must be not immutable
                checkImmutable(doc);

                // The document must be not locked
                checkLocked(doc);

                docManager.moveToFolder(doc, selectedFolderFolder, transaction);
            }
        } catch (PermissionException | PersistenceException e) {
            log.error("Exception moving documents", e);
            throwServerException(session, null, e);
        }

    }

    private void checkLocked(Document doc) throws PermissionException {
        if (doc.getStatus() != DocumentStatus.UNLOCKED || doc.getExportStatus() != AbstractDocument.EXPORT_UNLOCKED) {
            throw new PermissionException("Document %d is locked".formatted(doc.getId()));
        }
    }

    private void checkImmutable(Document doc) throws PermissionException {
        if (doc.isImmutable()) {
            throw new PermissionException("Document %d is immutable".formatted(doc.getId()));
        }
    }

    private void copy(Session session, List<Long> docIds, long folderId, boolean links, boolean notes, boolean security)
            throws ServerException {
        FolderDAO folderDao = FolderDAO.get();
        DocumentManager docManager = DocumentManager.get();
        DocumentDAO docDao = DocumentDAO.get();

        try {
            Folder selectedFolderFolder = folderDao.findById(folderId);
            for (long id : docIds) {
                Document doc = docDao.findById(id, true);
                // Create the document history event
                DocumentHistory transaction = new DocumentHistory();
                transaction.setSession(session);
                transaction.setEvent(DocumentEvent.STORED);
                transaction.setComment("");

                if (doc.getDocRef() == null) {
                    docManager.copyToFolder(doc, selectedFolderFolder, transaction, links, notes, security);
                } else {
                    if (doc.getFolder().getId() != selectedFolderFolder.getId()) {
                        transaction.setEvent(DocumentEvent.SHORTCUT_STORED);
                        docManager.copyToFolder(doc, selectedFolderFolder, transaction, false, false, false);
                    }
                }
            }
        } catch (PersistenceException | IOException e) {
            log.error("Exception copying documents", e);
            throwServerException(session, null, e);
        }
    }

    @Override
    public void pasteAsAlias(List<Long> docIds, long folderId, String type) throws ServerException {
        Session session = validateSession();

        FolderDAO folderDao = FolderDAO.get();
        DocumentManager docManager = DocumentManager.get();
        DocumentDAO docDao = DocumentDAO.get();
        try {
            Folder selectedFolderFolder = folderDao.findFolder(folderId);

            for (long id : docIds) {
                Document doc = docDao.findById(id);
                // Create the document history event
                DocumentHistory transaction = new DocumentHistory();
                transaction.setSession(session);
                transaction.setEvent(DocumentEvent.SHORTCUT_STORED);
                transaction.setComment("");

                if (doc.getFolder().getId() != selectedFolderFolder.getId())
                    docManager.createAlias(doc, selectedFolderFolder, StringUtils.isNotEmpty(type) ? type : null,
                            transaction);
            }
        } catch (PersistenceException e) {
            log.error("Exception copying documents alias", e);
            throwServerException(session, null, e);
        }
    }

    @Override
    public List<GUIValue> loadTemplates() throws ServerException {
        return new ArrayList<>();
    }

    @Override
    public void saveTemplates(List<GUIValue> templates) throws ServerException {
        // Nothing to do
    }

    @Override
    public void applyTemplate(long folderId, long templateId, boolean inheritSecurity) throws ServerException {
        // Nothing to do
    }

    /**
     * Updates the extended attributes of a folder on the basis of the user's
     * input
     * 
     * @param folder The folder to update
     * @param f The model to use
     * 
     * @throws PersistenceException error at data layer
     */
    private void updateExtendedAttributes(Folder folder, GUIFolder f) throws PersistenceException {
        if (f.getTemplateId() == null) {
            folder.setTemplate(null);
            folder.getAttributes().clear();
            return;
        }

        Template template = TemplateDAO.get().findById(f.getTemplateId(), true);

        folder.setTemplate(template);
        folder.setTemplateLocked(f.isTemplateLocked());
        folder.getAttributes().clear();

        for (GUIAttribute guiAttribute : f.getAttributes()) {
            Attribute templateAttribute = template.getAttributes()
                    .get(guiAttribute.getParent() != null ? guiAttribute.getParent() : guiAttribute.getName());
            // This control is necessary because, changing
            // the template, the values of the old template
            // attributes keys remains on the form value
            // manager,
            // so the GUIFolder contains also the old
            // template attributes keys that must be
            // skipped.
            if (templateAttribute == null)
                continue;

            Attribute extAttr = newAttribute(guiAttribute, templateAttribute);

            folder.getAttributes().put(guiAttribute.getName(), extAttr);
        }
    }

    private Attribute newAttribute(GUIAttribute guiAttribute, Attribute templateAttribute) {
        Attribute extAttr = new Attribute();
        int extAttrType = guiAttribute.getType();
        Attribute.Type currentTemplateExtAttrType = templateAttribute.getType();
        if (currentTemplateExtAttrType.ordinal() != extAttrType) {
            // This check is useful to avoid errors
            // related to the old template
            // attributes keys that remains on the form
            // value manager
            if (guiAttribute.getValue().toString().trim().isEmpty()
                    && !currentTemplateExtAttrType.equals(Attribute.Type.STRING)) {
                extAttr.setValue(null);
            } else {
                switch (currentTemplateExtAttrType.ordinal()) {
                    case GUIAttribute.TYPE_DOUBLE:
                        extAttr.setValue(Double.parseDouble(guiAttribute.getValue().toString()));
                        break;
                    case GUIAttribute.TYPE_INT:
                        extAttr.setValue(Long.parseLong(guiAttribute.getValue().toString()));
                        break;
                    case GUIAttribute.TYPE_BOOLEAN:
                        extAttr.setValue(guiAttribute.getBooleanValue());
                        extAttr.setType(Attribute.Type.BOOLEAN);
                        break;
                    case GUIAttribute.TYPE_USER, GUIAttribute.TYPE_FOLDER, GUIAttribute.TYPE_DOCUMENT:
                        extAttr.setIntValue(guiAttribute.getIntValue());
                        extAttr.setStringValue(guiAttribute.getStringValue());
                        break;
                    default:
                        extAttr.setStringValue(guiAttribute.getStringValue());
                }
            }
        } else {
            switch (currentTemplateExtAttrType) {
                case Attribute.Type.USER, Attribute.Type.FOLDER, Attribute.Type.DOCUMENT:
                    if (guiAttribute.getValue() != null) {
                        extAttr.setStringValue(guiAttribute.getStringValue());
                        extAttr.setIntValue(guiAttribute.getIntValue());
                    } else {
                        extAttr.setStringValue(null);
                        extAttr.setIntValue(null);
                    }
                    break;
                case Attribute.Type.BOOLEAN:
                    extAttr.setValue(guiAttribute.getBooleanValue());
                    break;
                case Attribute.Type.DATE:
                    extAttr.setValue(fixDateForGUI(guiAttribute.getDateValue()));
                    break;
                default:
                    extAttr.setValue(guiAttribute.getValue());
                    break;
            }
        }

        extAttr.setType(currentTemplateExtAttrType);

        extAttr.setParent(guiAttribute.getParent());
        extAttr.setDependsOn(guiAttribute.getDependsOn());
        extAttr.setLabel(templateAttribute.getLabel());
        extAttr.setPosition(templateAttribute.getPosition());
        extAttr.setMandatory(templateAttribute.isMandatory());
        extAttr.setHidden(templateAttribute.isHidden());
        extAttr.setMultiple(templateAttribute.isMultiple());

        return extAttr;
    }

    @Override
    public void restore(List<Long> folderIds, long parentId) throws ServerException {
        Session session = validateSession();

        FolderDAO dao = FolderDAO.get();

        for (Long foldId : folderIds) {
            if (foldId == null)
                continue;
            FolderHistory transaction = new FolderHistory();
            transaction.setSession(session);
            try {
                dao.restore(foldId, parentId, transaction);
            } catch (PersistenceException e) {
                throwServerException(session, log, e);
            }
        }

    }

    @Override
    public void deleteFromTrash(List<Long> ids) throws ServerException {
        Session session = validateSession();
        if (ids.isEmpty())
            return;

        try {
            FolderDAO.get().jdbcUpdate(
                    "update ld_folder set ld_deleted = 2 where ld_id in (%s)".formatted(CollectionUtil.join(ids)));
        } catch (PersistenceException e) {
            throwServerException(session, log, e);
        }
    }

    @Override
    public void applyTags(long parentId) throws ServerException {
        Session session = validateSession();

        executeLongRunningOperation("Apply Tags", () -> {
            FolderDAO fdao = FolderDAO.get();
            FolderHistory transaction = new FolderHistory();
            transaction.setSession(session);
            try {
                fdao.applyTagsToTree(parentId, transaction);
            } catch (PersistenceException e) {
                log.error(e.getMessage(), e);
            }
            return null;
        }, session);
    }

    @Override
    public void setFolderPagination(long folderId, Integer startRecord, Integer pageSize) throws ServerException {
        Session session = validateSession();

        if (pageSize != null && startRecord != null) {
            session.getDictionary().put(KEY.formatted(FoldersDataServlet.FOLDER_PAGE_SIZE, folderId), pageSize);
            session.getDictionary().put(KEY.formatted(FoldersDataServlet.FOLDER_START_RECORD, folderId), startRecord);
        } else {
            session.getDictionary().remove(KEY.formatted(FoldersDataServlet.FOLDER_PAGE_SIZE, folderId));
            session.getDictionary().remove(KEY.formatted(FoldersDataServlet.FOLDER_START_RECORD, folderId));
        }
    }

    @Override
    public void applyGridLayout(long folderId) throws ServerException {
        Session session = validateSession();

        /*
         * Just apply the current security settings to the whole subtree
         */
        executeLongRunningOperation("Apply Grid Layout", () -> {
            FolderHistory history = new FolderHistory();
            history.setSession(session);
            FolderDAO fdao = FolderDAO.get();
            try {
                fdao.applyGridToTree(folderId, history);
            } catch (PersistenceException e) {
                log.error(e.getMessage(), e);
            }
            return null;
        }, session);
    }

    @Override
    public void applyCapture(long parentId) throws ServerException {
        Session session = validateSession();

        executeLongRunningOperation("Apply Capture", () -> {
            FolderDAO fdao = FolderDAO.get();
            FolderHistory transaction = new FolderHistory();
            transaction.setSession(session);
            try {
                fdao.applyCaptureToTree(parentId, transaction);
            } catch (PersistenceException e) {
                log.error(e.getMessage(), e);
            }
            return null;
        }, session);
    }

    @Override
    public void applyStore(long parentId) throws ServerException {
        Session session = validateSession();

        executeLongRunningOperation("Apply Store", () -> {
            try {
                checkPermission(Permission.STORE, session.getUser(), parentId);
                FolderDAO fdao = FolderDAO.get();
                FolderHistory transaction = new FolderHistory();
                transaction.setSession(session);
                fdao.applyStoreToTree(parentId, transaction);
            } catch (PersistenceException | AccessDeniedException e) {
                log.error(e.getMessage(), e);
            }
            return null;
        }, session);
    }

    @Override
    public void merge(List<Long> folderIds, long targetId) throws ServerException {
        Session session = validateSession();

        checkPermission(Permission.ADD, session.getUser(), targetId);
        checkPermission(Permission.WRITE, session.getUser(), targetId);
        checkPermission(Permission.DELETE, session.getUser(), targetId);

        executeLongRunningOperation("Merge", () -> {
            try {
                FolderDAO fDao = FolderDAO.get();
                Folder target = fDao.findFolder(targetId, true);

                FolderHistory transaction = new FolderHistory();
                transaction.setSession(session);

                for (long sourceId : folderIds) {
                    Folder source = fDao.findById(sourceId);
                    fDao.merge(source, target, transaction);
                }
            } catch (PersistenceException e) {
                log.error(e.getMessage(), e);
            }
            return null;
        }, session);
    }

    @Override
    public String readImage() throws ServerException {
        final Session session = validateSession();
        List<String> allowedExts = Arrays.asList("png", "gif", "jpg", "jpeg", "webp", "jfif", "svg");

        Map<String, File> uploadedFilesMap = getUploadedFiles(session.getSid());
        for (Map.Entry<String, File> entry : uploadedFilesMap.entrySet()) {
            String ext = FileUtil.getExtension(entry.getKey()).toLowerCase();
            if (!allowedExts.contains(ext))
                continue;
            StringBuilder sb = new StringBuilder("data:image/");
            sb.append(ext.equals("svg") ? "svg+xml" : ext);
            sb.append(";base64,");

            try {
                sb.append(Base64.getEncoder().encodeToString(FileUtils.readFileToByteArray(entry.getValue())));
            } catch (IOException e) {
                throwServerException(session, log, e);
            }
            return sb.toString();
        }

        throw new ServerException(I18N.message("unsupportedformat", session.getUser().getLocale()));
    }

    @Override
    public GUIAccessControlEntry getAllowedPermissions(List<Long> folderIds) throws ServerException {
        Session session = validateSession();

        try {
            Set<Permission> commonPermissions = Permission.all();
            if (!session.getUser().isAdmin()) {
                FolderDAO folderDao = FolderDAO.get();
                for (long folderId : folderIds) {
                    Set<Permission> folderPermissions = folderDao.getAllowedPermissions(folderId, session.getUserId());
                    for (Permission permission : Permission.all()) {
                        if (!folderPermissions.contains(permission))
                            commonPermissions.remove(permission);
                    }
                }
            }

            return new GUIAccessControlEntry(commonPermissions.stream().map(p -> p.name().toLowerCase())
                    .collect(Collectors.toSet()).toArray(new String[0]));
        } catch (PersistenceException e) {
            return throwServerException(session, log, e);
        }
    }
}