package com.logicaldoc.web;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.io.PrintWriter;
import java.nio.file.Files;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;

import org.apache.commons.fileupload.FileItemIterator;
import org.apache.commons.fileupload.FileItemStream;
import org.apache.commons.fileupload.FileUploadBase;
import org.apache.commons.fileupload.servlet.ServletFileUpload;
import org.apache.commons.io.FileUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.text.StringEscapeUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import com.logicaldoc.core.security.Session;
import com.logicaldoc.core.security.SessionListener;
import com.logicaldoc.core.security.SessionManager;
import com.logicaldoc.core.security.Tenant;
import com.logicaldoc.core.security.spring.LDDeferredSecurityContext;
import com.logicaldoc.util.SystemUtil;
import com.logicaldoc.util.io.FileUtil;
import com.logicaldoc.util.spring.Context;

import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServlet;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import jakarta.servlet.http.HttpSession;

/**
 * This servlet is responsible for document resource upload. It receives the
 * document resource and uploads it in LogicalDOC, inside the document's folder.
 * 
 * @author Matteo Caruso - LogicalDOC
 * @since 4.5
 */
public class UploadServlet extends HttpServlet implements SessionListener {

    public static final String UPLOADS = "uploads";

    private static final long serialVersionUID = 1L;

    private static final Logger log = LoggerFactory.getLogger(UploadServlet.class);

    /**
     * The service that takes care of cleaning abandoned uploads
     */
    private UploadCleanupService cleanupService;

    @Override
    public void destroy() {
        if (cleanupService != null)
            cleanupService.stop();
    }

    @Override
    public void init() throws ServletException {
        cleanupService = new UploadCleanupService();
        cleanupService.start();
    }

    /**
     * Constructor of the object.
     */
    public UploadServlet() {
        super();
        SessionManager.get().addListener(this);
    }

    @Override
    protected void doGet(HttpServletRequest request, HttpServletResponse response)
            throws ServletException, IOException {

        try {
            response.setContentType("text/html");
            PrintWriter out = response.getWriter();
            out.println("<!DOCTYPE HTML PUBLIC \"-//W3C//DTD HTML 4.01 Transitional//EN\">");
            out.println("<HTML>");
            out.println("  <HEAD><TITLE>Upload Document Resource Servlet</TITLE></HEAD>");
            out.println("  <BODY>");
            out.print(" This servlet doesn't support GET method. Use POST instead. ");
            out.println("  </BODY>");
            out.println("</HTML>");
            out.flush();
            out.close();
        } catch (Exception t) {
            // Nothing to do
        }
    }

    /**
     * Retrieves the root of the upload folder and creates it in case it does
     * not already exist.
     * 
     * @param sid The current session ID
     * 
     * @return the upload folder
     */
    static protected File getUploadDir(String sid) {
        File dir = resolveUploadDir(sid);
        if (!dir.isDirectory() && !dir.mkdirs())
            throw new IllegalStateException("Cannot create upload directory");
        return dir;
    }

    /**
     * Retrieves the root of the upload folder.
     * 
     * @param sid The current session ID
     * 
     * @return the upload folder
     */
    private static File resolveUploadDir(String sid) {
        return new File(new File(FileUtil.tempDir(), "upload"), sid);
    }

    /**
     * Retrieves the root of the upload folder and creates it in case it does
     * not already exist.
     * 
     * @param httpSession The current session
     * 
     * @return the upload folder
     */
    private static File getUploadDir(HttpSession session) {
        File dir = resolveUploadDir(session);
        if (!dir.isDirectory() && !dir.mkdirs())
            throw new IllegalStateException("Cannot create upload directory");
        return dir;
    }

    /**
     * Retrieves the root of the upload folder.
     * 
     * @param httpSession The current session
     * 
     * @return the upload folder
     */
    private static File resolveUploadDir(HttpSession session) {
        return resolveUploadDir("http-" + session.getId());
    }

    /**
     * Retrieves the root of the upload folder
     * 
     * @param request The current request
     * 
     * @return the upload folder
     */
    private static File getUploadDir(HttpServletRequest request) {
        String sid = getSid(request);
        if (StringUtils.isNotEmpty(sid) && SessionManager.get().get(sid) != null
                && SessionManager.get().get(sid).isOpen()) {
            return getUploadDir(sid);
        } else if (request.getSession(false) != null) {
            return getUploadDir(request.getSession(false));
        } else {
            /*
             * We cannot admit uploads without a session because otherwise we
             * could be exposed to anonymous disk-fill and/or staging
             */
            throw new RuntimeException("no session");
        }
    }

    /**
     * Retrieves the map containing the files uploaded in the current session
     * 
     * @param sid The current session ID
     * 
     * @return the files map where the key is the original file name and the
     *         value is the real file
     */
    public static Map<String, File> getUploads(String sid) {
        Session session = SessionManager.get().get(sid);

        if (session != null && session.isOpen()) {
            @SuppressWarnings("unchecked")
            Map<String, File> uploadedFiles = (Map<String, File>) session.getDictionary().get(UPLOADS);
            if (uploadedFiles == null) {
                uploadedFiles = new HashMap<>();
                session.getDictionary().put(UPLOADS, uploadedFiles);
            }
            return uploadedFiles;
        } else
            return new HashMap<>();
    }

    /**
     * Retrieves the map containing the files uploaded in the current session
     * 
     * @param httpSession The current session
     * 
     * @return the files map where the key is the original file name and the
     *         value is the real file
     */
    private static Map<String, File> getUploads(HttpSession httpSession) {
        @SuppressWarnings("unchecked")
        Map<String, File> uploads = (Map<String, File>) httpSession.getAttribute(UPLOADS);
        if (uploads == null) {
            uploads = new HashMap<>();
            httpSession.setAttribute(UPLOADS, uploads);
        }
        return uploads;
    }

    /**
     * Retrieves the map containing the files uploaded in the current request
     * 
     * @param request The current request
     * 
     * @return the files map where the key is the original file name and the
     *         value is the real file
     */
    public static Map<String, File> getUploads(HttpServletRequest request) {
        String sid = getSid(request);
        if (StringUtils.isNotEmpty(sid) && SessionManager.get().get(sid) != null
                && SessionManager.get().get(sid).isOpen())
            return getUploads(sid);
        else
            return getUploads(request.getSession(true));
    }

    /**
     * Removes all the uploaded files from session and file system.
     * 
     * @param sid The current session ID
     */
    public static void cleanUploads(String sid) {
        if (StringUtils.isBlank(sid)) {
            log.debug("Empty SID, cannot identify the upload folder to clear");
            return;
        }

        File uploadDir = resolveUploadDir(sid);
        if (log.isDebugEnabled())
            log.debug("Clean temporary upload folder {} - {}", uploadDir.getAbsolutePath(),
                    SystemUtil.printStackTrace());
        UploadQuotaManager.withUploadLock(() -> {
            FileUtil.delete(uploadDir);
            Map<String, File> receivedFiles = getUploads(sid);
            receivedFiles.clear();
        });
    }

    /**
     * Removes all the uploaded files from session and file system.
     * 
     * @param httpSession The current session
     */
    public static void cleanUploads(HttpSession httpSession) {
        File uploadDir = resolveUploadDir(httpSession);
        if (log.isDebugEnabled())
            log.debug("Clean temporary upload folder {} - {}", uploadDir.getAbsolutePath(),
                    SystemUtil.printStackTrace());
        UploadQuotaManager.withUploadLock(() -> {
            FileUtil.delete(uploadDir);
            getUploads(httpSession).clear();
        });
    }

    protected static String getSid(HttpServletRequest request) {
        String sid = SessionManager.get().getSessionId(request);
        HttpSession session = SessionManager.get().getServletSession(sid);

        if (session == null) {
            // No SID already associated to the current session, so do it
            request.getSession(true);
            if (sid != null)
                LDDeferredSecurityContext.bindServletSession(sid, request);
        }

        return sid;
    }

    protected void checkIfAllowedForUpload(String tenant, String fileName) throws ServletException {
        String extension = FileUtil.getExtension(fileName).toLowerCase();
        String disallow = Context.get().getConfig().getTenantString(tenant, "upload.disallow");
        if (disallow != null && !disallow.isEmpty()) {
            disallow = disallow.toLowerCase().replace(" ", "");
            List<String> disallowedExtensions = Arrays.asList(disallow.toLowerCase().split(","));
            if (disallowedExtensions.contains(extension))
                throw new ServletException("Disallowed extension: %s".formatted(extension));
        }
    }

    @Override
    protected void doPost(HttpServletRequest request, HttpServletResponse response) throws IOException {
        try {
            String sid = getSid(request);

            String tenant = StringUtils.isNotEmpty(sid) && SessionManager.get().get(sid) != null
                    ? SessionManager.get().get(sid).getTenantName()
                    : Tenant.DEFAULT_NAME;

            if (!ServletFileUpload.isMultipartContent(request)) {
                response.sendError(HttpServletResponse.SC_BAD_REQUEST, "Multipart request required");
                return;
            }

            final long MB = 1024L * 1024L;

            long maxFileSizeMB = Context.get().getConfig().getTenantLong(tenant, "upload.maxsize", 10L);

            int percentage = Context.get().getConfig().getTenantInt(tenant, "upload.maxrequestpercentage", 110);

            int maxParts = Context.get().getConfig().getTenantInt(tenant, "upload.maxparts", 10);
            
            long maxStorageMB = Context.get().getConfig().getLong("upload.maxstorage", 5120L);

            if (maxFileSizeMB <= 0 || maxStorageMB <= 0 || percentage < 100 || percentage > 1000 || maxParts <= 0) {
                throw new IllegalArgumentException("Invalid upload configuration");
            }

            long maxFileSize = Math.multiplyExact(maxFileSizeMB, MB);

            long maxRequestSize = Math.multiplyExact(maxFileSize / 100, percentage)
                    + Math.multiplyExact(maxFileSize % 100, percentage) / 100;

            long maxStorage = Math.multiplyExact(maxStorageMB, MB);

            StringBuilder result = new StringBuilder();

            UploadQuotaManager.execute(maxStorage, quota -> {

                File uploadDir = getUploadDir(request);

                ServletFileUpload upload = new ServletFileUpload();

                upload.setFileSizeMax(maxFileSize);
                upload.setSizeMax(maxRequestSize);
                upload.setFileCountMax(maxParts);

                Map<String, File> uploadedFiles = getUploads(request);

                FileItemIterator iterator = upload.getItemIterator(request);

                List<File> createdFiles = new ArrayList<>();

                Map<String, File> pendingUploads = new HashMap<>();

                int parts = 0;

                try {
                    while (iterator.hasNext()) {
                        FileItemStream item = iterator.next();
                        parts++;

                        if (parts > maxParts)
                            throw new IOException("Too many multipart items");

                        if (item.isFormField()) {
                            try (InputStream input = item.openStream()) {
                                input.transferTo(OutputStream.nullOutputStream());
                            }
                            continue;
                        }

                        String fileName = item.getName();
                        if (StringUtils.isBlank(fileName))
                            throw new IOException("Missing uploaded filename");

                        checkIfAllowedForUpload(tenant, fileName);

                        File file = new File(uploadDir,
                                "%s.%s".formatted(UUID.randomUUID(), FileUtil.getExtension(fileName)));

                        createdFiles.add(file);
                        try (InputStream input = item.openStream();
                                OutputStream output = Files.newOutputStream(file.toPath())) {
                            quota.copy(input, output);
                        }

                        pendingUploads.put(fileName, file);

                        result.append("Uploaded Filename: %s<br>".formatted(StringEscapeUtils.escapeHtml4(fileName)));
                    }

                    uploadedFiles.putAll(pendingUploads);
                } catch (Exception e) {
                    for (File file : createdFiles)
                        try {
                            Files.deleteIfExists(file.toPath());
                        } catch (IOException cleanupError) {
                            log.warn("Unable to delete incomplete upload {}", file, cleanupError);
                            e.addSuppressed(cleanupError);
                        }
                    throw e;
                }
            });

            response.setContentType("text/html");

            PrintWriter out = response.getWriter();

            out.println("<html>");
            out.println("<head><title>Upload</title></head>");
            out.println("<body>");
            out.println(result);
            out.println("</body>");
            out.println("</html>");
        } catch (UploadQuotaManager.UploadQuotaExceededException e) {
            log.warn("Temporary upload storage quota exceeded");
            response.sendError(507, "Temporary upload storage quota exceeded");
        } catch (FileUploadBase.SizeLimitExceededException e) {
            response.sendError(HttpServletResponse.SC_REQUEST_ENTITY_TOO_LARGE,
                    "Upload request exceeds maximum allowed size");
        } catch (FileUploadBase.FileSizeLimitExceededException e) {
            response.sendError(HttpServletResponse.SC_REQUEST_ENTITY_TOO_LARGE,
                    "Uploaded file exceeds maximum allowed size");
        } catch (Exception e) {
            log.error("Upload failed", e);
            response.sendError(HttpServletResponse.SC_INTERNAL_SERVER_ERROR, "Upload failed");
        }
    }

    @Override
    public void onSessionCreated(Session session) {
        // Nothing to do
    }

    @Override
    public void onSessionClosed(Object sid) {
        File uploadDir = resolveUploadDir(sid.toString());
        try {
            if (log.isDebugEnabled())
                log.debug("Delete temprary upload folder {} on session {} closed", uploadDir.getAbsolutePath(), sid);
            UploadQuotaManager.withUploadLock(() -> {
                try {
                    FileUtils.forceDelete(uploadDir);
                } catch (IOException e) {
                    log.warn("Unable to delete upload directory {}", uploadDir, e);
                }
            });
        } catch (Exception e) {
            log.warn("Unable to clean the upload folder {} for SID {}", uploadDir.getAbsolutePath(), sid);
        }
    }
}