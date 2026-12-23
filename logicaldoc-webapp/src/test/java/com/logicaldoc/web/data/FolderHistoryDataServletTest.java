package com.logicaldoc.web.data;

import static org.junit.Assert.assertTrue;

import java.io.IOException;

import org.junit.Test;

import com.logicaldoc.util.servlet.MockServletRequest;
import com.logicaldoc.util.servlet.MockServletResponse;

public class FolderHistoryDataServletTest extends AbstractDataServletTestCase {

    // Instance under test
    private FolderHistoryDataServlet testSubject = new FolderHistoryDataServlet();

    @Test
    public void testService() throws IOException {
        MockServletRequest mockRequest = new MockServletRequest(servletSession);
        mockRequest.setParameter("id", "5");

        MockServletResponse response = new MockServletResponse(responseFile);
        testSubject.service(mockRequest, response);
        response.flushBuffer();

        assertTrue(responseFile.exists());

        String output = response.getOutputString();
		assertTrue(output.contains("<path><![CDATA[/]]></path>"));
    }
}