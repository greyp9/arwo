package io.github.greyp9.arwo.core.task.type.process;

import io.github.greyp9.arwo.core.date.XsdDateU;
import io.github.greyp9.arwo.core.html.Html;
import io.github.greyp9.arwo.core.io.StreamU;
import io.github.greyp9.arwo.core.io.buffer.ByteBuffer;
import io.github.greyp9.arwo.core.task.core.Task;
import io.github.greyp9.arwo.core.task.core.TaskAction;
import io.github.greyp9.arwo.core.task.service.TaskServiceStore;
import io.github.greyp9.arwo.core.value.NTV;
import io.github.greyp9.arwo.core.value.Value;
import io.github.greyp9.arwo.core.xml.DocumentU;
import io.github.greyp9.arwo.core.xml.ElementU;
import org.w3c.dom.Document;
import org.w3c.dom.Element;

import java.io.File;
import java.io.IOException;
import java.util.Arrays;
import java.util.logging.Logger;

public class ProcessPersister implements TaskAction {
    private final Logger logger = Logger.getLogger(getClass().getName());

    private final ProcessTask task;
    private final File folder;

    public ProcessPersister(final ProcessTask task, final File folder) {
        this.task = task;
        this.folder = folder;
    }

    @Override
    public final void doAction() {
        if (folder != null) {
            persistTask();
            persistStream(task.getStderr(), ProcessTask.Const.STREAM_STDERR);
            persistStream(task.getStdout(), ProcessTask.Const.STREAM_STDOUT);
        }
    }

    private void persistTask() {
        try {
            final Document document = DocumentU.createDocument(PROCESS, PROCESS_NS);
            final Element documentElement = document.getDocumentElement();
            ElementU.setAttributes(documentElement, NTV.create(
                    Task.Const.FIELD_NAME, task.getName(),
                    Task.Const.FIELD_DATE_SUBMIT, XsdDateU.toXSDZMillis(task.getDateSubmit()),
                    Task.Const.FIELD_DATE_START, XsdDateU.toXSDZMillis(task.getDateStart()),
                    Task.Const.FIELD_DATE_FINISH, XsdDateU.toXSDZMillis(task.getDateFinish()),
                    ProcessTask.Const.FIELD_PID, Long.toString(task.getPid()),
                    ProcessTask.Const.FIELD_EXIT_VALUE, Integer.toString(task.getExitValue())));
            ElementU.addElement(documentElement, ProcessTask.Const.FIELD_COMMAND,
                    Value.join(Html.SPACE, Arrays.asList(task.getCmd())));
            final File file = TaskServiceStore.toFile(folder, task.getDateSubmit());
            StreamU.writeMkdirs(file, DocumentU.toXml(document));
        } catch (IOException e) {
            logger.warning(e.getMessage());
        }
    }

    private void persistStream(final ByteBuffer byteBuffer, final String stream) {
        try {
            final File file = TaskServiceStore.toStreamFile(folder, task.getDateSubmit(), stream);
            StreamU.writeMkdirs(file, byteBuffer.getBytes());
        } catch (IOException e) {
            logger.warning(e.getMessage());
        }
    }

    public static final String PROCESS = "process";
    public static final String PROCESS_NS = "urn:arwo:process";
}
