package io.github.greyp9.arwo.core.task.type.process;

import io.github.greyp9.arwo.core.date.DurationU;
import io.github.greyp9.arwo.core.io.StreamU;
import io.github.greyp9.arwo.core.io.buffer.ByteBuffer;
import io.github.greyp9.arwo.core.lang.ShellU;
import io.github.greyp9.arwo.core.task.core.TaskAction;
import io.github.greyp9.arwo.core.vm.env.EnvironmentU;
import io.github.greyp9.arwo.core.vm.mutex.MapU;
import io.github.greyp9.arwo.core.vm.process.ProcessU;
import io.github.greyp9.arwo.core.vm.process2.ProcessAdapter;
import io.github.greyp9.arwo.core.vm.thread.ThreadU;

import java.io.BufferedInputStream;
import java.io.BufferedOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.util.Date;
import java.util.HashMap;
import java.util.List;
import java.util.logging.Logger;

public class ProcessRunnable implements Runnable {
    private final Logger logger = Logger.getLogger(getClass().getName());

    private final ProcessTask task;
    private final List<TaskAction> postActions;

    public ProcessRunnable(final ProcessTask task, final List<TaskAction> postActions) {
        this.task = task;
        this.postActions = postActions;
    }

    @Override
    public final void run() {
        final Runtime runtime = Runtime.getRuntime();
        final String[] envp = EnvironmentU.toEnvP(MapU.join(new HashMap<>(), System.getenv(), task.getEnv()));
        try {
            task.setDateStart(new Date());
            final String[] commandArray = task.getShell() ? ShellU.toCommandArray(task.getCmd()) : task.getCmd();
            final Process process = runtime.exec(commandArray, envp, task.getDir());
            task.setPid(ProcessU.getProcessId(process));
            final InputStream stdout = new BufferedInputStream(process.getInputStream());
            final InputStream stderr = new BufferedInputStream(process.getErrorStream());
            final OutputStream stdin = new BufferedOutputStream(process.getOutputStream());
            final ByteBuffer byteBufferStdout = task.getStdout();
            final ByteBuffer byteBufferStderr = task.getStderr();
            final ByteBuffer byteBufferStdin = task.getStdin();

            Integer exitValue = null;
            while (exitValue == null) {
                ThreadU.sleepMillis(DurationU.Const.TEN_MILLIS);
                exitValue = ProcessAdapter.isFinished(process);
                byteBufferStdout.addBytes(StreamU.read(stdout, stdout.available()));
                byteBufferStderr.addBytes(StreamU.read(stderr, stderr.available()));
                StreamU.writeFlush(stdin, byteBufferStdin.getBytes(true));
            }
            task.setDateFinish(new Date());
            task.setExitValue(exitValue);
            byteBufferStdout.addBytes(StreamU.read(stdout, stdout.available()));
            byteBufferStderr.addBytes(StreamU.read(stderr, stderr.available()));
        } catch (IOException e) {
            logger.throwing(getClass().getName(), "run()", e);
            throw new RuntimeException(e);
        } finally {
            for (TaskAction postAction : postActions) {
                postAction.doAction();
            }
        }
    }
}
