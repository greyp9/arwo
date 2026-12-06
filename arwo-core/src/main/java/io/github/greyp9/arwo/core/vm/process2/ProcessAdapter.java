package io.github.greyp9.arwo.core.vm.process2;

import io.github.greyp9.arwo.core.date.DurationU;
import io.github.greyp9.arwo.core.vm.thread.ThreadU;

import java.io.IOException;
import java.util.logging.Logger;

// sidestep special handling of package "io.github.greyp9.arwo.core.vm.process"
public final class ProcessAdapter {
    private static final Logger LOGGER = Logger.getLogger(ProcessAdapter.class.getName());

    private ProcessAdapter() {
    }

    public static void sigint(final Long pid) throws IOException {
        LOGGER.info(String.format("SIGINT(%d)", pid));
        final String[] commandArray = {"kill", "-2", String.valueOf(pid)};
        final Integer exitValue = exec(commandArray);
        LOGGER.info(String.format("SIGINT(%d):%d", pid, exitValue));
    }

    public static Integer exec(final String[] commandArray) throws IOException {
        final Runtime runtime = Runtime.getRuntime();
        final Process process = runtime.exec(commandArray);
        return awaitExitValue(process, INTERVAL);
    }

    public static Integer awaitExitValue(final Process process, final long pollInterval) {
        Integer exitValue = null;
        while (exitValue == null) {
            ThreadU.sleepMillis(pollInterval);
            exitValue = isFinished(process);
        }
        return exitValue;
    }

    public static Integer isFinished(final Process process) {
        try {
            return process.exitValue();
        } catch (IllegalThreadStateException ignored) {
            return null;
        }
    }

    private static final long INTERVAL = DurationU.Const.TEN_MILLIS;
}
