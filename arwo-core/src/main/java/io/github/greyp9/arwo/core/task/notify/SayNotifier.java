package io.github.greyp9.arwo.core.task.notify;

import io.github.greyp9.arwo.core.notify.core.Notification;
import io.github.greyp9.arwo.core.value.Value;
import io.github.greyp9.arwo.core.vm.process2.ProcessAdapter;

import java.io.IOException;
import java.util.Arrays;
import java.util.logging.Logger;
import java.util.stream.Stream;

public final class SayNotifier implements Notifier {
    private final Logger logger = Logger.getLogger(getClass().getName());

    @Override
    public void doNotify(final Notification notification) {
        final Stream<String> streamA = Arrays.stream(new String[] { "say" });
        final Stream<String> streamB = Arrays.stream(notification.getArguments());
        final String[] command = Stream.concat(streamA, streamB).toArray(String[]::new);
        try {
            ProcessAdapter.exec(command);
            logger.finest(() -> Value.joinCollection(" ", Arrays.asList(command)));
        } catch (IOException e) {
            logger.throwing(getClass().getName(), "doNotify", e);
        }
    }
}
