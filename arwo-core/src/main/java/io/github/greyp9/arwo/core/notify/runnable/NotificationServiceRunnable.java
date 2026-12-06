package io.github.greyp9.arwo.core.notify.runnable;

import io.github.greyp9.arwo.core.date.DurationU;
import io.github.greyp9.arwo.core.naming.AppNaming;
import io.github.greyp9.arwo.core.notify.config.NotificationConfig;
import io.github.greyp9.arwo.core.notify.service.NotificationService;
import io.github.greyp9.arwo.core.task.notify.SayNotifier;
import io.github.greyp9.arwo.core.vm.mutex.MutexU;
import io.github.greyp9.arwo.core.vm.thread.ThreadU;

import javax.naming.Context;
import java.util.concurrent.atomic.AtomicReference;
import java.util.logging.Logger;

public class NotificationServiceRunnable implements Runnable {
    private final Logger logger = Logger.getLogger(getClass().getName());

    private final NotificationService service;
    private final AtomicReference<String> reference;

    public static NotificationServiceRunnable create(final NotificationConfig config,
                                                     final AtomicReference<String> reference) {
        return new NotificationServiceRunnable(config, reference);
    }

    public NotificationServiceRunnable(final NotificationConfig config,
                                       final AtomicReference<String> reference) {
        this.service = new NotificationService(config);
        this.reference = reference;
    }

    @Override
    public final void run() {
        final String serviceName = service.getConfig().getName();
        final String methodName = String.format("run(%s)", serviceName);
        logger.entering(getClass().getSimpleName(), methodName);
        // service
        final String subcontextName = service.getClass().getName();
        final Context context = AppNaming.createSubcontext(subcontextName);
        AppNaming.bind(context, serviceName, service);

        // followup: make this configurable
        service.add(new SayNotifier());

        while (reference.get() == null) {
            ThreadU.sleepMillis(DurationU.Const.ONE_SECOND_MILLIS);
            service.doWork();
        }

        AppNaming.unbind(context, serviceName);
        AppNaming.destroySubcontext(subcontextName);
        // service
        MutexU.notifyAll(reference);
        logger.exiting(getClass().getSimpleName(), methodName);
    }
}
