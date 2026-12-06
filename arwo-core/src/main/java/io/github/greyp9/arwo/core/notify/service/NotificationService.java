package io.github.greyp9.arwo.core.notify.service;

import io.github.greyp9.arwo.core.notify.config.NotificationConfig;
import io.github.greyp9.arwo.core.notify.core.Notification;
import io.github.greyp9.arwo.core.task.notify.Notifier;
import io.github.greyp9.arwo.core.vm.mutex.CollectionU;

import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.logging.Logger;

public final class NotificationService {
    private final Logger logger = Logger.getLogger(getClass().getName());

    private final NotificationConfig config;

    private final List<Notifier> notifiersActive;
    private final List<Notification> notificationsToSend;

    public NotificationService(final NotificationConfig config) {
        this.config = config;
        this.notifiersActive = new ArrayList<>();
        this.notificationsToSend = new ArrayList<>();
    }

    public NotificationConfig getConfig() {
        return config;
    }

    public void add(final Notifier notifier) {
        CollectionU.add(notifiersActive, notifier);
    }

    public void submit(final Notification notification) {
        CollectionU.add(notificationsToSend, notification);
    }

    public void doWork() {
        if (!CollectionU.isEmpty(notifiersActive) && !CollectionU.isEmpty(notificationsToSend)) {
            final Collection<Notifier> notifiers = CollectionU.copy(new ArrayList<>(), notifiersActive);
            final Collection<Notification> notifications = CollectionU.move(new ArrayList<>(), notificationsToSend);
            distribute(notifiers, notifications);
        }
    }

    private void distribute(final Collection<Notifier> notifiers, final Collection<Notification> notifications) {
        for (Notification notification : notifications) {
            for (Notifier notifier : notifiers) {
                logger.finest(String.format("[%s][%s]", notifier.toString(), notification.toString()));
                notifier.doNotify(notification);
            }
        }
    }
}
