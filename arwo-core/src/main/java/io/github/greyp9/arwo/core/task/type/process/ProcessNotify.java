package io.github.greyp9.arwo.core.task.type.process;

import io.github.greyp9.arwo.core.notify.core.Notification;
import io.github.greyp9.arwo.core.notify.service.NotificationService;
import io.github.greyp9.arwo.core.task.core.TaskAction;

public class ProcessNotify implements TaskAction {

    private final ProcessTask task;
    private final NotificationService notificationService;

    public ProcessNotify(final ProcessTask task, final NotificationService notificationService) {
        this.task = task;
        this.notificationService = notificationService;
    }

    @Override
    public final void doAction() {
        notificationService.submit(new Notification(task.getName(), String.valueOf(task.getExitValue())));
    }
}
