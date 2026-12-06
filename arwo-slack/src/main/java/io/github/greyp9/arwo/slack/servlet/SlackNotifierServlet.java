package io.github.greyp9.arwo.slack.servlet;

import io.github.greyp9.arwo.core.naming.AppNaming;
import io.github.greyp9.arwo.core.notify.service.NotificationService;
import io.github.greyp9.arwo.core.value.Value;
import io.github.greyp9.arwo.slack.notify.SlackNotifier;

import javax.servlet.ServletConfig;
import javax.servlet.ServletException;

public class SlackNotifierServlet extends javax.servlet.http.HttpServlet {
    private transient NotificationService notificationService;

    @Override
    public final void init(final ServletConfig config) throws ServletException {
        super.init(config);
        final String notifier = getInitParameter("notifier");
        final String token = getInitParameter("token");
        final String channel = getInitParameter("channel");
        this.notificationService = Value.as(
                AppNaming.lookup(NotificationService.class.getName(), notifier), NotificationService.class);
        if (Value.isNotNull(this.notificationService, token, channel)) {
            notificationService.add(new SlackNotifier(token, channel));
        }
    }

    @Override
    public final void destroy() {
        super.destroy();
        notificationService = null;
    }
}
