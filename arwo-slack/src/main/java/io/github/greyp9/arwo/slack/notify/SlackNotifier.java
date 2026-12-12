package io.github.greyp9.arwo.slack.notify;

import com.slack.api.Slack;
import com.slack.api.methods.MethodsClient;
import com.slack.api.methods.SlackApiException;
import com.slack.api.methods.request.chat.ChatPostMessageRequest;
import com.slack.api.methods.response.chat.ChatPostMessageResponse;
import io.github.greyp9.arwo.app.core.lookup.AppLookup;
import io.github.greyp9.arwo.core.notify.core.Notification;
import io.github.greyp9.arwo.core.task.notify.Notifier;
import io.github.greyp9.arwo.core.util.PropertiesU;

import java.io.IOException;
import java.util.Arrays;
import java.util.logging.Logger;
import java.util.stream.Collectors;

public final class SlackNotifier implements Notifier {
    private final String token;
    private final String channel;

    public SlackNotifier(final String token, final String channel) {
        this.token = token;
        this.channel = channel;
    }

    @Override
    public void doNotify(final Notification notification) {
        final Logger logger = Logger.getLogger(getClass().getName());
        final String message = Arrays.stream(notification.getArguments())
                .map(s -> String.format("[%s]", s)).collect(Collectors.joining());
        try {
            final String tokenActor = PropertiesU.resolve(AppLookup.secureStore(), token);
            final MethodsClient client = Slack.getInstance().methods(tokenActor);
            final ChatPostMessageRequest request = ChatPostMessageRequest.builder()
                    .channel(channel).text(message).build();
            final ChatPostMessageResponse response = client.chatPostMessage(request);
            logger.fine(String.format("ChatPostMessage: SENT=%s", response.isOk()));
        } catch (IOException | SlackApiException e) {
            logger.info(e.getMessage());
        }
    }
}
