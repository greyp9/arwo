package io.github.greyp9.arwo.core.notify.core;

public final class Notification {
    private final String[] arguments;

    public Notification(final String... arguments) {
        this.arguments = arguments;
    }

    public String[] getArguments() {
        return arguments;
    }
}
