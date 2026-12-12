package io.github.greyp9.arwo.core.file.group;

import io.github.greyp9.arwo.core.date.DateU;
import io.github.greyp9.arwo.core.date.DurationU;
import io.github.greyp9.arwo.core.value.Value;

import java.io.File;
import java.io.IOException;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Date;
import java.util.Map;
import java.util.TreeMap;

public final class FileGrouper {
    private final String interval;
    private final Map<Date, Collection<File>> groupings;

    public FileGrouper(final String interval) throws IOException {
        Value.require(DurationU.toMillisP(interval) > 0, () -> new IOException(interval));
        this.interval = interval;
        this.groupings = new TreeMap<>();
    }

    public Map<Date, Collection<File>> getGroupings() {
        return groupings;
    }

    public void add(final File file) {
        final Date dateGroup = DurationU.startOfInterval(new Date(file.lastModified()), DateU.Const.TZ_GMT, interval);
        final Collection<File> grouping = groupings.computeIfAbsent(dateGroup, g -> new ArrayList<>());
        grouping.add(file);
    }
}
