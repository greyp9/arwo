package io.github.greyp9.arwo.core.date.test;

import io.github.greyp9.arwo.core.date.DateU;
import io.github.greyp9.arwo.core.date.DurationU;
import io.github.greyp9.arwo.core.date.XsdDateU;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

import java.util.Arrays;
import java.util.Date;
import java.util.stream.Stream;

public class DurationTest {

    @Test
    void testDurationZero() {
        final Date date = XsdDateU.fromXSDZ("2000-01-01T00:00:00.000Z");
        final String duration = DurationU.duration(date, date);
        Assertions.assertEquals(DurationU.Const.ZERO_SECONDS, duration);
    }

    @Test
    void testDurationOneMilli() {
        final Date dateEarlier = XsdDateU.fromXSDZ("2000-01-01T00:00:00.000Z");
        final Date dateLater = XsdDateU.fromXSDZ("2000-01-01T00:00:00.001Z");
        final String duration = DurationU.duration(dateEarlier, dateLater);
        Assertions.assertEquals("PT0.001S", duration);
    }

    @Test
    void testDurationOneSecond() {
        final Date dateEarlier = XsdDateU.fromXSDZ("2000-01-01T00:00:00.000Z");
        final Date dateLater = XsdDateU.fromXSDZ("2000-01-01T00:00:01.000Z");
        final String duration = DurationU.duration(dateEarlier, dateLater);
        Assertions.assertEquals("PT1S", duration);
    }

    @Test
    void testDurationFromISO8601() {
        Assertions.assertEquals(1, DurationU.toMillisP("PT0.001S"));
        Assertions.assertEquals(DurationU.Const.HUNDRED_MILLIS, DurationU.toMillisP("PT0.100S"));
        Assertions.assertEquals(DurationU.Const.ONE_SECOND_MILLIS, DurationU.toMillisP("PT1S"));
        Assertions.assertEquals(DurationU.Const.ONE_MINUTE_MILLIS, DurationU.toMillisP("PT1M"));
        Assertions.assertEquals(DurationU.Const.ONE_HOUR_MILLIS, DurationU.toMillisP("PT1H"));
    }

    static Stream<Arguments> dateStartOfInterval() {
        final Arguments[] arguments = {
                Arguments.arguments("2000-01-01T00:00:00.000Z", "P1Y", "2000-01-01T00:00:00.000Z"),
                Arguments.arguments("2000-01-15T00:00:00.000Z", "P1Y", "2000-01-01T00:00:00.000Z"),
                Arguments.arguments("2000-07-15T00:00:00.000Z", "P1Y", "2000-01-01T00:00:00.000Z"),
                Arguments.arguments("2001-01-01T00:00:00.000Z", "P2Y", "2000-01-01T00:00:00.000Z"),
                Arguments.arguments("2003-01-01T00:00:00.000Z", "P5Y", "2000-01-01T00:00:00.000Z"),

                Arguments.arguments("2000-01-01T00:00:00.000Z", "P1M", "2000-01-01T00:00:00.000Z"),
                Arguments.arguments("2000-01-15T00:00:00.000Z", "P1M", "2000-01-01T00:00:00.000Z"),
                Arguments.arguments("2000-07-15T00:00:00.000Z", "P1M", "2000-07-01T00:00:00.000Z"),
                Arguments.arguments("2001-02-15T00:00:00.000Z", "P2M", "2001-01-01T00:00:00.000Z"),
                Arguments.arguments("2002-06-15T00:00:00.000Z", "P6M", "2002-01-01T00:00:00.000Z"),

                Arguments.arguments("2000-01-01T00:00:00.000Z", "P1W", "1999-12-27T00:00:00.000Z"),
                Arguments.arguments("2000-01-01T00:00:00.000Z", "P7D", "1999-12-27T00:00:00.000Z"),
                Arguments.arguments("2000-02-01T00:00:00.000Z", "P14D", "2000-01-31T00:00:00.000Z"),
        };
        return Arrays.stream(arguments);
    }

    @ParameterizedTest
    @MethodSource("dateStartOfInterval")
    final void testStartOfInterval(final String date, final String duration, final String dateExpected) {
        final Date dateIn = XsdDateU.fromXSDZ(date);
        final Date dateOut = DurationU.startOfInterval(dateIn, DateU.Const.TZ_GMT, duration);
        Assertions.assertEquals(dateExpected, XsdDateU.toXSDZMillis(dateOut));
    }
}
