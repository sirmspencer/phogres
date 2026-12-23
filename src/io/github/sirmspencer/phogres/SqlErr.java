package io.github.sirmspencer.phogres;

import java.sql.SQLException;

/** sql exceptions carrying postgres sqlstate codes. thrown unchecked through lambdas, unwrapped at the jdbc edge */
public final class SqlErr extends RuntimeException {
    public final String state;

    private SqlErr(String state, String message) {
        super(message, null, false, false);
        this.state = state;
    }

    public static SqlErr of(String state, String fmt, Object... args) {
        return new SqlErr(state, "ERROR: " + (args.length == 0 ? fmt : String.format(fmt, args)));
    }

    public static SqlErr unsupported(String fmt, Object... args) {
        return new SqlErr("0A000", "ERROR: pg-tester does not support " + (args.length == 0 ? fmt : String.format(fmt, args)));
    }

    public SQLException toSql() {
        return new SQLException(getMessage(), state);
    }
}
