package io.github.sirmspencer.phogres;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.sql.BatchUpdateException;
import java.sql.Connection;
import java.sql.DatabaseMetaData;
import java.sql.ParameterMetaData;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.ResultSetMetaData;
import java.sql.SQLException;
import java.sql.SQLFeatureNotSupportedException;
import java.sql.Savepoint;
import java.sql.Statement;
import java.sql.Timestamp;
import java.sql.Types;
import java.time.Instant;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.OffsetDateTime;
import java.time.ZoneOffset;
import java.time.temporal.ChronoUnit;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import javax.sql.DataSource;

/** public api: in-memory postgres-like databases exposed as javax.sql.DataSource */
public final class Phogres {
    private Phogres() {}

    /** a database: the committed db value, replaced as transactions commit */
    public static final class Database {
        final String name;
        volatile Db state = Db.EMPTY;
        final Object lock = new Object();

        Database(String name) { this.name = name; }
    }

    public static Database createDb() { return new Database("pg_tester"); }

    public static Database createDb(String name) { return new Database(name); }

    public static DataSource dataSource() { return dataSource(createDb()); }

    public static DataSource dataSource(Database db) { return new PgDataSource(db); }

    public static Connection connection(Database db) { return new PgConnection(db); }

    private static final ConcurrentHashMap<String, Database> REGISTRY = new ConcurrentHashMap<>();

    /** the database registered under name, created on first use */
    public static Database namedDb(String name) { return REGISTRY.computeIfAbsent(name, Database::new); }

    public static void resetDb(String name) {
        Database db = REGISTRY.get(name);
        if (db != null) synchronized (db.lock) { db.state = Db.EMPTY; }
    }

    public static void dropDb(String name) { REGISTRY.remove(name); }

    // restoring pg_dump scripts

    /** statements in a pg_dump script that change nothing a test can observe */
    private static final java.util.regex.Pattern RESTORE_IGNORED = java.util.regex.Pattern.compile(
        "(?is)(?:(?:create|alter|drop)\\s+database\\b.*"
            + "|(?!.*\\srename\\s)alter\\s+.*\\sowner\\s+to\\s+\\S+"
            + "|(?:grant|revoke|comment\\s+on|security\\s+label|alter\\s+default\\s+privileges)\\b.*"
            + "|(?:create|alter|drop)\\s+extension\\b.*"
            + "|(?:create|alter|drop)\\s+(?:role|user|group)\\b.*"
            + "|select\\s+(?:pg_catalog\\.)?set_config\\s*\\(.*"
            + "|alter\\s+table\\s+.*\\s(?:enable|disable|force|no\\s+force)\\s+row\\s+level\\s+security"
            + "|(?:create|alter|drop)\\s+policy\\b.*"
            + "|alter\\s+index\\s+.*\\sattach\\s+partition\\b.*)");

    /** routines pg-tester cannot run; calling one fails later with "does not exist" */
    private static final java.util.regex.Pattern RESTORE_ROUTINE = java.util.regex.Pattern.compile(
        "(?is)create\\s+(?:or\\s+replace\\s+)?(?:function|procedure|aggregate)\\b.*");

    private static final java.util.regex.Pattern RESTORE_TRIGGER = java.util.regex.Pattern.compile(
        "(?is)create\\s+(?:or\\s+replace\\s+)?(?:constraint\\s+)?(?:event\\s+)?trigger\\b.*");

    private static final java.util.regex.Pattern RESTORE_COPY = java.util.regex.Pattern.compile("(?is)copy\\s+.*\\sfrom\\s+stdin\\b.*");

    /** runs a plain pg_dump script (pg_dump --schema-only, or --inserts for data) on con.
     *  psql commands (\connect, \restrict) and statements that change nothing a test can
     *  observe (database settings, ownership, grants, comments, extensions, row security)
     *  are skipped. functions, procedures and aggregates are skipped because pg-tester cannot
     *  run them; triggers are skipped with a warning on stderr, since without them writes
     *  behave differently. a failing statement is named in the exception, with its line */
    public static void restore(Connection con, String dump) throws SQLException { restore(con, dump, null); }

    /** restore of the dump in the file at path, read as UTF-8. messages give the file and line */
    public static void restoreFile(Connection con, String path) throws SQLException {
        String dump;
        try { dump = java.nio.file.Files.readString(java.nio.file.Path.of(path)); }
        catch (java.io.IOException e) { throw new SQLException("pg-tester restore cannot read " + path + ": " + e, "58P01", e); }
        restore(con, dump, java.nio.file.Path.of(path).getFileName().toString());
    }

    /** restoreFile on a connection from ds, closed afterwards */
    public static void restoreFile(DataSource ds, String path) throws SQLException {
        try (Connection con = ds.getConnection()) { restoreFile(con, path); }
    }

    private static void restore(Connection con, String dump, String file) throws SQLException {
        // psql commands become blank lines, so lines keep their numbers
        StringBuilder sql = new StringBuilder();
        for (String line : dump.split("\n", -1)) sql.append(line.startsWith("\\") ? "" : line).append('\n');
        String text = sql.toString();
        List<Integer> starts = new java.util.ArrayList<>();
        List<String> stmts = Parser.splitStatements(text, starts);
        int line = 1, pos = 0;
        try (Statement st = con.createStatement()) {
            for (int k = 0; k < stmts.size(); k++) {
                String stmt = stmts.get(k);
                for (int start = starts.get(k); pos < start; pos++) if (text.charAt(pos) == '\n') line++;
                String at = file != null ? file + ":" + line : "line " + line;
                if (RESTORE_IGNORED.matcher(stmt).matches()) continue;
                if (RESTORE_ROUTINE.matcher(stmt).matches()) {
                    if (DEBUG) System.err.println("pg-tester restore: skipped at " + at + ": " + firstLine(stmt));
                    continue;
                }
                if (RESTORE_TRIGGER.matcher(stmt).matches()) {
                    System.err.println("pg-tester restore: skipped a trigger at " + at + ", pg-tester cannot run it: " + firstLine(stmt));
                    continue;
                }
                if (RESTORE_COPY.matcher(stmt).matches())
                    throw new SQLException("pg-tester restore does not read COPY data; dump with --schema-only or --inserts\n  at " + at + ": " + firstLine(stmt), "0A000");
                try {
                    st.execute(stmt);
                } catch (SQLException e) {
                    throw new SQLException(e.getMessage() + "\n  at " + at + "\n  in: " + stmt, e.getSQLState(), e);
                }
            }
        }
    }

    /** restore on a connection from ds, closed afterwards */
    public static void restore(DataSource ds, String dump) throws SQLException {
        try (Connection con = ds.getConnection()) { restore(con, dump); }
    }

    private static String firstLine(String s) {
        String t = s.strip().replaceAll("\\s+", " ");
        return t.length() > 120 ? t.substring(0, 120) + "..." : t;
    }

    // urls

    public static final String URL_PREFIX = "jdbc:pg-tester";

    static boolean acceptsUrl(String url) {
        return url != null && (url.equals(URL_PREFIX) || url.startsWith(URL_PREFIX + ":"));
    }

    /** jdbc:pg-tester:<name>[?...] names a shared database; jdbc:pg-tester: alone is a fresh one */
    static Database urlDb(String url) {
        if (!acceptsUrl(url)) return null;
        String name = url.substring(URL_PREFIX.length()).replaceFirst("^:", "").replaceFirst("\\?.*$", "");
        return name.isBlank() ? createDb() : namedDb(name);
    }

    public static final class PgDriver implements java.sql.Driver {
        public Connection connect(String url, java.util.Properties info) {
            Database db = urlDb(url);
            return db == null ? null : new PgConnection(db);
        }
        public boolean acceptsURL(String url) { return acceptsUrl(url); }
        public java.sql.DriverPropertyInfo[] getPropertyInfo(String url, java.util.Properties info) { return new java.sql.DriverPropertyInfo[0]; }
        public int getMajorVersion() { return 0; }
        public int getMinorVersion() { return 1; }
        public boolean jdbcCompliant() { return false; }
        public java.util.logging.Logger getParentLogger() throws SQLFeatureNotSupportedException { throw new SQLFeatureNotSupportedException(); }
    }

    public static final PgDriver DRIVER = new PgDriver();

    static {
        try { java.sql.DriverManager.registerDriver(DRIVER); } catch (SQLException e) { throw new ExceptionInInitializerError(e); }
    }

    // values

    static Timestamp nowTs() { return Timestamp.from(Instant.now().truncatedTo(ChronoUnit.MICROS)); }

    static <T> T unwrap(Object obj, Class<T> iface) throws SQLException {
        if (iface.isInstance(obj)) return iface.cast(obj);
        throw new SQLException("Cannot unwrap to " + iface.getName());
    }

    // values pgjdbc represents with its own classes, used through reflection when the application has them

    static final Class<?> PG_OBJECT = classOrNull("org.postgresql.util.PGobject");
    static final Class<?> PG_INTERVAL = classOrNull("org.postgresql.util.PGInterval");

    static Class<?> classOrNull(String n) {
        try { return Class.forName(n); } catch (ClassNotFoundException e) { return null; }
    }

    static Object call(Object o, String method, Object... args) {
        try {
            for (java.lang.reflect.Method m : o.getClass().getMethods())
                if (m.getName().equals(method) && m.getParameterCount() == args.length) return m.invoke(o, args);
            throw new IllegalArgumentException(method);
        } catch (ReflectiveOperationException e) {
            throw new RuntimeException(e);
        }
    }

    static Object pgObject(Type kind, String text) {
        if (PG_OBJECT == null) return text;
        try {
            Object o = PG_OBJECT.getConstructor().newInstance();
            call(o, "setType", kind.udtName);
            call(o, "setValue", text);
            return o;
        } catch (ReflectiveOperationException e) {
            throw new RuntimeException(e);
        }
    }

    static Object pgInterval(Interval v) {
        if (PG_INTERVAL == null) return v.text();
        long hour = 3600L * 1000000L;
        try {
            return PG_INTERVAL.getConstructor(int.class, int.class, int.class, int.class, int.class, double.class)
                .newInstance((int) (v.months / 12), (int) (v.months % 12), (int) v.days, (int) (v.micros / hour),
                    (int) ((v.micros % hour) / 60000000L), (v.micros % 60000000L) / 1e6);
        } catch (ReflectiveOperationException e) {
            throw new RuntimeException(e);
        }
    }

    /** the object getObject returns for a stored value of type t */
    static Object jdbcObject(Type t, Object v) {
        if (v == null) return null;
        if (t.isArray()) return PgArray.of(t.elem, (List<Object>) v);
        if (t == Type.JSON || t == Type.JSONB) return pgObject(t, ((Json) v).text());
        if (t == Type.INTERVAL) return pgInterval((Interval) v);
        if (t == Type.TSVECTOR || t == Type.TSQUERY) return pgObject(t, v.toString());
        if (t == Type.BYTEA) return ((Bytes) v).bytes();
        return v;
    }

    /** converts what an application binds into a stored value */
    static Object paramValue(Object v) throws SQLException {
        if (v == null) return null;
        if (PG_OBJECT != null && PG_OBJECT.isInstance(v)) {
            String kind = (String) call(v, "getType");
            String text = (String) call(v, "getValue");
            if (text == null) return null;
            if (PG_INTERVAL != null && PG_INTERVAL.isInstance(v))
                return Interval.parse(call(v, "getYears") + " years " + call(v, "getMonths") + " mons " + call(v, "getDays") + " days "
                    + call(v, "getHours") + " hours " + call(v, "getMinutes") + " minutes "
                    + BigDecimal.valueOf((Double) call(v, "getSeconds")).toPlainString() + " seconds");
            if ("json".equals(kind)) return Json.parse(Type.JSON, text);
            if ("jsonb".equals(kind)) return Json.parse(Type.JSONB, text);
            if ("tsvector".equals(kind)) return Values.coerce(text, Type.TSVECTOR, null);
            if ("tsquery".equals(kind)) return Values.coerce(text, Type.TSQUERY, null);
            return text;
        }
        if (v instanceof java.sql.Array a) {
            Type elem = Type.NAMES.getOrDefault(a.getBaseTypeName().toLowerCase(), Type.TEXT);
            List<Object> vs = new ArrayList<>();
            for (Object x : (Object[]) a.getArray()) vs.add(paramValue(x));
            return Values.coerce(vs, Type.arrayOf(elem), null);
        }
        if (v instanceof byte[] b) return Bytes.of(b);
        // pgjdbc can't send these without an explicit type
        if (v instanceof java.time.Instant || v instanceof java.time.ZonedDateTime)
            throw new SQLException("Can't infer the SQL type to use for an instance of " + v.getClass().getName()
                + ". Use setObject() with an explicit Types value to specify the type to use.", "07006");
        if (v.getClass().isArray()) {
            List<Object> vs = new ArrayList<>();
            int n = java.lang.reflect.Array.getLength(v);
            for (int i = 0; i < n; i++) vs.add(paramValue(java.lang.reflect.Array.get(v, i)));
            return vs;
        }
        return v;
    }

    static SQLException sql(SqlErr e) { return e.toSql(); }

    /** PG_TESTER_DEBUG=true prints each failing statement's sql to stderr. parameter
     *  values are left out, since they may hold real data */
    static final boolean DEBUG = Set.of("true", "1").contains(String.valueOf(System.getenv("PG_TESTER_DEBUG")).toLowerCase());

    interface SqlCall<T> { T call() throws SQLException; }

    /** f's result; with DEBUG on, a failure also prints the sql that caused it */
    static <T> T logged(String sql, SqlCall<T> f) throws SQLException {
        try {
            return f.call();
        } catch (SQLException e) {
            if (DEBUG) logFailure(sql, e);
            throw e;
        }
    }

    static void logFailure(String sql, SQLException e) {
        System.err.println("pg-tester: " + e.getSQLState() + " " + e.getMessage() + "\n  sql: " + sql);
    }

    // arrays

    /** a java.sql.Array holding stored values */
    public static final class PgArray implements java.sql.Array {
        final Type elem;
        final List<Object> values;

        PgArray(Type elem, List<Object> values) { this.elem = elem; this.values = values; }

        /** whether pgjdbc is on the classpath, so arrays can be pgjdbc PgArray instances */
        static final boolean PGJDBC = classExists("org.postgresql.jdbc.PgArray");

        private static boolean classExists(String name) {
            try { Class.forName(name, false, PgArray.class.getClassLoader()); return true; } catch (ClassNotFoundException | LinkageError e) { return false; }
        }

        /** the array getObject and createArrayOf return: a pgjdbc PgArray when pgjdbc is
         *  present, as code written against pgjdbc expects */
        static java.sql.Array of(Type elem, List<Object> values) {
            PgArray a = new PgArray(elem, values);
            if (!PGJDBC) return a;
            try { return new PgjdbcArray(a); } catch (SQLException e) { throw new RuntimeException(e); }
        }

        Object javaArray(List<?> vs) {
            boolean nested = false;
            for (Object v : vs) if (v instanceof List) nested = true;
            Class<?> cls;
            try { cls = nested ? Object.class : Class.forName(elem.className); } catch (ClassNotFoundException e) { cls = Object.class; }
            Object[] a = (Object[]) java.lang.reflect.Array.newInstance(cls, vs.size());
            for (int i = 0; i < a.length; i++) {
                Object v = vs.get(i);
                a[i] = v instanceof List<?> l ? javaArray(l) : v instanceof Bytes b ? b.bytes() : v;
            }
            return a;
        }

        public String getBaseTypeName() { return elem.udtName; }
        public int getBaseType() { return elem.sqlType; }
        public Object getArray() { return javaArray(values); }
        public Object getArray(Map<String, Class<?>> m) { return javaArray(values); }
        public Object getArray(long index, int n) { return javaArray(values.subList((int) index - 1, (int) Math.min(values.size(), index - 1 + n))); }
        public Object getArray(long index, int n, Map<String, Class<?>> m) { return getArray(index, n); }
        public ResultSet getResultSet() throws SQLException { throw Stubs.unsupported("getResultSet"); }
        public ResultSet getResultSet(Map<String, Class<?>> m) throws SQLException { throw Stubs.unsupported("getResultSet"); }
        public ResultSet getResultSet(long index, int count) throws SQLException { throw Stubs.unsupported("getResultSet"); }
        public ResultSet getResultSet(long index, int count, Map<String, Class<?>> m) throws SQLException { throw Stubs.unsupported("getResultSet"); }
        public void free() {}
        @Override public String toString() { return Values.textForm(values); }
    }

    // result sets

    public static final class Meta extends ResultMetaStub {
        final Result r;

        Meta(Result r) { this.r = r; }

        Type type(int i) { return r.types.get(i - 1); }

        public int getColumnCount() { return r.labels.size(); }
        public String getColumnLabel(int i) { return r.labels.get(i - 1); }
        public String getColumnName(int i) { return r.labels.get(i - 1); }
        public String getTableName(int i) { String t = r.tables.get(i - 1); return t == null ? "" : t; }
        public String getSchemaName(int i) { return ""; }
        public String getCatalogName(int i) { return ""; }
        public int getColumnType(int i) { return type(i).sqlType; }
        public String getColumnTypeName(int i) { return type(i).udtName; }
        public String getColumnClassName(int i) { return type(i).className; }
        public int isNullable(int i) { return ResultSetMetaData.columnNullableUnknown; }
        public boolean isAutoIncrement(int i) { return false; }
        public boolean isCaseSensitive(int i) { return true; }
        public boolean isSearchable(int i) { return true; }
        public boolean isCurrency(int i) { return false; }
        public boolean isSigned(int i) { return "numeric".equals(type(i).category); }
        public boolean isReadOnly(int i) { return false; }
        public boolean isWritable(int i) { return true; }
        public boolean isDefinitelyWritable(int i) { return false; }
        public int getPrecision(int i) { return 0; }
        public int getScale(int i) { return 0; }
        public int getColumnDisplaySize(int i) { return Integer.MAX_VALUE; }
        public <T> T unwrap(Class<T> iface) throws SQLException { return Phogres.unwrap(this, iface); }
        public boolean isWrapperFor(Class<?> iface) { return iface.isInstance(this); }
    }

    static Object convertTo(Object v, Type t, Class<?> cls) throws SQLException {
        if (v == null) return null;
        if (cls.isInstance(v)) return v;
        // like pgjdbc, local dates and times come only from date and timestamp columns
        if (cls == LocalDateTime.class || cls == LocalDate.class) {
            if (v instanceof Timestamp ts && t != Type.TIMESTAMPTZ)
                return cls == LocalDate.class ? ts.toLocalDateTime().toLocalDate() : ts.toLocalDateTime();
            if (v instanceof java.sql.Date d && cls == LocalDate.class) return d.toLocalDate();
            throw new SQLException("conversion to " + cls + " from " + t + " not supported", "42821");
        }
        if (cls == OffsetDateTime.class) return ((Timestamp) v).toInstant().atOffset(ZoneOffset.UTC);
        if (cls == Instant.class) return ((Timestamp) v).toInstant();
        if (cls == String.class) return String.valueOf(v);
        throw new SQLException("conversion to " + cls.getName() + " from " + v.getClass().getName() + " not supported", "22023");
    }

    public static final class PgResultSet extends ResultSetStub {
        final Statement stmt;
        final Result r;
        final List<Object[]> rows;
        final int n, width;
        int pos = -1;
        boolean closed, wasNull;
        final Meta meta;
        Map<String, Integer> labels;
        final boolean[] converted;

        PgResultSet(Statement stmt, Result r) {
            this.stmt = stmt;
            this.r = r;
            this.rows = r.rows;
            this.n = rows.size();
            this.width = r.labels.size();
            this.meta = new Meta(r);
            this.converted = new boolean[width];
            // arrays, json and intervals convert to the objects pgjdbc returns
            for (int i = 0; i < width; i++) {
                Type t = r.types.get(i);
                converted[i] = t == Type.JSON || t == Type.JSONB || t == Type.INTERVAL || t == Type.TSVECTOR || t == Type.TSQUERY || t == Type.BYTEA || t.isArray();
            }
        }

        Object value(int i) throws SQLException {
            if (pos < 0 || pos >= n) throw new SQLException("ResultSet not positioned properly, perhaps you need to call next.", "24000");
            if (i < 1 || i > width) throw new SQLException(String.format("The column index is out of range: %d, number of columns: %d.", i, width), "22023");
            Object v = rows.get(pos)[i - 1];
            wasNull = v == null;
            return v;
        }

        int col(String label) throws SQLException {
            if (labels == null) {
                Map<String, Integer> m = new HashMap<>();
                for (int i = 0; i < width; i++) m.putIfAbsent(r.labels.get(i).toLowerCase(), i + 1);
                labels = m;
            }
            Integer i = labels.get(label.toLowerCase());
            if (i == null) throw new SQLException(String.format("The column name %s was not found in this ResultSet.", label), "42703");
            return i;
        }

        Object object(int i) throws SQLException {
            Object v = value(i);
            return converted[i - 1] ? jdbcObject(r.types.get(i - 1), v) : v;
        }

        String text(int i) throws SQLException {
            Object v = value(i);
            return v == null ? null : v instanceof String s ? s : Functions.text(v, r.types.get(i - 1));
        }

        static SQLException badValue(String type, Object v) {
            return new SQLException("Bad value for type " + type + " : " + v, "22003");
        }

        /** v as a whole number in [min, max]; like pgjdbc, text is parsed and fractions truncate */
        static long whole(Object v, String type, long min, long max) throws SQLException {
            if (v == null) return 0;
            if (v instanceof Integer || v instanceof Long || v instanceof Short) {
                long x = ((Number) v).longValue();
                if (x >= min && x <= max) return x;
                throw badValue(type, v);
            }
            BigInteger x;
            try { x = (v instanceof String s ? new BigDecimal(s.trim()) : big(v)).toBigInteger(); }
            catch (NumberFormatException e) { throw badValue(type, v); }
            if (x.compareTo(BigInteger.valueOf(min)) < 0 || x.compareTo(BigInteger.valueOf(max)) > 0) throw badValue(type, v);
            return x.longValue();
        }

        static double dbl(Object v, String type) throws SQLException {
            if (v == null) return 0;
            if (v instanceof Number x) return x.doubleValue();
            try { return Double.parseDouble(String.valueOf(v).trim()); }
            catch (NumberFormatException e) { throw badValue(type, v); }
        }

        static final Set<String> TRUE_TEXT = Set.of("1", "true", "t", "yes", "y", "on");
        static final Set<String> FALSE_TEXT = Set.of("0", "false", "f", "no", "n", "off");

        /** booleans, or text pgjdbc reads as one */
        boolean bool(int i) throws SQLException {
            Object v = value(i);
            if (v == null) return false;
            if (v instanceof Boolean b) return b;
            String s = text(i), key = s.trim().toLowerCase();
            if (TRUE_TEXT.contains(key)) return true;
            if (FALSE_TEXT.contains(key)) return false;
            throw new SQLException("Cannot cast to boolean: \"" + s + "\"", "42846");
        }

        /** timestamps, dates as midnight, or text parsed as pgjdbc does */
        Timestamp timestamp(int i) throws SQLException {
            Object v = value(i);
            if (v == null || v instanceof Timestamp) return (Timestamp) v;
            if (v instanceof java.sql.Date d) return new Timestamp(d.getTime());
            try { return (Timestamp) Values.coerce(String.valueOf(v).trim(), Type.TIMESTAMPTZ, null); }
            catch (SqlErr e) { throw new SQLException("Bad value for type timestamp/date/time: " + v, "22007"); }
        }

        java.sql.Date date(int i) throws SQLException {
            Object v = value(i);
            if (v == null || v instanceof java.sql.Date) return (java.sql.Date) v;
            return java.sql.Date.valueOf(timestamp(i).toLocalDateTime().toLocalDate());
        }

        static BigDecimal big(Object v) {
            if (v == null) return null;
            if (v instanceof BigDecimal b) return b;
            if (v instanceof Double || v instanceof Float) return BigDecimal.valueOf(((Number) v).doubleValue());
            if (v instanceof BigInteger b) return new BigDecimal(b);
            if (v instanceof Number x) return BigDecimal.valueOf(x.longValue());
            return new BigDecimal(String.valueOf(v));
        }

        public boolean next() { if (pos < n) return ++pos < n; return false; }
        public void close() { closed = true; }
        public boolean isClosed() { return closed; }
        public boolean wasNull() { return wasNull; }
        public ResultSetMetaData getMetaData() { return meta; }
        public Statement getStatement() { return stmt; }
        public int findColumn(String label) throws SQLException { return col(label); }
        public int getRow() { return pos > -1 && pos < n ? pos + 1 : 0; }
        public boolean isBeforeFirst() { return n > 0 && pos == -1; }
        public boolean isAfterLast() { return n > 0 && pos >= n; }
        public int getType() { return ResultSet.TYPE_FORWARD_ONLY; }
        public int getConcurrency() { return ResultSet.CONCUR_READ_ONLY; }
        public int getHoldability() { return ResultSet.HOLD_CURSORS_OVER_COMMIT; }
        public int getFetchSize() { return 0; }
        public void setFetchSize(int x) {}
        public java.sql.SQLWarning getWarnings() { return null; }
        public void clearWarnings() {}
        public Object getObject(int i) throws SQLException { return object(i); }
        public Object getObject(String l) throws SQLException { return object(col(l)); }
        @SuppressWarnings("unchecked")
        public <T> T getObject(int i, Class<T> cls) throws SQLException { return (T) convertTo(object(i), r.types.get(i - 1), cls); }
        @SuppressWarnings("unchecked")
        public <T> T getObject(String l, Class<T> cls) throws SQLException { return getObject(col(l), cls); }
        public String getString(int i) throws SQLException { return text(i); }
        public String getString(String l) throws SQLException { return text(col(l)); }
        /** bytea bytes; other types give their text's bytes, as pgjdbc does */
        public byte[] getBytes(int i) throws SQLException {
            Object v = value(i);
            if (v == null) return null;
            if (v instanceof Bytes b) return b.bytes();
            return text(i).getBytes(java.nio.charset.StandardCharsets.UTF_8);
        }
        public byte[] getBytes(String l) throws SQLException { return getBytes(col(l)); }
        public java.sql.Array getArray(int i) throws SQLException { return (java.sql.Array) object(i); }
        public java.sql.Array getArray(String l) throws SQLException { return (java.sql.Array) object(col(l)); }
        public byte getByte(int i) throws SQLException { return (byte) whole(value(i), "byte", Byte.MIN_VALUE, Byte.MAX_VALUE); }
        public byte getByte(String l) throws SQLException { return getByte(col(l)); }
        public short getShort(int i) throws SQLException { return (short) whole(value(i), "short", Short.MIN_VALUE, Short.MAX_VALUE); }
        public short getShort(String l) throws SQLException { return getShort(col(l)); }
        public int getInt(int i) throws SQLException { return (int) whole(value(i), "int", Integer.MIN_VALUE, Integer.MAX_VALUE); }
        public int getInt(String l) throws SQLException { return getInt(col(l)); }
        public long getLong(int i) throws SQLException { return whole(value(i), "long", Long.MIN_VALUE, Long.MAX_VALUE); }
        public long getLong(String l) throws SQLException { return getLong(col(l)); }
        public float getFloat(int i) throws SQLException { return (float) dbl(value(i), "float"); }
        public float getFloat(String l) throws SQLException { return getFloat(col(l)); }
        public double getDouble(int i) throws SQLException { return dbl(value(i), "double"); }
        public double getDouble(String l) throws SQLException { return getDouble(col(l)); }
        public boolean getBoolean(int i) throws SQLException { return bool(i); }
        public boolean getBoolean(String l) throws SQLException { return bool(col(l)); }
        public BigDecimal getBigDecimal(int i) throws SQLException { return big(value(i)); }
        public BigDecimal getBigDecimal(String l) throws SQLException { return big(value(col(l))); }
        public Timestamp getTimestamp(int i) throws SQLException { return timestamp(i); }
        public Timestamp getTimestamp(String l) throws SQLException { return timestamp(col(l)); }
        public java.sql.Date getDate(int i) throws SQLException { return date(i); }
        public java.sql.Date getDate(String l) throws SQLException { return date(col(l)); }
        public <T> T unwrap(Class<T> iface) throws SQLException { return Phogres.unwrap(this, iface); }
        public boolean isWrapperFor(Class<?> iface) { return iface.isInstance(this); }
    }

    // connections and transactions

    record SavedPoint(String name, Db tx, Db base, List<String> path, List<String> localPath) {}

    interface Work<T> { Done<T> run(Db db, Timestamp now); }

    record Done<T>(Db db, T value) {}

    static final Set<String> CONTROL_OPS = Set.of("begin", "commit", "rollback", "savepoint", "release", "rollback-to", "set", "set-path");
    static final Set<String> DML = Set.of("insert", "update", "delete");

    public static final class PgConnection extends ConnectionStub {
        final Database db;
        boolean autoCommit = true, closed, aborted, explicit;
        List<SavedPoint> savepoints = new ArrayList<>();
        final Session session = new Session();
        Db tx, base;
        Timestamp txNow;
        int savepointIds;

        PgConnection(Database db) { this.db = db; }

        /** starts the connection's working copy on first use. base is the committed db it started from */
        void ensureTx() {
            if (tx == null) {
                Db committed = db.state;
                tx = committed;
                base = committed;
                txNow = nowTs();
            }
        }

        /** read committed: a transaction's next statement sees what others committed since it began */
        void rebase() {
            Db committed = db.state;
            if (base != committed) {
                Db merged;
                synchronized (db.lock) { merged = Engine.mergeDb(base, tx, committed); }
                tx = merged;
                base = committed;
            }
        }

        boolean inTransaction() { return !autoCommit || explicit; }

        void endTx() {
            tx = null; base = null; txNow = null; aborted = false; explicit = false; savepoints = new ArrayList<>();
        }

        /** SET LOCAL ends with the transaction; a rollback also undoes SET */
        void endSettings(boolean rolledBack) {
            if (rolledBack && session.txSaved) session.path = session.txPath;
            session.localPath = null;
            session.txSaved = false;
            session.txPath = null;
        }

        synchronized void rollbackTx() {
            endSettings(true);
            endTx();
        }

        /** applies the transaction's changes on top of whatever committed since it began */
        synchronized void commitTx() {
            boolean wasAborted = aborted;
            try {
                synchronized (db.lock) {
                    if (tx != null && !aborted) db.state = Engine.mergeDb(base, tx, db.state);
                }
            } finally {
                endSettings(wasAborted);
                endTx();
            }
        }

        /** SET search_path. inside a transaction the value before the first SET is kept for rollback */
        void setPath(M stmt) {
            boolean local = stmt.b("local");
            List<String> path = stmt.has("path") ? stmt.<String>l("path") : Names.DEFAULT_PATH;
            if (inTransaction()) {
                if (aborted) throw SqlErr.of("25P02", "current transaction is aborted, commands ignored until end of transaction block");
                if (!session.txSaved) { session.txSaved = true; session.txPath = session.path; }
                if (local) session.localPath = path;
                else { session.path = path; session.localPath = null; }
            } else if (!local) {
                // SET LOCAL outside a transaction only warns
                session.path = path;
            }
        }

        int savepointIndex(String name) {
            for (int i = savepoints.size() - 1; i >= 0; i--) if (name.equals(savepoints.get(i).name())) return i;
            aborted = true;
            throw SqlErr.of("3B001", "savepoint \"%s\" does not exist", name);
        }

        synchronized void savepoint(String name) {
            if (!inTransaction()) throw SqlErr.of("25P01", "SAVEPOINT can only be used in transaction blocks");
            if (aborted) throw SqlErr.of("25P02", "current transaction is aborted, commands ignored until end of transaction block");
            ensureTx();
            savepoints.add(new SavedPoint(name, tx, base, session.path, session.localPath));
        }

        synchronized void rollbackTo(String name) {
            if (!inTransaction()) throw SqlErr.of("25P01", "ROLLBACK TO SAVEPOINT can only be used in transaction blocks");
            int i = savepointIndex(name);
            SavedPoint sp = savepoints.get(i);
            tx = sp.tx();
            base = sp.base();
            session.path = sp.path();
            session.localPath = sp.localPath();
            savepoints = new ArrayList<>(savepoints.subList(0, i + 1));
            aborted = false;
        }

        synchronized void release(String name) {
            if (!inTransaction()) throw SqlErr.of("25P01", "RELEASE SAVEPOINT can only be used in transaction blocks");
            if (aborted) throw SqlErr.of("25P02", "current transaction is aborted, commands ignored until end of transaction block");
            int i = savepointIndex(name);
            savepoints = new ArrayList<>(savepoints.subList(0, i));
        }

        /** transaction control written as sql */
        synchronized void control(M stmt) {
            if (closed) throw SqlErr.of("08003", "This connection has been closed.");
            switch (stmt.s("op")) {
                // begin inside a transaction only warns in postgres
                case "begin": if (!inTransaction()) explicit = true; break;
                case "commit": commitTx(); break;
                case "rollback": rollbackTx(); break;
                case "set-path": setPath(stmt); break;
                case "savepoint": savepoint(stmt.s("name")); break;
                case "release": release(stmt.s("name")); break;
                case "rollback-to": rollbackTo(stmt.s("name")); break;
                default: break;
            }
        }

        /** autocommit work applies to the shared db atomically; inside a transaction it applies to the working copy.
         *  synchronized like pgjdbc, which runs one statement at a time per connection, so threads sharing it lose no work */
        synchronized <T> T runWork(Work<T> work) {
            if (closed) throw SqlErr.of("08003", "This connection has been closed.");
            if (autoCommit && !explicit) {
                synchronized (db.lock) {
                    Done<T> d = work.run(db.state, nowTs());
                    db.state = d.db();
                    return d.value();
                }
            }
            if (aborted) throw SqlErr.of("25P02", "current transaction is aborted, commands ignored until end of transaction block");
            ensureTx();
            try {
                rebase();
                Done<T> d = work.run(tx, txNow);
                tx = d.db();
                return d.value();
            } catch (SqlErr | BatchFailure e) {
                aborted = true;
                throw e;
            }
        }

        void checkSavepoints() throws SQLException {
            if (closed) throw new SQLException("This connection has been closed.", "08003");
            if (autoCommit) throw new SQLException("Cannot establish a savepoint in auto-commit mode.", "25P01");
        }

        public PreparedStatement prepareStatement(String sql) throws SQLException { return new PgStatement(this, sql, null); }
        public PreparedStatement prepareStatement(String sql, int keys) throws SQLException {
            return new PgStatement(this, sql, keys == Statement.RETURN_GENERATED_KEYS ? Boolean.TRUE : null);
        }
        public PreparedStatement prepareStatement(String sql, String[] cols) throws SQLException { return new PgStatement(this, sql, List.of(cols)); }
        public PreparedStatement prepareStatement(String sql, int a, int b) throws SQLException { return new PgStatement(this, sql, null); }
        public PreparedStatement prepareStatement(String sql, int a, int b, int c) throws SQLException { return new PgStatement(this, sql, null); }
        public Statement createStatement() throws SQLException { return new PgStatement(this, null, null); }
        public Statement createStatement(int a, int b) throws SQLException { return new PgStatement(this, null, null); }

        public java.sql.Array createArrayOf(String typeName, Object[] elements) throws SQLException {
            Type elem = Type.NAMES.get(typeName.toLowerCase());
            if (elem == null) throw new SQLException("Unable to find server array type for provided name " + typeName + ".", "42704");
            List<Object> vs = new ArrayList<>();
            for (Object e : elements) vs.add(paramValue(e));
            try { return PgArray.of(elem, (List<Object>) Values.coerce(vs, Type.arrayOf(elem), null)); }
            catch (SqlErr e) { throw sql(e); }
        }

        public boolean getAutoCommit() { return autoCommit; }
        public synchronized void setAutoCommit(boolean v) throws SQLException {
            try { if (v && !autoCommit) commitTx(); } catch (SqlErr e) { throw sql(e); }
            autoCommit = v;
        }
        public void commit() throws SQLException { try { commitTx(); } catch (SqlErr e) { throw sql(e); } }
        public void rollback() { rollbackTx(); }
        public Savepoint setSavepoint() throws SQLException {
            checkSavepoints();
            int id = ++savepointIds;
            try { savepoint("JDBC_SAVEPOINT_" + id); } catch (SqlErr e) { throw sql(e); }
            return new PgSavepoint(id, null);
        }
        public Savepoint setSavepoint(String name) throws SQLException {
            checkSavepoints();
            try { savepoint(name); } catch (SqlErr e) { throw sql(e); }
            return new PgSavepoint(null, name);
        }
        public void rollback(Savepoint sp) throws SQLException {
            checkSavepoints();
            try { rollbackTo(savepointName(sp)); } catch (SqlErr e) { throw sql(e); }
        }
        public void releaseSavepoint(Savepoint sp) throws SQLException {
            checkSavepoints();
            try { release(savepointName(sp)); } catch (SqlErr e) { throw sql(e); }
        }
        public synchronized void close() { endTx(); closed = true; }
        public boolean isClosed() { return closed; }
        public boolean isValid(int t) { return !closed; }
        public int getTransactionIsolation() { return Connection.TRANSACTION_READ_COMMITTED; }
        public void setTransactionIsolation(int l) {}
        public boolean isReadOnly() { return false; }
        public void setReadOnly(boolean b) {}
        public int getHoldability() { return ResultSet.HOLD_CURSORS_OVER_COMMIT; }
        public void setHoldability(int h) {}
        public DatabaseMetaData getMetaData() { return new PgMetaData(this); }
        public String getSchema() throws SQLException {
            try (PreparedStatement ps = prepareStatement("select current_schema()"); ResultSet rs = ps.executeQuery()) {
                return rs.next() ? rs.getString(1) : null;
            }
        }
        public void setSchema(String s) throws SQLException {
            try (PreparedStatement ps = prepareStatement("set search_path to " + Names.quoteIdent(s))) { ps.execute(); }
        }
        public String getCatalog() { return db.name; }
        public void setCatalog(String c) {}
        public String nativeSQL(String sql) { return sql; }
        public java.sql.SQLWarning getWarnings() { return null; }
        public void clearWarnings() {}
        public <T> T unwrap(Class<T> iface) throws SQLException { return Phogres.unwrap(this, iface); }
        public boolean isWrapperFor(Class<?> iface) { return iface.isInstance(this); }
    }

    record PgSavepoint(Integer id, String name) implements Savepoint {
        public int getSavepointId() throws SQLException {
            if (id == null) throw new SQLException("Cannot retrieve the id of a named savepoint.", "25000");
            return id;
        }
        public String getSavepointName() throws SQLException {
            if (name == null) throw new SQLException("Cannot retrieve the name of an unnamed savepoint.", "25000");
            return name;
        }
    }

    static String savepointName(Savepoint sp) throws SQLException {
        try { return sp.getSavepointName(); } catch (SQLException e) { return "JDBC_SAVEPOINT_" + sp.getSavepointId(); }
    }

    // statements

    /** what one statement produced */
    static final class Res {
        ResultSet rs, keys;
        long updateCount = -1;
        List<Res> more = List.of();
    }

    record BatchEntry(String sql, M stmt, Object[] params, Map<Integer, Type> untyped) {}

    public static final class PgStatement extends StatementStub {
        final PgConnection conn;
        final String sql;
        final M prepared;
        final Object returnKeys;
        Object[] params;
        boolean[] set;
        Map<Integer, Type> untyped = new HashMap<>();
        Res current = new Res();
        boolean closed;
        List<BatchEntry> batch = new ArrayList<>();

        PgStatement(PgConnection conn, String sql, Object returnKeys) throws SQLException {
            this.conn = conn;
            this.sql = sql;
            this.returnKeys = returnKeys;
            this.prepared = sql == null ? null : logged(sql, () -> parse(sql));
            int n = prepared == null ? 0 : paramCount(prepared);
            params = new Object[n + 1];
            set = new boolean[n + 1];
        }

        static int paramCount(M stmt) {
            Object n = stmt.get("param-count");
            return n == null ? 0 : ((Number) n).intValue();
        }

        void checkOpen() throws SQLException {
            if (closed) throw new SQLException("This statement has been closed.", "55000");
        }

        void closeRs() throws SQLException {
            if (current.rs != null) current.rs.close();
        }

        void setParam(int i, Object v) throws SQLException {
            checkOpen();
            int count = params.length - 1;
            if (i < 1 || i > count) throw new SQLException(String.format("The column index is out of range: %d, number of columns: %d.", i, count), "22023");
            Object pv = paramValue(v);
            // rejects classes pgjdbc can't send
            try { Values.valueType(pv); } catch (SqlErr e) { throw sql(e); }
            untyped.remove(i);
            params[i] = pv;
            set[i] = true;
        }

        void setOther(int i, Object v) throws SQLException {
            setParam(i, v == null ? null : v.toString());
            if (v != null) untyped.put(i, Type.UNKNOWN);
        }

        Object returnKeysFor(M stmt) { return DML.contains(stmt.s("op")) ? returnKeys : null; }

        Res toResult(M stmt, Outcome o) {
            Res r = new Res();
            ResultSet rs = o.result == null ? null : new PgResultSet(this, o.result);
            if (returnKeysFor(stmt) != null) {
                r.keys = rs;
                r.updateCount = o.updateCount;
            } else {
                r.rs = rs;
                r.updateCount = rs != null ? -1 : Math.max(o.updateCount, 0);
            }
            return r;
        }

        Ctx ctx(M stmt, Object[] ps, Map<Integer, Type> ut) {
            return Engine.context(ps, ut, null, returnKeysFor(stmt), conn.session);
        }

        Res runOne(M stmt) {
            if (CONTROL_OPS.contains(stmt.s("op"))) {
                conn.control(stmt);
                Res r = new Res();
                r.updateCount = 0;
                return r;
            }
            Object[] ps = params.clone();
            Map<Integer, Type> ut = new HashMap<>(untyped);
            Outcome o = conn.runWork((state, now) -> {
                Ctx c = ctx(stmt, ps, ut);
                c.now = now;
                Outcome out = Engine.execute(state, stmt, c);
                return new Done<>(out.db, out);
            });
            return toResult(stmt, o);
        }

        boolean run(M stmt) throws SQLException {
            checkOpen();
            closeRs();
            int count = paramCount(stmt);
            if (count != params.length - 1) {
                // a statement executed by sql text binds no parameters
                params = new Object[count + 1];
                set = new boolean[count + 1];
            }
            for (int i = 1; i <= count; i++) if (!set[i]) throw new SQLException(String.format("No value specified for parameter %d.", i), "22023");
            try {
                List<M> stmts = "script".equals(stmt.s("op")) ? stmt.l("statements") : List.of(stmt);
                boolean anyControl = false;
                for (M s : stmts) if (CONTROL_OPS.contains(s.s("op"))) anyControl = true;
                List<Res> results = new ArrayList<>();
                if (stmts.size() > 1 && !anyControl) {
                    // a script without transaction control runs atomically, like one simple query
                    Object[] ps = params.clone();
                    Map<Integer, Type> ut = new HashMap<>(untyped);
                    List<Outcome> outs = conn.runWork((state, now) -> {
                        Db d = state;
                        List<Outcome> acc = new ArrayList<>();
                        for (M s : stmts) {
                            Ctx c = ctx(s, ps, ut);
                            c.now = now;
                            Outcome o = Engine.execute(d, s, c);
                            d = o.db;
                            acc.add(o);
                        }
                        return new Done<>(d, acc);
                    });
                    for (int i = 0; i < stmts.size(); i++) results.add(toResult(stmts.get(i), outs.get(i)));
                } else for (M s : stmts) results.add(runOne(s));
                Res first = results.get(0);
                first.more = results.subList(1, results.size());
                current = first;
                return current.rs != null;
            } catch (SqlErr e) {
                throw sql(e);
            }
        }

        boolean moreResults() throws SQLException {
            closeRs();
            if (!current.more.isEmpty()) {
                Res next = current.more.get(0);
                next.more = current.more.subList(1, current.more.size());
                current = next;
            } else current = new Res();
            return current.rs != null;
        }

        M prepared() throws SQLException {
            if (prepared == null) throw new SQLException("statement has no sql to execute", "42601");
            return prepared;
        }

        static M parse(String s) throws SQLException {
            try { return Parser.parse(s); } catch (SqlErr e) { throw sql(e); }
        }

        void addBatch(String s, M stmt) throws SQLException {
            checkOpen();
            int count = paramCount(stmt);
            for (int i = 1; i <= count; i++) if (i >= set.length || !set[i]) throw new SQLException(String.format("No value specified for parameter %d.", i), "22023");
            batch.add(new BatchEntry(s, stmt, params.clone(), new HashMap<>(untyped)));
        }

        /** runs every entry in one implicit transaction, like pgjdbc's single sync per batch */
        long[] runBatch() throws SQLException {
            checkOpen();
            closeRs();
            List<BatchEntry> entries = batch;
            batch = new ArrayList<>();
            List<Outcome> results;
            try {
                results = entries.isEmpty() ? List.of() : conn.runWork((state, now) -> {
                    Db d = state;
                    List<Outcome> acc = new ArrayList<>();
                    for (int i = 0; i < entries.size(); i++) {
                        BatchEntry e = entries.get(i);
                        Object rk = DML.contains(e.stmt().s("op")) ? returnKeys : null;
                        Outcome o;
                        try {
                            o = Engine.execute(d, e.stmt(), Engine.context(e.params(), e.untyped(), now, rk, conn.session));
                            if (o.result != null && rk == null) throw SqlErr.of("0100E", "A result was returned when none was expected.");
                        } catch (SqlErr err) {
                            throw new BatchFailure(i, e.sql(), err, entries.size());
                        }
                        d = o.db;
                        acc.add(o);
                    }
                    return new Done<>(d, acc);
                });
            } catch (BatchFailure f) {
                SQLException e = f.toSql();
                if (DEBUG) logFailure(f.sql, e);
                throw e;
            } catch (SqlErr e) {
                throw sql(e);
            }
            Res r = new Res();
            if (returnKeys != null) {
                List<Object[]> rows = new ArrayList<>();
                Result first = null;
                for (Outcome o : results) if (o.result != null) { if (first == null) first = o.result; rows.addAll(o.result.rows); }
                if (first != null) r.keys = new PgResultSet(this, new Result(first.labels, first.tables, first.types, rows));
            }
            current = r;
            long[] counts = new long[results.size()];
            for (int i = 0; i < counts.length; i++) counts[i] = Math.max(results.get(i).updateCount, 0);
            return counts;
        }

        ResultSet query(M stmt) throws SQLException {
            run(stmt);
            if (!current.more.isEmpty()) throw new SQLException("Multiple ResultSets were returned by the query.", "0100E");
            if (current.rs == null) throw new SQLException("No results were returned by the query.", "02000");
            return current.rs;
        }

        long runUpdate(M stmt) throws SQLException {
            run(stmt);
            return Math.max(0, current.updateCount);
        }

        public boolean execute() throws SQLException { return logged(sql, () -> run(prepared())); }
        public ResultSet executeQuery() throws SQLException { return logged(sql, () -> query(prepared())); }
        public int executeUpdate() throws SQLException { return logged(sql, () -> (int) runUpdate(prepared())); }
        public long executeLargeUpdate() throws SQLException { return logged(sql, () -> runUpdate(prepared())); }
        public boolean execute(String s) throws SQLException { return logged(s, () -> run(parse(s))); }
        public ResultSet executeQuery(String s) throws SQLException { return logged(s, () -> query(parse(s))); }
        public int executeUpdate(String s) throws SQLException { return logged(s, () -> (int) runUpdate(parse(s))); }
        public ResultSet getResultSet() { return current.rs; }

        /** describes parameters by the types postgres would infer for them */
        @Override public ParameterMetaData getParameterMetaData() throws SQLException {
            checkOpen();
            List<Type> types;
            if (prepared == null) types = List.of();
            else {
                List<String> saved = Names.PATH.get();
                Names.PATH.set(conn.session.effectivePath());
                try {
                    types = Params.paramTypes(conn.tx != null ? conn.tx : conn.db.state, prepared);
                } catch (SqlErr e) {
                    throw sql(e);
                } finally {
                    Names.PATH.set(saved);
                }
            }
            return new ParamMeta(types);
        }
        public int getUpdateCount() { return (int) current.updateCount; }
        public long getLargeUpdateCount() { return current.updateCount; }
        public boolean getMoreResults() throws SQLException { return moreResults(); }
        public boolean getMoreResults(int x) throws SQLException { return moreResults(); }
        public ResultSet getGeneratedKeys() {
            return current.keys != null ? current.keys : new PgResultSet(this, new Result(List.of(), List.of(), List.of(), List.of()));
        }
        public void clearParameters() { Arrays.fill(params, null); Arrays.fill(set, false); untyped.clear(); }
        public void addBatch() throws SQLException { addBatch(sql, prepared()); }
        public void addBatch(String s) throws SQLException { logged(s, () -> { addBatch(s, parse(s)); return null; }); }
        public void clearBatch() { batch = new ArrayList<>(); }
        public int[] executeBatch() throws SQLException { return Arrays.stream(runBatch()).mapToInt(x -> (int) x).toArray(); }
        public long[] executeLargeBatch() throws SQLException { return runBatch(); }
        public void setObject(int i, Object v) throws SQLException { setParam(i, v); }
        public void setObject(int i, Object v, int t) throws SQLException {
            // pgjdbc converts a java.util.Date by the target type: timestamps and dates
            // bind as such, strings and OTHER send its toString text
            if (v instanceof java.util.Date d && !(v instanceof java.sql.Timestamp) && !(v instanceof java.sql.Date) && !(v instanceof java.sql.Time)) {
                long ms = d.getTime();
                switch (t) {
                    case Types.TIMESTAMP -> setParam(i, new java.sql.Timestamp(ms));
                    case Types.DATE -> setParam(i, new java.sql.Date(ms));
                    case Types.OTHER -> setOther(i, v);
                    case Types.TIMESTAMP_WITH_TIMEZONE -> throw new SQLException("Cannot cast an instance of java.util.Date to type Types.TIMESTAMP_WITH_TIMEZONE", "07006");
                    case Types.VARCHAR, Types.CHAR, Types.LONGVARCHAR -> setParam(i, v.toString());
                    default -> setParam(i, v);
                }
            } else if (t == Types.OTHER && v instanceof String) setOther(i, v);
            else setParam(i, v);
        }
        public void setObject(int i, Object v, int t, int s) throws SQLException { setObject(i, v, t); }
        public void setNull(int i, int t) throws SQLException { setParam(i, null); }
        public void setNull(int i, int t, String n) throws SQLException { setParam(i, null); }
        public void setString(int i, String v) throws SQLException { setParam(i, v); }
        public void setBytes(int i, byte[] v) throws SQLException { setParam(i, v); }
        public void setInt(int i, int v) throws SQLException { setParam(i, v); }
        public void setLong(int i, long v) throws SQLException { setParam(i, v); }
        public void setShort(int i, short v) throws SQLException { setParam(i, v); }
        public void setBoolean(int i, boolean v) throws SQLException { setParam(i, v); }
        public void setDouble(int i, double v) throws SQLException { setParam(i, v); }
        public void setFloat(int i, float v) throws SQLException { setParam(i, v); }
        public void setBigDecimal(int i, BigDecimal v) throws SQLException { setParam(i, v); }
        public void setTimestamp(int i, Timestamp v) throws SQLException { setParam(i, v); }
        public void setDate(int i, java.sql.Date v) throws SQLException { setParam(i, v); }
        public void setArray(int i, java.sql.Array v) throws SQLException { setParam(i, v); }
        public void close() throws SQLException { closeRs(); closed = true; }
        public boolean isClosed() { return closed; }
        public Connection getConnection() { return conn; }
        public void setFetchSize(int x) {}
        public int getFetchSize() { return 0; }
        public void setMaxRows(int x) {}
        public int getMaxRows() { return 0; }
        public void setQueryTimeout(int x) {}
        public int getQueryTimeout() { return 0; }
        public void setEscapeProcessing(boolean b) {}
        public void setPoolable(boolean b) {}
        public boolean isPoolable() { return false; }
        public void closeOnCompletion() {}
        public boolean isCloseOnCompletion() { return false; }
        public void cancel() {}
        public java.sql.SQLWarning getWarnings() { return null; }
        public void clearWarnings() {}
        public int getResultSetType() { return ResultSet.TYPE_FORWARD_ONLY; }
        public int getResultSetConcurrency() { return ResultSet.CONCUR_READ_ONLY; }
        public int getResultSetHoldability() { return ResultSet.HOLD_CURSORS_OVER_COMMIT; }
        public <T> T unwrap(Class<T> iface) throws SQLException { return Phogres.unwrap(this, iface); }
        public boolean isWrapperFor(Class<?> iface) { return iface.isInstance(this); }
    }

    /** a batch entry's failure, carried out of the db lock */
    static final class BatchFailure extends RuntimeException {
        final int index, total;
        final String sql;
        final SqlErr cause;

        BatchFailure(int index, String sql, SqlErr cause, int total) {
            super(null, null, false, false);
            this.index = index; this.sql = sql; this.cause = cause; this.total = total;
        }

        BatchUpdateException toSql() {
            SQLException e = cause.toSql();
            int[] counts = new int[total];
            Arrays.fill(counts, Statement.EXECUTE_FAILED);
            BatchUpdateException b = new BatchUpdateException("Batch entry " + index + " " + sql + " was aborted: " + e.getMessage()
                + "  Call getNextException to see other errors in the batch.", e.getSQLState(), counts);
            b.setNextException(e);
            return b;
        }
    }

    // metadata

    static final String NULL_TEXT = "cast(null as text)";

    static final String JDBC_TYPE_SQL;

    static {
        StringBuilder sb = new StringBuilder("case when data_type = 'ARRAY' then " + Types.ARRAY
            + " when data_type = 'USER-DEFINED' then " + Types.VARCHAR + " else case udt_name");
        Object[][] m = {{"int2", Types.SMALLINT}, {"int4", Types.INTEGER}, {"int8", Types.BIGINT}, {"numeric", Types.NUMERIC},
            {"float4", Types.REAL}, {"float8", Types.DOUBLE}, {"text", Types.VARCHAR}, {"varchar", Types.VARCHAR}, {"bpchar", Types.CHAR},
            {"bool", Types.BIT}, {"date", Types.DATE}, {"timestamp", Types.TIMESTAMP}, {"timestamptz", Types.TIMESTAMP}};
        for (Object[] e : m) sb.append(" when '").append(e[0]).append("' then ").append(e[1]);
        sb.append(" else ").append(Types.OTHER).append(" end end");
        JDBC_TYPE_SQL = sb.toString();
    }

    public static final class PgMetaData extends MetaDataStub {
        final PgConnection conn;

        PgMetaData(PgConnection conn) { this.conn = conn; }

        /** runs a metadata query, adding a condition for each value given */
        ResultSet metaQuery(String select, Object[][] conditions, String orderBy) throws SQLException {
            StringBuilder sql = new StringBuilder(select).append(" where true");
            List<Object> vs = new ArrayList<>();
            for (Object[] c : conditions) if (c[1] != null) { sql.append(" and ").append(c[0]); vs.add(c[1]); }
            sql.append(" order by ").append(orderBy);
            PreparedStatement ps = conn.prepareStatement(sql.toString());
            for (int i = 0; i < vs.size(); i++) ps.setObject(i + 1, vs.get(i));
            return ps.executeQuery();
        }

        public ResultSet getTables(String cat, String schema, String table, String[] types) throws SQLException {
            String kind = "case table_type when 'BASE TABLE' then 'TABLE' else table_type end";
            return metaQuery("select " + NULL_TEXT + " as \"TABLE_CAT\", table_schema as \"TABLE_SCHEM\", table_name as \"TABLE_NAME\", "
                    + kind + " as \"TABLE_TYPE\", " + NULL_TEXT + " as \"REMARKS\", " + NULL_TEXT + " as \"TYPE_CAT\", "
                    + NULL_TEXT + " as \"TYPE_SCHEM\", " + NULL_TEXT + " as \"TYPE_NAME\", " + NULL_TEXT + " as \"SELF_REFERENCING_COL_NAME\", "
                    + NULL_TEXT + " as \"REF_GENERATION\" from information_schema.tables",
                new Object[][]{{"table_schema like ?", schema}, {"table_name like ?", table},
                    {kind + " = any(?)", types == null ? null : conn.createArrayOf("text", types)}},
                "\"TABLE_TYPE\", \"TABLE_SCHEM\", \"TABLE_NAME\"");
        }

        public ResultSet getColumns(String cat, String schema, String table, String column) throws SQLException {
            return metaQuery("select " + NULL_TEXT + " as \"TABLE_CAT\", table_schema as \"TABLE_SCHEM\", table_name as \"TABLE_NAME\", "
                    + "column_name as \"COLUMN_NAME\", " + JDBC_TYPE_SQL + " as \"DATA_TYPE\", "
                    + "case when column_default like 'nextval(%' and udt_name = 'int4' then 'serial' "
                    + "when column_default like 'nextval(%' and udt_name = 'int8' then 'bigserial' else udt_name end as \"TYPE_NAME\", "
                    + "coalesce(character_maximum_length, numeric_precision, 2147483647) as \"COLUMN_SIZE\", "
                    + "cast(null as int) as \"BUFFER_LENGTH\", coalesce(numeric_scale, 0) as \"DECIMAL_DIGITS\", "
                    + "coalesce(numeric_precision_radix, 10) as \"NUM_PREC_RADIX\", "
                    + "case is_nullable when 'YES' then 1 else 0 end as \"NULLABLE\", " + NULL_TEXT + " as \"REMARKS\", "
                    + "column_default as \"COLUMN_DEF\", cast(null as int) as \"SQL_DATA_TYPE\", cast(null as int) as \"SQL_DATETIME_SUB\", "
                    + "character_maximum_length as \"CHAR_OCTET_LENGTH\", ordinal_position as \"ORDINAL_POSITION\", "
                    + "is_nullable as \"IS_NULLABLE\", " + NULL_TEXT + " as \"SCOPE_CATALOG\", " + NULL_TEXT + " as \"SCOPE_SCHEMA\", "
                    + NULL_TEXT + " as \"SCOPE_TABLE\", cast(null as smallint) as \"SOURCE_DATA_TYPE\", "
                    + "case when column_default like 'nextval(%' or is_identity = 'YES' then 'YES' else 'NO' end as \"IS_AUTOINCREMENT\", "
                    + "'NO' as \"IS_GENERATEDCOLUMN\" from information_schema.columns",
                new Object[][]{{"table_schema like ?", schema}, {"table_name like ?", table}, {"column_name like ?", column}},
                "\"TABLE_SCHEM\", \"TABLE_NAME\", \"ORDINAL_POSITION\"");
        }

        public ResultSet getPrimaryKeys(String cat, String schema, String table) throws SQLException {
            return metaQuery("select " + NULL_TEXT + " as \"TABLE_CAT\", k.table_schema as \"TABLE_SCHEM\", k.table_name as \"TABLE_NAME\", "
                    + "k.column_name as \"COLUMN_NAME\", cast(k.ordinal_position as smallint) as \"KEY_SEQ\", "
                    + "k.constraint_name as \"PK_NAME\" from information_schema.key_column_usage k "
                    + "join information_schema.table_constraints c on c.constraint_name = k.constraint_name and c.table_name = k.table_name "
                    + "and c.table_schema = k.table_schema "
                    + "and c.constraint_type = 'PRIMARY KEY'",
                new Object[][]{{"k.table_schema = ?", schema}, {"k.table_name = ?", table}}, "\"COLUMN_NAME\"");
        }

        public ResultSet getSchemas() throws SQLException {
            return metaQuery("select schema_name as \"TABLE_SCHEM\", catalog_name as \"TABLE_CATALOG\" from information_schema.schemata",
                new Object[0][], "\"TABLE_SCHEM\"");
        }

        public ResultSet getSchemas(String cat, String schema) throws SQLException {
            return metaQuery("select schema_name as \"TABLE_SCHEM\", catalog_name as \"TABLE_CATALOG\" from information_schema.schemata",
                new Object[][]{{"schema_name like ?", schema}}, "\"TABLE_SCHEM\"");
        }

        public ResultSet getCatalogs() throws SQLException { return metaQuery("select current_database() as \"TABLE_CAT\"", new Object[0][], "1"); }
        public ResultSet getTableTypes() throws SQLException {
            return metaQuery("select * from (values ('TABLE'), ('VIEW')) t (\"TABLE_TYPE\")", new Object[0][], "1");
        }
        public Connection getConnection() { return conn; }
        public String getURL() { return "jdbc:pg-tester:" + conn.db.name; }
        public String getUserName() { return "postgres"; }
        public String getDatabaseProductName() { return "PostgreSQL"; }
        public String getDatabaseProductVersion() { return "17.0"; }
        public int getDatabaseMajorVersion() { return 17; }
        public int getDatabaseMinorVersion() { return 0; }
        public String getDriverName() { return "pg-tester"; }
        public String getDriverVersion() { return "0.1"; }
        public int getDriverMajorVersion() { return 0; }
        public int getDriverMinorVersion() { return 1; }
        public int getJDBCMajorVersion() { return 4; }
        public int getJDBCMinorVersion() { return 2; }
        public String getIdentifierQuoteString() { return "\""; }
        public String getSearchStringEscape() { return "\\"; }
        public String getSQLKeywords() { return ""; }
        public String getExtraNameCharacters() { return ""; }
        public String getCatalogSeparator() { return "."; }
        public String getCatalogTerm() { return "database"; }
        public String getSchemaTerm() { return "schema"; }
        public int getMaxColumnNameLength() { return 63; }
        public int getMaxTableNameLength() { return 63; }
        public int getDefaultTransactionIsolation() { return Connection.TRANSACTION_READ_COMMITTED; }
        public boolean isReadOnly() { return false; }
        public boolean nullsAreSortedHigh() { return true; }
        public boolean storesLowerCaseIdentifiers() { return true; }
        public boolean storesUpperCaseIdentifiers() { return false; }
        public boolean storesMixedCaseIdentifiers() { return false; }
        public boolean storesMixedCaseQuotedIdentifiers() { return false; }
        public boolean supportsMixedCaseIdentifiers() { return false; }
        public boolean supportsMixedCaseQuotedIdentifiers() { return true; }
        public boolean supportsTransactions() { return true; }
        public boolean supportsTransactionIsolationLevel(int level) { return level == Connection.TRANSACTION_READ_COMMITTED; }
        public boolean supportsSavepoints() { return true; }
        public boolean supportsBatchUpdates() { return true; }
        public boolean supportsGetGeneratedKeys() { return true; }
        public boolean supportsMultipleResultSets() { return true; }
        public boolean supportsResultSetType(int t) { return t == ResultSet.TYPE_FORWARD_ONLY; }
        public boolean supportsResultSetConcurrency(int t, int c) { return t == ResultSet.TYPE_FORWARD_ONLY && c == ResultSet.CONCUR_READ_ONLY; }
        public boolean supportsAlterTableWithAddColumn() { return true; }
        public boolean supportsAlterTableWithDropColumn() { return true; }
        public boolean supportsUnion() { return true; }
        public boolean supportsUnionAll() { return true; }
        public boolean supportsOuterJoins() { return true; }
        public boolean supportsFullOuterJoins() { return true; }
        public boolean supportsSchemasInTableDefinitions() { return true; }
        public boolean supportsDataDefinitionAndDataManipulationTransactions() { return true; }
        public boolean dataDefinitionCausesTransactionCommit() { return false; }
        public boolean usesLocalFiles() { return false; }
        public <T> T unwrap(Class<T> iface) throws SQLException { return Phogres.unwrap(this, iface); }
        public boolean isWrapperFor(Class<?> iface) { return iface.isInstance(this); }
    }

    public static final class PgDataSource implements DataSource {
        final Database db;

        PgDataSource(Database db) { this.db = db; }

        public Connection getConnection() { return new PgConnection(db); }
        public Connection getConnection(String u, String p) { return new PgConnection(db); }
        public int getLoginTimeout() { return 0; }
        public void setLoginTimeout(int s) {}
        public java.io.PrintWriter getLogWriter() { return null; }
        public void setLogWriter(java.io.PrintWriter w) {}
        public java.util.logging.Logger getParentLogger() throws SQLFeatureNotSupportedException { throw new SQLFeatureNotSupportedException(); }
        public <T> T unwrap(Class<T> iface) throws SQLException { return Phogres.unwrap(this, iface); }
        public boolean isWrapperFor(Class<?> iface) { return iface.isInstance(this); }
    }

    static final class ParamMeta implements ParameterMetaData {
        final List<Type> types;

        ParamMeta(List<Type> types) { this.types = types; }

        Type type(int i) throws SQLException {
            if (i < 1 || i > types.size())
                throw new SQLException(String.format("The parameter index is out of range: %d, number of parameters: %d.", i, types.size()), "22023");
            return types.get(i - 1);
        }

        public int getParameterCount() { return types.size(); }
        public int getParameterType(int i) throws SQLException { return type(i).sqlType; }
        public String getParameterTypeName(int i) throws SQLException { return type(i).udtName; }
        public String getParameterClassName(int i) throws SQLException { return type(i).className; }
        public int getParameterMode(int i) { return ParameterMetaData.parameterModeIn; }
        public int isNullable(int i) { return ParameterMetaData.parameterNullableUnknown; }
        public boolean isSigned(int i) throws SQLException { return "numeric".equals(type(i).category); }
        public int getPrecision(int i) { return 0; }
        public int getScale(int i) { return 0; }
        public <T> T unwrap(Class<T> iface) throws SQLException {
            if (iface.isInstance(this)) return iface.cast(this);
            throw new SQLException("Cannot unwrap to " + iface.getName());
        }
        public boolean isWrapperFor(Class<?> iface) { return iface.isInstance(this); }
    }
}
