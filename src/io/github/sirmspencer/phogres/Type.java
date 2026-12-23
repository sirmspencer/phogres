package io.github.sirmspencer.phogres;

import java.sql.Types;
import java.util.HashMap;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

/** a postgres type. instances are interned, so types compare with == */
public final class Type {
    public final String key;        // int4, text, int4[], enum name
    public final String pgName;     // name used in error messages: integer, text, integer[]
    public final String udtName;    // pg_type name: int4, _int4
    public final String category;   // numeric, string, bool, datetime, uuid, json, interval, array, enum:<name>
    public final int sqlType;
    public final String className;
    public final Type elem;         // element type of an array
    public final String enumName;
    public final int intRank;       // int2 0, int4 1, int8 2, else -1

    private Type(String key, String pgName, String udtName, String category, int sqlType, String className, Type elem, String enumName, int intRank) {
        this.key = key; this.pgName = pgName; this.udtName = udtName; this.category = category;
        this.sqlType = sqlType; this.className = className; this.elem = elem; this.enumName = enumName; this.intRank = intRank;
    }

    private static final Map<String, Type> BY_KEY = new ConcurrentHashMap<>();

    private static Type base(String key, int sqlType, String cls, String pgName, String category) {
        int rank = switch (key) { case "int2" -> 0; case "int4" -> 1; case "int8" -> 2; default -> -1; };
        Type t = new Type(key, pgName, key, category, sqlType, cls, null, null, rank);
        BY_KEY.put(key, t);
        return t;
    }

    public static final Type INT2 = base("int2", Types.SMALLINT, "java.lang.Integer", "smallint", "numeric");
    public static final Type INT4 = base("int4", Types.INTEGER, "java.lang.Integer", "integer", "numeric");
    public static final Type INT8 = base("int8", Types.BIGINT, "java.lang.Long", "bigint", "numeric");
    public static final Type NUMERIC = base("numeric", Types.NUMERIC, "java.math.BigDecimal", "numeric", "numeric");
    public static final Type FLOAT4 = base("float4", Types.REAL, "java.lang.Float", "real", "numeric");
    public static final Type FLOAT8 = base("float8", Types.DOUBLE, "java.lang.Double", "double precision", "numeric");
    public static final Type TEXT = base("text", Types.VARCHAR, "java.lang.String", "text", "string");
    public static final Type VARCHAR = base("varchar", Types.VARCHAR, "java.lang.String", "character varying", "string");
    public static final Type BPCHAR = base("bpchar", Types.CHAR, "java.lang.String", "character", "string");
    public static final Type BOOL = base("bool", Types.BIT, "java.lang.Boolean", "boolean", "bool");
    public static final Type UUID = base("uuid", Types.OTHER, "java.util.UUID", "uuid", "uuid");
    public static final Type TIMESTAMP = base("timestamp", Types.TIMESTAMP, "java.sql.Timestamp", "timestamp without time zone", "datetime");
    public static final Type TIMESTAMPTZ = base("timestamptz", Types.TIMESTAMP, "java.sql.Timestamp", "timestamp with time zone", "datetime");
    public static final Type DATE = base("date", Types.DATE, "java.sql.Date", "date", "datetime");
    public static final Type JSON = base("json", Types.OTHER, "org.postgresql.util.PGobject", "json", "json");
    public static final Type JSONB = base("jsonb", Types.OTHER, "org.postgresql.util.PGobject", "jsonb", "json");
    public static final Type INTERVAL = base("interval", Types.OTHER, "org.postgresql.util.PGInterval", "interval", "interval");
    public static final Type TSVECTOR = base("tsvector", Types.OTHER, "org.postgresql.util.PGobject", "tsvector", "tsvector");
    public static final Type TSQUERY = base("tsquery", Types.OTHER, "org.postgresql.util.PGobject", "tsquery", "tsquery");
    public static final Type BYTEA = base("bytea", Types.BINARY, "[B", "bytea", "bytea");
    /** untyped literal, e.g. 'abc' before context gives it a type */
    public static final Type UNKNOWN = new Type("unknown", "unknown", "unknown", null, Types.VARCHAR, "java.lang.String", null, null, -1);
    /** type known only at run time, e.g. an untyped parameter */
    public static final Type DYNAMIC = new Type("dynamic", "unknown", "unknown", null, Types.VARCHAR, "java.lang.String", null, null, -1);

    public static Type arrayOf(Type elem) {
        String key = elem.key + "[]";
        return BY_KEY.computeIfAbsent(key, k -> new Type(k, elem.pgName + "[]", "_" + elem.udtName, "array", Types.ARRAY, "java.sql.Array", elem, null, -1));
    }

    public static Type enumType(String name) {
        return BY_KEY.computeIfAbsent("enum:" + name, k -> new Type(k, name, Names.bare(name), "enum:" + name, Types.VARCHAR, "java.lang.String", null, name, -1));
    }

    /** the name postgres prints: an enum is bare when its schema is on the search path */
    public String displayName() {
        if (elem != null) return elem.displayName() + "[]";
        return enumName != null ? Names.display(enumName) : pgName;
    }

    public boolean isArray() { return elem != null; }
    public boolean isUnknown() { return this == UNKNOWN || this == DYNAMIC; }
    public boolean isString() { return "string".equals(category); }
    public boolean isNumeric() { return "numeric".equals(category); }
    public boolean isDatetime() { return "datetime".equals(category); }
    public boolean isJson() { return "json".equals(category); }

    public static final Map<String, Type> NAMES = new HashMap<>();
    public static final java.util.Set<String> SERIALS = java.util.Set.of("smallserial", "serial2", "serial", "serial4", "bigserial", "serial8");

    static {
        String[][] names = {
            {"smallint", "int2"}, {"int2", "int2"}, {"smallserial", "int2"}, {"serial2", "int2"},
            {"int", "int4"}, {"integer", "int4"}, {"int4", "int4"}, {"serial", "int4"}, {"serial4", "int4"},
            {"bigint", "int8"}, {"int8", "int8"}, {"bigserial", "int8"}, {"serial8", "int8"},
            {"numeric", "numeric"}, {"decimal", "numeric"}, {"real", "float4"}, {"float4", "float4"},
            {"double precision", "float8"}, {"float8", "float8"}, {"float", "float8"}, {"text", "text"}, {"regclass", "text"}, {"regconfig", "text"},
            {"varchar", "varchar"}, {"character varying", "varchar"}, {"char", "bpchar"}, {"character", "bpchar"}, {"bpchar", "bpchar"},
            {"boolean", "bool"}, {"bool", "bool"}, {"uuid", "uuid"}, {"timestamp", "timestamp"}, {"timestamp without time zone", "timestamp"},
            {"timestamptz", "timestamptz"}, {"timestamp with time zone", "timestamptz"}, {"date", "date"},
            {"json", "json"}, {"jsonb", "jsonb"}, {"interval", "interval"}, {"tsvector", "tsvector"}, {"tsquery", "tsquery"}, {"bytea", "bytea"}};
        for (String[] n : names) NAMES.put(n[0], BY_KEY.get(n[1]));
    }

    @Override public String toString() { return key; }
}
