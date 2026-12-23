package io.github.sirmspencer.phogres;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.function.Function;

/** read only information_schema and pg_catalog relations, computed from the db value when a query reads them */
final class Catalog {
    private Catalog() {}

    static String sch(String k) { return Names.schemaOf(k); }
    static String bare(String k) { return Names.bare(k); }

    /** [oid name owner-oid owner] per schema */
    static List<Object[]> schemaRows(Db db) {
        List<Object[]> out = new ArrayList<>();
        out.add(new Object[]{11L, "pg_catalog", 10L, OWNER});
        out.add(new Object[]{99L, "pg_toast", 10L, OWNER});
        out.add(new Object[]{13000L, "information_schema", 10L, OWNER});
        List<String> names = new ArrayList<>(db.schemas);
        java.util.Collections.sort(names);
        for (int i = 0; i < names.size(); i++) {
            String s = names.get(i);
            out.add(s.equals("public") ? new Object[]{2200L, s, 6171L, "pg_database_owner"} : new Object[]{16384L + i, s, 10L, OWNER});
        }
        return out;
    }
    static final String DATABASE = "pg_tester";
    static final String OWNER = "postgres";

    record Relation(List<String> names, List<Type> types, Function<Db, List<Object[]>> rows) {}

    static String yesNo(boolean b) { return b ? "YES" : "NO"; }

    /** the type name postgres's format_type gives */
    static String formatType(Type t) { return t.displayName(); }

    static String dataType(Type t) {
        if (t.isArray()) return "ARRAY";
        if (t.enumName != null) return "USER-DEFINED";
        return t.pgName;
    }

    static String quoteLiteral(String s) { return "'" + s.replace("'", "''") + "'"; }

    /** column_default: the default expression as postgres prints it, for the common forms */
    static String defaultText(Column c) {
        if (c.identity != null) return null;
        if (c.sequence != null) return "nextval(" + quoteLiteral(Names.display(c.sequence)) + "::regclass)";
        Node d = c.dflt;
        if (d == null) return null;
        if (d.is("lit")) {
            Object v = d.get(0);
            Type litType = (Type) d.get(1);
            if (v == null) return null;
            if (v instanceof Boolean) return v.toString();
            if (v instanceof Number n && Values.compareNumbers(n, 0) >= 0 && c.type.isNumeric()) return v.toString();
            if (v instanceof Number) return quoteLiteral(v.toString()) + "::" + formatType(c.type);
            return quoteLiteral(String.valueOf(v)) + "::" + formatType(litType == Type.UNKNOWN ? c.type : litType);
        }
        if (d.is("fn") && d.get(1) instanceof List<?> args && args.isEmpty()) {
            String v = d.str(0);
            if (Set.of("current_timestamp", "current_date", "localtimestamp", "current_user").contains(v)) return v.toUpperCase();
            return v + "()";
        }
        return null;
    }

    static Integer[] precision(Type t, int[] args) {
        if (t == Type.INT2) return new Integer[]{16, 2, 0};
        if (t == Type.INT4) return new Integer[]{32, 2, 0};
        if (t == Type.INT8) return new Integer[]{64, 2, 0};
        if (t == Type.FLOAT4) return new Integer[]{24, 2, null};
        if (t == Type.FLOAT8) return new Integer[]{53, 2, null};
        if (t == Type.NUMERIC) {
            if (args != null && args.length > 0) return new Integer[]{args[0], 10, args.length > 1 ? args[1] : 0};
            return new Integer[]{null, 10, null};
        }
        return new Integer[]{null, null, null};
    }

    static Integer maxLength(Column c) {
        if (c.type == Type.VARCHAR) return c.args != null && c.args.length > 0 ? c.args[0] : null;
        if (c.type == Type.BPCHAR) return c.args != null && c.args.length > 0 ? c.args[0] : 1;
        return null;
    }

    static Integer datetimePrecision(Type t) {
        if (t == Type.TIMESTAMP || t == Type.TIMESTAMPTZ || t == Type.INTERVAL) return 6;
        if (t == Type.DATE) return 0;
        return null;
    }

    static List<Table> sortedTables(Db db) {
        List<Table> ts = new ArrayList<>(db.tableList());
        ts.sort(Comparator.comparing(t -> t.name));
        return ts;
    }

    static List<View> sortedViews(Db db) {
        List<View> vs = new ArrayList<>(db.viewList());
        vs.sort(Comparator.comparing(v -> v.name));
        return vs;
    }

    static List<Sequence> sortedSequences(Db db) {
        List<Sequence> ss = new ArrayList<>(db.sequenceList());
        ss.sort(Comparator.comparing(s -> s.name));
        return ss;
    }

    record KeyConstraint(String table, String name, String kind, List<String> columns, Fk fk) {}

    /** primary keys, uniques, foreign keys and checks, as table_constraints lists them */
    static List<KeyConstraint> keyConstraints(Db db) {
        List<KeyConstraint> out = new ArrayList<>();
        for (Table t : sortedTables(db)) {
            for (Unique u : t.uniques)
                if (!u.indexOnly) out.add(new KeyConstraint(t.name, u.name, u.primary ? "PRIMARY KEY" : "UNIQUE", u.columns, null));
            for (Fk fk : t.fks) out.add(new KeyConstraint(t.name, fk.name, "FOREIGN KEY", fk.columns, fk));
            for (Check c : t.checks) out.add(new KeyConstraint(t.name, c.name, "CHECK", null, null));
        }
        return out;
    }

    /** the unique constraint of the referenced table a foreign key uses */
    static Unique referencedUnique(Db db, Fk fk) {
        Table ref = db.table(fk.refTable);
        if (ref == null) return null;
        for (Unique u : ref.uniques)
            if (!u.indexOnly && u.columns != null && new HashSet<>(u.columns).equals(new HashSet<>(fk.refColumns))) return u;
        return null;
    }

    static String rule(String action) {
        if (action == null) return "NO ACTION";
        switch (action) {
            case "cascade": return "CASCADE";
            case "set-null": return "SET NULL";
            case "set-default": return "SET DEFAULT";
            case "restrict": return "RESTRICT";
            default: return "NO ACTION";
        }
    }

    static String sequenceType(Sequence sq) { return sq.typeName != null ? sq.typeName : "bigint"; }

    static Long lastValue(Sequence sq) {
        synchronized (sq.state) {
            return sq.state.called ? sq.state.value : null;
        }
    }

    static String indexDef(String indexName, String table, boolean unique, List<String> cols) {
        return "CREATE " + (unique ? "UNIQUE " : "") + "INDEX " + indexName + " ON " + table + " USING btree (" + String.join(", ", cols) + ")";
    }

    /** [table index-name definition] for constraint indexes and CREATE INDEX indexes */
    static List<String[]> indexes(Db db) {
        List<String[]> out = new ArrayList<>();
        for (Table t : sortedTables(db))
            for (Unique u : t.uniques)
                if (!u.indexOnly) out.add(new String[]{t.name, u.name, indexDef(u.name, t.name, true, u.columns)});
        List<M> idxs = new ArrayList<>(db.indexList());
        idxs.sort(Comparator.comparing(m -> m.s("name")));
        for (M idx : idxs) {
            List<String> cols = new ArrayList<>();
            for (Object e : idx.l("elements")) { M el = (M) e; cols.add(el.has("column") ? el.s("column") : "expr"); }
            out.add(new String[]{idx.s("table"), bare(idx.s("name")), indexDef(bare(idx.s("name")), idx.s("table"), idx.b("unique"), cols)});
        }
        return out;
    }

    static final Set<String> AGGREGATES = Set.of("count", "sum", "avg", "min", "max", "array_agg", "string_agg", "bool_and", "bool_or", "every", "json_agg", "jsonb_agg", "json_object_agg", "jsonb_object_agg");

    /** postgres can write through views over one table with no grouping, distinct or limits */
    static boolean simpleView(View v) {
        M q = v.query;
        M from = q.m("from");
        if (from == null || !from.has("table") || !q.l("joins").isEmpty() || !q.l("group-by").isEmpty() || q.has("having")
            || q.b("distinct") || q.has("distinct-on") || q.has("limit") || q.has("offset") || q.has("set-op") || q.has("values")
            || (q.get("windows") instanceof Map<?, ?> w && !w.isEmpty())) return false;
        boolean[] bad = {false};
        Parser.walk(q.get("items"), x -> {
            if (x instanceof Node n && (n.is("window") || (n.is("fn") && AGGREGATES.contains(n.str(0))))) bad[0] = true;
        });
        return !bad[0];
    }

    static boolean identitySequence(Db db, Sequence sq) {
        if (sq.ownedBy == null) return false;
        Table t = db.table(sq.ownedBy.get(0));
        if (t == null) return false;
        for (Column c : t.columns) if (c.name.equals(sq.ownedBy.get(1)) && c.identity != null) return true;
        return false;
    }

    private static Relation rel(Object[][] cols, Function<Db, List<Object[]>> rows) {
        List<String> names = new ArrayList<>();
        List<Type> types = new ArrayList<>();
        for (Object[] c : cols) { names.add((String) c[0]); types.add((Type) c[1]); }
        return new Relation(names, types, rows);
    }

    private static Object[][] cols(Object... kvs) {
        Object[][] out = new Object[kvs.length / 2][];
        for (int i = 0; i < out.length; i++) out[i] = new Object[]{kvs[2 * i], kvs[2 * i + 1]};
        return out;
    }

    static final Type T = Type.TEXT, I4 = Type.INT4, I8 = Type.INT8, B = Type.BOOL;

    static final Map<String, Relation> RELATIONS = new HashMap<>();

    static {
        RELATIONS.put("information_schema.tables", rel(cols("table_catalog", T, "table_schema", T, "table_name", T, "table_type", T,
            "self_referencing_column_name", T, "reference_generation", T, "user_defined_type_catalog", T, "user_defined_type_schema", T,
            "user_defined_type_name", T, "is_insertable_into", T, "is_typed", T, "commit_action", T), db -> {
                List<Object[]> out = new ArrayList<>();
                for (Table t : sortedTables(db)) out.add(new Object[]{DATABASE, sch(t.name), bare(t.name), "BASE TABLE", null, null, null, null, null, "YES", "NO", null});
                for (View v : sortedViews(db)) out.add(new Object[]{DATABASE, sch(v.name), bare(v.name), "VIEW", null, null, null, null, null, yesNo(simpleView(v)), "NO", null});
                return out;
            }));

        RELATIONS.put("information_schema.columns", rel(cols("table_catalog", T, "table_schema", T, "table_name", T, "column_name", T,
            "ordinal_position", I4, "column_default", T, "is_nullable", T, "data_type", T, "character_maximum_length", I4,
            "numeric_precision", I4, "numeric_precision_radix", I4, "numeric_scale", I4, "datetime_precision", I4, "udt_catalog", T,
            "udt_schema", T, "udt_name", T, "is_identity", T, "identity_generation", T, "is_generated", T, "is_updatable", T), db -> {
                List<Object[]> out = new ArrayList<>();
                for (Table t : sortedTables(db)) {
                    for (int i = 0; i < t.columns.size(); i++) {
                        Column c = t.columns.get(i);
                        Integer[] p = precision(c.type, c.args);
                        Type base = c.type.isArray() ? c.type.elem : c.type;
                        String gen = c.identity == null ? null : c.identity.equals("always") ? "ALWAYS" : "BY DEFAULT";
                        out.add(new Object[]{DATABASE, sch(t.name), bare(t.name), c.name, i + 1, defaultText(c), yesNo(!c.notNull), dataType(c.type),
                            maxLength(c), p[0], p[1], p[2], datetimePrecision(c.type), DATABASE, base.enumName != null && sch(base.enumName) != null ? sch(base.enumName) : "pg_catalog",
                            c.type.udtName, yesNo(c.identity != null), gen, "NEVER", "YES"});
                    }
                }
                for (View v : sortedViews(db)) {
                    for (int i = 0; i < v.columns.size(); i++) {
                        Type t = v.types.get(i);
                        Integer[] p = precision(t, null);
                        Type base = t.isArray() ? t.elem : t;
                        out.add(new Object[]{DATABASE, sch(v.name), bare(v.name), v.columns.get(i), i + 1, null, "YES", dataType(t), null, p[0], p[1], p[2],
                            datetimePrecision(t), DATABASE, base.enumName != null && sch(base.enumName) != null ? sch(base.enumName) : "pg_catalog", t.udtName, "NO", null, "NEVER", "NO"});
                    }
                }
                return out;
            }));

        RELATIONS.put("information_schema.schemata", rel(cols("catalog_name", T, "schema_name", T, "schema_owner", T,
            "default_character_set_catalog", T, "default_character_set_schema", T, "default_character_set_name", T, "sql_path", T),
            db -> {
                List<Object[]> out = new ArrayList<>();
                for (Object[] r : schemaRows(db)) out.add(new Object[]{DATABASE, r[1], r[3], null, null, null, null});
                return out;
            }));

        RELATIONS.put("information_schema.views", rel(cols("table_catalog", T, "table_schema", T, "table_name", T, "view_definition", T,
            "check_option", T, "is_updatable", T, "is_insertable_into", T, "is_trigger_updatable", T, "is_trigger_deletable", T,
            "is_trigger_insertable_into", T), db -> {
                List<Object[]> out = new ArrayList<>();
                for (View v : sortedViews(db)) {
                    String simple = yesNo(simpleView(v));
                    out.add(new Object[]{DATABASE, sch(v.name), bare(v.name), null, "NONE", simple, simple, "NO", "NO", "NO"});
                }
                return out;
            }));

        RELATIONS.put("information_schema.sequences", rel(cols("sequence_catalog", T, "sequence_schema", T, "sequence_name", T,
            "data_type", T, "numeric_precision", I4, "numeric_precision_radix", I4, "numeric_scale", I4, "start_value", T,
            "minimum_value", T, "maximum_value", T, "increment", T, "cycle_option", T), db -> {
                List<Object[]> out = new ArrayList<>();
                for (Sequence sq : sortedSequences(db)) {
                    if (identitySequence(db, sq)) continue;
                    String t = sequenceType(sq);
                    int prec = t.equals("smallint") ? 16 : t.equals("integer") ? 32 : 64;
                    out.add(new Object[]{DATABASE, sch(sq.name), bare(sq.name), t, prec, 2, 0, String.valueOf(sq.start), String.valueOf(sq.min),
                        String.valueOf(sq.max), String.valueOf(sq.increment), yesNo(sq.cycle)});
                }
                return out;
            }));

        RELATIONS.put("information_schema.table_constraints", rel(cols("constraint_catalog", T, "constraint_schema", T,
            "constraint_name", T, "table_catalog", T, "table_schema", T, "table_name", T, "constraint_type", T, "is_deferrable", T,
            "initially_deferred", T, "enforced", T, "nulls_distinct", T), db -> {
                List<Object[]> out = new ArrayList<>();
                for (KeyConstraint c : keyConstraints(db))
                    out.add(new Object[]{DATABASE, sch(c.table()), c.name(), DATABASE, sch(c.table()), bare(c.table()), c.kind(), "NO", "NO", "YES",
                        c.kind().equals("PRIMARY KEY") || c.kind().equals("UNIQUE") ? "YES" : null});
                return out;
            }));

        RELATIONS.put("information_schema.key_column_usage", rel(cols("constraint_catalog", T, "constraint_schema", T,
            "constraint_name", T, "table_catalog", T, "table_schema", T, "table_name", T, "column_name", T, "ordinal_position", I4,
            "position_in_unique_constraint", I4), db -> {
                List<Object[]> out = new ArrayList<>();
                for (KeyConstraint c : keyConstraints(db)) {
                    if (c.kind().equals("CHECK")) continue;
                    Unique u = c.fk() != null ? referencedUnique(db, c.fk()) : null;
                    for (int i = 0; i < c.columns().size(); i++) {
                        Integer pos = u == null ? null : u.columns.indexOf(c.fk().refColumns.get(i)) + 1;
                        out.add(new Object[]{DATABASE, sch(c.table()), c.name(), DATABASE, sch(c.table()), bare(c.table()), c.columns().get(i), i + 1, pos});
                    }
                }
                return out;
            }));

        RELATIONS.put("information_schema.referential_constraints", rel(cols("constraint_catalog", T, "constraint_schema", T,
            "constraint_name", T, "unique_constraint_catalog", T, "unique_constraint_schema", T, "unique_constraint_name", T,
            "match_option", T, "update_rule", T, "delete_rule", T), db -> {
                List<Object[]> out = new ArrayList<>();
                for (Table t : sortedTables(db))
                    for (Fk fk : t.fks) {
                        Unique u = referencedUnique(db, fk);
                        out.add(new Object[]{DATABASE, sch(t.name), fk.name, DATABASE, sch(fk.refTable), u == null ? null : u.name, "NONE", rule(fk.onUpdate), rule(fk.onDelete)});
                    }
                return out;
            }));

        RELATIONS.put("pg_catalog.pg_tables", rel(cols("schemaname", T, "tablename", T, "tableowner", T, "tablespace", T,
            "hasindexes", B, "hasrules", B, "hastriggers", B, "rowsecurity", B), db -> {
                Set<String> referenced = new HashSet<>();
                for (Table t : db.tableList()) for (Fk fk : t.fks) referenced.add(fk.refTable);
                List<Object[]> out = new ArrayList<>();
                for (Table t : sortedTables(db)) {
                    boolean hasIndexes = false;
                    for (Unique u : t.uniques) if (!u.indexOnly) hasIndexes = true;
                    for (M idx : db.indexList()) if (t.name.equals(idx.s("table"))) hasIndexes = true;
                    out.add(new Object[]{sch(t.name), bare(t.name), OWNER, null, hasIndexes, false, !t.fks.isEmpty() || referenced.contains(t.name), false});
                }
                return out;
            }));

        RELATIONS.put("pg_catalog.pg_indexes", rel(cols("schemaname", T, "tablename", T, "indexname", T, "tablespace", T, "indexdef", T), db -> {
            List<Object[]> out = new ArrayList<>();
            for (String[] i : indexes(db)) out.add(new Object[]{sch(i[0]), bare(i[0]), i[1], null, i[2]});
            return out;
        }));

        RELATIONS.put("pg_catalog.pg_views", rel(cols("schemaname", T, "viewname", T, "viewowner", T, "definition", T), db -> {
            List<Object[]> out = new ArrayList<>();
            for (View v : sortedViews(db)) out.add(new Object[]{sch(v.name), bare(v.name), OWNER, null});
            return out;
        }));

        RELATIONS.put("pg_catalog.pg_sequences", rel(cols("schemaname", T, "sequencename", T, "sequenceowner", T, "data_type", T,
            "start_value", I8, "min_value", I8, "max_value", I8, "increment_by", I8, "cycle", B, "cache_size", I8, "last_value", I8), db -> {
                List<Object[]> out = new ArrayList<>();
                for (Sequence sq : sortedSequences(db))
                    out.add(new Object[]{sch(sq.name), bare(sq.name), OWNER, sequenceType(sq), sq.start, sq.min, sq.max, sq.increment, sq.cycle, 1L, lastValue(sq)});
                return out;
            }));

        RELATIONS.put("pg_catalog.pg_namespace", rel(cols("oid", I8, "nspname", T, "nspowner", I8, "nspacl", T), db -> {
            List<Object[]> out = new ArrayList<>();
            for (Object[] r : schemaRows(db)) out.add(new Object[]{r[0], r[1], r[2], null});
            return out;
        }));
    }

    /** a catalog relation, null for other names. pg_catalog relations are visible without a schema */
    static Relation relation(String schema, String name) {
        if (schema == null) return RELATIONS.get("pg_catalog." + name);
        if (catalogSchema(schema)) return RELATIONS.get(schema + "." + name);
        return null;
    }

    static boolean catalogSchema(String s) {
        return "information_schema".equals(s) || "pg_catalog".equals(s);
    }
}
