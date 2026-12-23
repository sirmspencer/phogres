package io.github.sirmspencer.phogres;


import java.util.ArrayList;
import java.util.Collection;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Function;
import java.util.function.Supplier;

/** runs statements against immutable db values */
@SuppressWarnings("unchecked")
public final class Engine {
    private Engine() {}

    // helpers

    static Table findTable(Db db, String name) { return Planner.findTable(db, name); }

    static <T> List<T> plus(List<T> l, T x) {
        List<T> out = new ArrayList<>(l);
        out.add(x);
        return out;
    }

    static <T> List<T> keep(List<T> l, java.util.function.Predicate<T> p) {
        List<T> out = new ArrayList<>();
        for (T x : l) if (p.test(x)) out.add(x);
        return out;
    }

    static <T, R> List<R> mapv(Collection<T> l, Function<T, R> f) {
        List<R> out = new ArrayList<>(l.size());
        for (T x : l) out.add(f.apply(x));
        return out;
    }

    static String duplicate(List<String> names) {
        Set<String> seen = new HashSet<>();
        for (String n : names) if (!seen.add(n)) return n;
        return null;
    }

    static Type enumBase(Type t) { return t.isArray() ? t.elem : t; }

    static PMap mapTables(Db db, Function<Table, Table> f) {
        PMap out = db.tables;
        for (Table t : db.tableList()) {
            Table n = f.apply(t);
            if (n != t) out = out.assoc(t.name, n);
        }
        return out;
    }

    // indexes

    /** adds rows starting at position start to every unique index, enforcing uniqueness */
    static List<Unique> indexRows(List<Unique> uniques, List<Object[]> rows, int start) {
        if (rows.isEmpty()) return uniques;
        List<Unique> out = new ArrayList<>(uniques.size());
        for (Unique u : uniques) {
            PMap.Builder m = u.index.asTransient();
            int pos = start;
            for (Object[] row : rows) {
                Object k = u.key(row);
                if (k != null) {
                    if (m.valAt(k) != null) throw SqlErr.of("23505", "duplicate key value violates unique constraint \"%s\"", u.name);
                    m = m.assoc(k, pos);
                }
                pos++;
            }
            out.add(u.withIndex(m.persistent()));
        }
        return out;
    }

    static List<Unique> unindexRows(List<Unique> uniques, List<Object[]> rows) {
        if (rows.isEmpty()) return uniques;
        List<Unique> out = new ArrayList<>(uniques.size());
        for (Unique u : uniques) {
            PMap.Builder m = u.index.asTransient();
            for (Object[] row : rows) {
                Object k = u.key(row);
                if (k != null) m = m.without(k);
            }
            out.add(u.withIndex(m.persistent()));
        }
        return out;
    }

    static List<Unique> emptyIndexes(List<Unique> us) { return mapv(us, u -> u.withIndex(PMap.EMPTY)); }

    /** builds a unique constraint's index over every row */
    static Unique indexAll(Unique u, PVec rows) {
        try {
            Unique e = u.withIndex(PMap.EMPTY);
            List<Object[]> all = new ArrayList<>(rows.count());
            for (Object r : rows) all.add((Object[]) r);
            return indexRows(List.of(e), all, 0).get(0);
        } catch (SqlErr ex) {
            if ("23505".equals(ex.state)) throw SqlErr.of("23505", "could not create unique index \"%s\"", u.name);
            throw ex;
        }
    }

    static PVec deleteAt(PVec rows, int[] positions, List<Object[]> extra) {
        return Table.replace(rows, positions, extra);
    }

    // plans

    private static final ConcurrentHashMap<Key, Object> PLANS = new ConcurrentHashMap<>();

    /** plans depend only on the statement and table schemas, never on data */
    static <T> T cachedPlan(Db db, M stmt, Object returnKeys, Map<Integer, Type> paramTypes, Supplier<T> build) {
        M orig = stmt.m("orig");
        Key k = new Key(new Id(orig != null ? orig : stmt), Planner.schemas(db, stmt), returnKeys, paramTypes,
            db.types.count() == 0 ? null : db.types, Names.path());
        Object p = PLANS.get(k);
        if (p != null) return (T) p;
        T plan = build.get();
        if (PLANS.size() > 10000) PLANS.clear();
        PLANS.putIfAbsent(k, plan);
        return plan;
    }

    // create / drop

    static List<Unique> uniqueConstraints(String tableKey, List<M> columns, List<M> constraints) {
        String table = Names.bare(tableKey);
        List<M> pks = new ArrayList<>();
        for (M c : columns) if (c.b("primary-key")) pks.add(M.of("columns", List.of(c.s("name")), "name", c.s("pk-name")));
        for (M c : constraints) if ("primary-key".equals(c.s("type"))) pks.add(c);
        if (pks.size() > 1) throw SqlErr.of("42P16", "multiple primary keys for table \"%s\" are not allowed", table);
        List<Unique> out = new ArrayList<>();
        for (M pk : pks) {
            Unique u = new Unique();
            u.columns = pk.l("columns");
            u.primary = true;
            u.name = pk.has("name") ? pk.s("name") : table + "_pkey";
            out.add(u);
        }
        for (M c : columns)
            if (c.b("unique")) {
                Unique u = new Unique();
                u.columns = List.of(c.s("name"));
                u.name = c.has("unique-name") ? c.s("unique-name") : table + "_" + c.s("name") + "_key";
                out.add(u);
            }
        for (M c : constraints)
            if ("unique".equals(c.s("type"))) {
                Unique u = new Unique();
                u.columns = c.l("columns");
                u.nullsNotDistinct = c.b("nulls-not-distinct");
                u.name = c.has("name") ? c.s("name") : table + "_" + String.join("_", u.columns) + "_key";
                out.add(u);
            }
        return out;
    }

    /** resolves REFERENCES clauses against the referenced table's unique constraints */
    static List<Fk> foreignKeys(Db db, String tableName, List<Column> columns, Map<String, Integer> colIndex, List<Unique> uniques, List<M> colDefs, List<M> constraints) {
        List<M> specs = new ArrayList<>();
        for (M c : colDefs) for (M r : c.<M>l("references")) specs.add(r.with("columns", List.of(c.s("name"))));
        for (M c : constraints) if ("foreign-key".equals(c.s("type"))) specs.add(c);
        List<Fk> out = new ArrayList<>();
        for (M spec : specs) {
            List<String> fkCols = spec.l("columns");
            String refTable = spec.s("ref-table");
            List<Column> refColumns;
            Map<String, Integer> refIndex;
            List<Unique> refUniques;
            if (refTable.equals(tableName)) { refColumns = columns; refIndex = colIndex; refUniques = uniques; }
            else { Table r = findTable(db, refTable); refColumns = r.columns; refIndex = r.colIndex; refUniques = r.uniques; }
            List<String> refCols = (List<String>) spec.get("ref-columns");
            if (refCols == null) for (Unique u : refUniques) if (u.primary) { refCols = u.columns; break; }
            if (refCols == null) throw SqlErr.of("42830", "there is no primary key for referenced table \"%s\"", refTable);
            String fkName = spec.has("name") ? spec.s("name") : Names.bare(tableName) + "_" + String.join("_", fkCols) + "_fkey";
            for (String c : fkCols) if (!colIndex.containsKey(c)) throw SqlErr.of("42703", "column \"%s\" referenced in foreign key constraint does not exist", c);
            for (String c : refCols) if (!refIndex.containsKey(c)) throw SqlErr.of("42703", "column \"%s\" referenced in foreign key constraint does not exist", c);
            if (fkCols.size() != refCols.size()) throw SqlErr.of("42830", "number of referencing and referenced columns for foreign key disagree");
            Set<String> want = new HashSet<>(refCols);
            boolean found = false;
            for (Unique u : refUniques) if ((u.idxs == null || u.fullUnique()) && u.columns != null && want.equals(new HashSet<>(u.columns))) found = true;
            if (!found) throw SqlErr.of("42830", "there is no unique constraint matching given keys for referenced table \"%s\"", refTable);
            for (int i = 0; i < fkCols.size(); i++)
                if (!Objects.equals(columns.get(colIndex.get(fkCols.get(i))).type.category, refColumns.get(refIndex.get(refCols.get(i))).type.category))
                    throw SqlErr.of("42804", "foreign key constraint \"%s\" cannot be implemented", fkName);
            Fk fk = new Fk();
            fk.name = fkName;
            fk.columns = fkCols;
            fk.idxs = fkCols.stream().mapToInt(colIndex::get).toArray();
            fk.refTable = refTable;
            fk.refColumns = refCols;
            Map<String, Integer> ri = refIndex;
            fk.refIdxs = refCols.stream().mapToInt(ri::get).toArray();
            fk.onDelete = spec.s("on-delete");
            fk.onUpdate = spec.s("on-update");
            out.add(fk);
        }
        return out;
    }

    static List<Entry> scopeOf(String name, List<Column> columns) {
        Table t = new Table();
        t.name = name;
        t.columns = columns;
        return Planner.tableScope(t, name);
    }

    static List<Check> checkConstraints(Db db, String tableName, List<Column> columns, List<M> colDefs, List<M> constraints) {
        List<Entry> scope = scopeOf(tableName, columns);
        List<M> specs = new ArrayList<>();
        for (M c : colDefs) for (M k : c.<M>l("checks")) specs.add(k.with("col", c.s("name")));
        for (M c : constraints) if ("check".equals(c.s("type"))) specs.add(c);
        List<Check> out = new ArrayList<>();
        for (M spec : specs) {
            Node expr = spec.n("expr");
            String firstCol = spec.s("col");
            if (firstCol == null) {
                String[] found = {null};
                Planner.eachNode(expr, n -> { if (found[0] == null && n.is("col")) found[0] = n.str(1); });
                firstCol = found[0];
            }
            if (Planner.containsSubquery(expr)) throw SqlErr.of("0A000", "cannot use subquery in check constraint");
            String name = spec.has("name") ? spec.s("name") : Names.bare(tableName) + "_" + (firstCol != null ? firstCol + "_" : "") + "check";
            out.add(new Check(name, expr, new Planner(db, null).compile(scope, expr).f));
        }
        return out;
    }

    static long[] typeBounds(String typeName) {
        switch (typeName == null ? "bigint" : typeName.toLowerCase()) {
            case "smallint": case "int2": return new long[]{-32768, 32767};
            case "integer": case "int": case "int4": return new long[]{-2147483648L, 2147483647L};
            case "bigint": case "int8": return new long[]{Long.MIN_VALUE, Long.MAX_VALUE};
            default: throw SqlErr.of("22023", "sequence type must be smallint, integer, or bigint");
        }
    }

    /** a sequence definition; base is the definition ALTER SEQUENCE starts from */
    static Sequence makeSequence(String name, M opts, List<String> ownedBy, Sequence base) {
        String typeName = opts.containsKey("type") ? opts.s("type") : base != null ? base.typeName : null;
        long[] bounds = typeBounds(typeName);
        long increment = opts.containsKey("increment") ? (Long) opts.get("increment") : base != null ? base.increment : 1;
        if (increment == 0) throw SqlErr.of("22023", "INCREMENT must not be zero");
        long dmin = increment > 0 ? 1 : bounds[0], dmax = increment > 0 ? bounds[1] : -1;
        long min = pick(opts, "min", dmin, base != null ? base.min : dmin);
        long max = pick(opts, "max", dmax, base != null ? base.max : dmax);
        long start = opts.containsKey("start") ? (Long) opts.get("start") : base != null ? base.start : increment > 0 ? min : max;
        Object restart = opts.get("restart");
        if (max < min) throw SqlErr.of("22023", "MINVALUE (%d) must be less than MAXVALUE (%d)", min, max);
        if (start < min) throw SqlErr.of("22023", "START value (%d) cannot be less than MINVALUE (%d)", start, min);
        if (start > max) throw SqlErr.of("22023", "START value (%d) cannot be greater than MAXVALUE (%d)", start, max);
        Sequence s = new Sequence();
        s.name = name;
        s.typeName = typeName;
        s.increment = increment;
        s.min = min;
        s.max = max;
        s.start = start;
        s.cycle = opts.containsKey("cycle") ? opts.b("cycle") : base != null && base.cycle;
        s.ownedBy = ownedBy != null ? ownedBy : base != null ? base.ownedBy : null;
        // RESTART is transactional because it replaces the state in the db value
        s.state = base == null || restart != null
            ? new SeqState(restart instanceof Long r ? r : start, false)
            : base.state;
        return s;
    }

    static long pick(M opts, String k, long dflt, long fromBase) {
        if (opts.containsKey(k)) {
            Object v = opts.get(k);
            return v instanceof Long l ? l : dflt;
        }
        return fromBase;
    }

    static Outcome createSequence(Db db, M stmt) {
        String name = stmt.s("name");
        if (stmt.b("if-not-exists") && db.sequence(name) != null) return Outcome.ddl(db);
        if (db.sequence(name) != null || db.table(name) != null) throw SqlErr.of("42P07", "relation \"%s\" already exists", name);
        return Outcome.ddl(db.putSequence(name, makeSequence(name, opts(stmt), null, null)));
    }

    static M opts(M stmt) { return stmt.m("options") == null ? new M() : stmt.m("options"); }

    static Outcome alterSequence(Db db, M stmt) {
        String name = stmt.s("name");
        Sequence base = db.sequence(name);
        if (base != null) return Outcome.ddl(db.putSequence(name, makeSequence(name, opts(stmt), null, base)));
        if (stmt.b("if-exists")) return Outcome.ddl(db);
        throw SqlErr.of("42P01", "relation \"%s\" does not exist", name);
    }

    /** sequences a column default reads through nextval('name') */
    static Set<String> defaultSequences(Column c) {
        Set<String> out = new HashSet<>();
        Planner.eachNode(c.dflt, n -> {
            if (n.is("fn") && "nextval".equals(n.get(0)) && n.get(1) instanceof List<?> args && !args.isEmpty()) {
                Node arg = (Node) args.get(0);
                if (arg.is("cast")) arg = arg.node(0);
                if (arg.is("lit")) out.add(Values.regclassName(arg.get(0)));
            }
        });
        return out;
    }

    static Outcome dropSequence(Db db, M stmt) {
        List<String> names = stmt.l("names");
        if (!stmt.b("if-exists")) for (String n : names) if (db.sequence(n) == null) throw SqlErr.of("42P01", "sequence \"%s\" does not exist", n);
        Set<String> dropped = new HashSet<>(names);
        Db d0 = db;
        Function<Column, String> uses = c -> {
            if (c.sequence != null && dropped.contains(c.sequence)) return c.sequence;
            for (String s : defaultSequences(c)) if (dropped.contains(Names.resolveSequence(d0, s))) return s;
            return null;
        };
        String user = null;
        for (Table t : db.tableList()) for (Column c : t.columns) if (user == null) user = uses.apply(c);
        if (user != null && !stmt.b("cascade")) throw SqlErr.of("2BP01", "cannot drop sequence %s because other objects depend on it", user);
        // CASCADE drops the column defaults that use the sequence
        PMap tables = mapTables(db, t -> {
            boolean any = false;
            for (Column c : t.columns) if (uses.apply(c) != null) any = true;
            if (!any) return t;
            Table n = t.copy();
            n.columns = mapv(t.columns, c -> uses.apply(c) != null ? c.withoutSequenceDefault() : c);
            return n;
        });
        return Outcome.ddl(db.withSequences(Db.without(db.sequences, names)).withTables(tables));
    }

    /** n in the schema of key k */
    static String sibling(String k, String n) {
        String s = Names.schemaOf(k);
        return s != null ? Names.qualify(s, Names.bare(n)) : n;
    }

    static boolean relationExists(Db db, String name) {
        if (db.table(name) != null || db.view(name) != null || db.sequence(name) != null || db.index(name) != null) return true;
        String schema = Names.schemaOf(name), bare = Names.bare(name);
        for (Table t : db.tableList()) {
            if (!Objects.equals(schema, Names.schemaOf(t.name))) continue;
            for (Unique u : t.uniques) if (name.equals(u.name) || bare.equals(u.name)) return true;
        }
        return false;
    }

    /** postgres's default index name, made unique with a number */
    static String indexName(Db db, String table, List<M> elements) {
        List<String> parts = mapv(elements, e -> e.has("column") ? e.s("column") : "expr");
        String base = table + "_" + String.join("_", parts) + "_idx";
        if (!relationExists(db, base)) return base;
        for (int i = 1; ; i++) if (!relationExists(db, base + i)) return base + i;
    }

    /** the unique constraint a CREATE UNIQUE INDEX definition enforces on t */
    static Unique uniqueFromIndex(Db db, Table t, M def) {
        List<Entry> scope = Planner.tableScope(t, t.name);
        List<M> elements = def.l("elements");
        boolean plain = true;
        for (M e : elements) {
            String c = e.s("column");
            if (c == null) plain = false;
            else if (t.col(c) == null) throw SqlErr.of("42703", "column \"%s\" does not exist", c);
        }
        Unique u = new Unique();
        u.name = def.s("name");
        u.indexOnly = true;
        u.nullsNotDistinct = def.b("nulls-not-distinct");
        Planner p = new Planner(db, null);
        if (plain) {
            u.columns = mapv(elements, e -> e.s("column"));
            u.idxs = elements.stream().mapToInt(e -> t.col(e.s("column"))).toArray();
        } else {
            u.keyFns = new Ex[elements.size()];
            for (int i = 0; i < u.keyFns.length; i++) {
                M e = elements.get(i);
                u.keyFns[i] = p.compile(scope, e.has("expr") ? e.n("expr") : Node.of("col", null, e.s("column"))).f;
            }
        }
        if (def.has("where")) u.pred = p.compile(scope, def.n("where")).f;
        return u;
    }

    static Table withUniques(Table t, List<Unique> uniques) {
        Table n = t.copy();
        n.uniques = uniques;
        n.schemaKey = Table.schemaKey(t.name, t.columns, uniques);
        return n;
    }

    static Outcome createIndex(Db db, M stmt) {
        String table = stmt.s("table");
        Table t = findTable(db, table);
        if (t.partitionOf != null && stmt.b("unique") && !(stmt.b("if-not-exists") && relationExists(db, stmt.s("name")))) {
            String name = stmt.s("name") != null ? stmt.s("name") : indexName(db, table, stmt.l("elements"));
            return Outcome.ddl(Partitions.uniqueIndex(db, t, name, stmt.l("elements"), stmt.n("where"), stmt.b("nulls-not-distinct")));
        }
        String name = stmt.s("name");
        if (name != null && stmt.b("if-not-exists") && relationExists(db, name)) return Outcome.ddl(db);
        if (name != null && relationExists(db, name)) throw SqlErr.of("42P07", "relation \"%s\" already exists", name);
        String idxName = name != null ? name : indexName(db, table, stmt.l("elements"));
        boolean sub = Planner.containsSubquery(stmt.get("where"));
        for (M e : stmt.<M>l("elements")) if (Planner.containsSubquery(e.get("expr"))) sub = true;
        if (sub) throw SqlErr.of("0A000", "cannot use subquery in index predicate");
        M def = new M(stmt);
        def.remove("op");
        def.remove("if-not-exists");
        def.remove("param-count");
        def.put("name", idxName);
        Unique u = uniqueFromIndex(db, t, def);
        Db d = db.withIndexes(db.indexes.assoc(idxName, def));
        if (!stmt.b("unique")) return Outcome.ddl(d);
        return Outcome.ddl(d.putTable(table, withUniques(t, plus(t.uniques, indexAll(u, t.rows)))));
    }

    static Outcome dropIndex(Db db, M stmt) {
        List<String> names = stmt.l("names");
        for (String n : names) {
            if (db.index(n) != null) continue;
            for (Table t : db.tableList()) for (Unique u : t.uniques)
                if (n.equals(u.name)) throw SqlErr.of("2BP01", "cannot drop index %s because constraint %s on table %s requires it", n, n, t.name);
            if (!stmt.b("if-exists")) throw SqlErr.of("42704", "index \"%s\" does not exist", n);
        }
        for (String n : names) {
            M def = db.index(n);
            if (def == null) continue;
            Table t = db.table(def.s("table"));
            db = db.withIndexes(db.indexes.without(n));
            if (t != null) db = db.putTable(t.name, withUniques(t, keep(t.uniques, u -> !n.equals(u.name))));
        }
        return Outcome.ddl(db);
    }

    static Type checkType(Db db, Type t) { return Planner.checkType(db, t); }

    static Outcome createType(Db db, M stmt) {
        String name = stmt.s("name");
        List<String> labels = stmt.l("labels");
        if (db.enumDef(name) != null || Type.NAMES.containsKey(Names.bare(name))) throw SqlErr.of("42710", "type \"%s\" already exists", name);
        if (duplicate(labels) != null) throw SqlErr.of("23505", "duplicate key value violates unique constraint \"pg_enum_typid_label_index\"");
        return Outcome.ddl(db.withTypes(db.types.assoc(name, new EnumDef(labels))));
    }

    static Outcome alterType(Db db, M stmt) {
        String name = stmt.s("name"), label = stmt.s("label"), neighbor = stmt.s("neighbor"), position = stmt.s("position");
        EnumDef e = db.enumDef(name);
        if (e == null) throw SqlErr.of("42704", "type \"%s\" does not exist", name);
        if (e.positions.containsKey(label)) {
            if (stmt.b("if-not-exists")) return Outcome.ddl(db);
            throw SqlErr.of("42710", "enum label \"%s\" already exists", label);
        }
        if (neighbor != null && !e.positions.containsKey(neighbor)) throw SqlErr.of("22023", "\"%s\" is not an existing enum label", neighbor);
        int at = "before".equals(position) ? e.positions.get(neighbor) : "after".equals(position) ? e.positions.get(neighbor) + 1 : e.labels.size();
        List<String> labels = new ArrayList<>(e.labels);
        labels.add(at, label);
        return Outcome.ddl(db.withTypes(db.types.assoc(name, new EnumDef(labels))));
    }

    static Outcome dropType(Db db, M stmt) {
        List<String> names = stmt.l("names");
        for (String n : names) if (!stmt.b("if-exists") && db.enumDef(n) == null) throw SqlErr.of("42704", "type \"%s\" does not exist", n);
        Set<String> dropped = new HashSet<>(names);
        List<String[]> users = new ArrayList<>();
        for (Table t : db.tableList()) for (Column c : t.columns) {
            String en = enumBase(c.type).enumName;
            if (en != null && dropped.contains(en)) users.add(new String[]{t.name, c.name});
        }
        if (!users.isEmpty() && !stmt.b("cascade")) {
            String first = null;
            for (String n : names) if (first == null && db.enumDef(n) != null) first = n;
            throw SqlErr.of("2BP01", "cannot drop type %s because other objects depend on it", first);
        }
        // CASCADE drops the columns of the type
        for (String[] u : users) db = dropColumn(db, findTable(db, u[0]), M.of("column", u[1], "cascade", true));
        return Outcome.ddl(db.withTypes(Db.without(db.types, names)));
    }

    static Column column(M c) {
        return new Column(c.s("name"), (Type) c.get("type"), (int[]) c.get("args"), c.b("not-null"), c.n("default"), c.s("sequence"), c.s("identity"),
            c.n("generated"));
    }

    static String sequenceTypeName(Type t) { return t == Type.INT2 ? "smallint" : t == Type.INT4 ? "integer" : "bigint"; }

    static String freeSequenceName(Db db, String base, boolean anyRelation) {
        java.util.function.Predicate<String> taken = n -> anyRelation ? relationExists(db, n) : db.sequence(n) != null || db.table(n) != null;
        if (!taken.test(base)) return base;
        for (int i = 1; ; i++) if (!taken.test(base + i)) return base + i;
    }

    static Outcome createTable(Db db, M stmt) {
        String table = stmt.s("table");
        if (db.table(table) != null || db.view(table) != null) {
            if (stmt.b("if-not-exists")) return Outcome.ddl(db);
            throw SqlErr.of("42P07", "relation \"%s\" already exists", table);
        }
        List<M> colDefs = stmt.l("columns");
        List<M> constraints = stmt.l("constraints");
        String dup = duplicate(mapv(colDefs, c -> c.s("name")));
        if (dup != null) throw SqlErr.of("42701", "column \"%s\" specified more than once", dup);
        for (M c : colDefs) checkType(db, (Type) c.get("type"));
        Map<String, Integer> colIndex = new HashMap<>();
        for (int i = 0; i < colDefs.size(); i++) colIndex.put(colDefs.get(i).s("name"), i);
        List<Unique> uniques = uniqueConstraints(table, colDefs, constraints);
        for (Unique u : uniques) for (String c : u.columns)
            if (!colIndex.containsKey(c)) throw SqlErr.of("42703", "column \"%s\" named in key does not exist", c);
        // each unique constraint keeps an index of normalized key -> row position
        for (Unique u : uniques) u.idxs = u.columns.stream().mapToInt(colIndex::get).toArray();
        Set<String> pkCols = new HashSet<>();
        for (Unique u : uniques) if (u.primary) pkCols.addAll(u.columns);
        List<Column> columns = new ArrayList<>();
        for (M c : colDefs) {
            Column col = column(c);
            if (pkCols.contains(col.name)) col = col.withNotNull(true);
            if (c.b("serial") || c.has("identity")) {
                String sq = freeSequenceName(db, table + "_" + col.name + "_seq", false);
                db = db.putSequence(sq, makeSequence(sq, M.of("type", sequenceTypeName(col.type)), List.of(table, col.name), null));
                col = col.withSequence(sq);
            }
            columns.add(col);
        }
        Table t = new Table();
        t.name = table;
        t.columns = columns;
        t.colIndex = colIndex;
        t.rows = PVec.EMPTY;
        t.uniques = uniques;
        t.fks = foreignKeys(db, table, columns, colIndex, uniques, colDefs, constraints);
        t.checks = checkConstraints(db, table, columns, colDefs, constraints);
        t.generated = generatedFns(db, t);
        t.partitionBy = stmt.m("partition-by");
        if (t.partitionBy != null) { t.routing = Partitions.routing(db, t); t.partitionsKey = new Object(); }
        t.schemaKey = Table.schemaKey(table, columns, uniques);
        return Outcome.ddl(db.putTable(table, t));
    }

    /** views that read any of names, directly or through other views */
    static Set<String> dependentViews(Db db, Collection<String> names) {
        Set<String> found = new LinkedHashSet<>();
        Set<String> frontier = new HashSet<>(names);
        while (true) {
            Set<String> more = new LinkedHashSet<>();
            for (View v : db.viewList()) {
                if (found.contains(v.name)) continue;
                for (String d : v.depends) if (frontier.contains(d)) { more.add(v.name); break; }
            }
            if (more.isEmpty()) return found;
            found.addAll(more);
            frontier = more;
        }
    }

    static Db dropDependentViews(Db db, List<String> names, boolean cascade) {
        List<String> views = new ArrayList<>(dependentViews(db, names));
        views.removeAll(names);
        if (!views.isEmpty() && !cascade) throw SqlErr.of("2BP01", "cannot drop %s because other objects depend on it", names.get(0));
        return db.withViews(Db.without(db.views, views));
    }

    static Outcome dropTable(Db db, M stmt) {
        // a partitioned table goes with its partitions, and a partition with its rows
        Db before = db;
        List<String> tables = Partitions.withDescendants(db, stmt.l("tables"));
        stmt = stmt.with("tables", tables);
        db = Partitions.removeRows(db, tables);
        Outcome o = dropTables(db, stmt);
        o.db = Partitions.afterDrop(before, o.db, new HashSet<>(tables));
        return o;
    }

    static Outcome dropTables(Db db, M stmt) {
        List<String> tables = stmt.l("tables");
        for (String n : tables) if (db.view(n) != null) throw SqlErr.of("42809", "\"%s\" is not a table", n);
        if (!stmt.b("if-exists")) for (String n : tables) if (db.table(n) == null) throw SqlErr.of("42P01", "table \"%s\" does not exist", n);
        Db d0 = db;
        db = dropDependentViews(db, keep(tables, n -> d0.table(n) != null), stmt.b("cascade"));
        Set<String> dropped = new HashSet<>(tables);
        Set<String> referenced = new HashSet<>();
        for (Table t : db.tableList()) if (!dropped.contains(t.name)) for (Fk fk : t.fks) if (dropped.contains(fk.refTable)) referenced.add(fk.refTable);
        if (!referenced.isEmpty() && !stmt.b("cascade")) {
            String first = null;
            for (String n : tables) if (first == null && referenced.contains(n)) first = n;
            throw SqlErr.of("2BP01", "cannot drop table %s because other objects depend on it", first);
        }
        // CASCADE drops the referencing constraints, not the referencing tables
        Db d1 = db.withTables(Db.without(db.tables, tables));
        PMap ts = mapTables(d1, t -> {
            boolean any = false;
            for (Fk fk : t.fks) if (dropped.contains(fk.refTable)) any = true;
            if (!any) return t;
            Table n = t.copy();
            n.fks = keep(t.fks, fk -> !dropped.contains(fk.refTable));
            return n;
        });
        // serial sequences and indexes belong to their table
        PMap sqs = db.sequences;
        for (Sequence s : db.sequenceList()) if (s.ownedBy != null && dropped.contains(s.ownedBy.get(0))) sqs = sqs.without(s.name);
        PMap ixs = db.indexes;
        for (M ix : db.indexList()) if (dropped.contains(ix.s("table"))) ixs = ixs.without(ix.s("name"));
        return Outcome.ddl(d1.withTables(ts).withSequences(sqs).withIndexes(ixs));
    }

    // insert

    /** evaluates x against row and stores it in col, applying postgres assignment rules */
    static Object assign(Column col, X x, Ctx c, Object[] row) {
        Object v = x.f.ev(row, c);
        if (v == null) return null;
        Type src = x.runtimeType(v);
        if (!Values.assignable(src, col.type))
            throw SqlErr.of("42804", "column \"%s\" is of type %s but expression is of type %s", col.name, col.type.pgName, src.pgName);
        return Values.coerce(v, col.type, col.args);
    }

    static Object defaultValue(Column col, X dflt, Ctx c) {
        if (col.sequence != null) return Values.coerce(Query.nextValue(c.db.sequence(col.sequence), c), col.type, null);
        if (dflt != null) return assign(col, dflt, c, Ctx.NO_ROW);
        return null;
    }

    static Object checkNotNull(Table t, Column col, Object v) {
        if (v == null && col.notNull)
            throw SqlErr.of("23502", "null value in column \"%s\" of relation \"%s\" violates not-null constraint", col.name, t.name);
        return v;
    }

    /** compiles each generated column's expression over the table's row */
    static Ex[] generatedFns(Db db, Table t) {
        Ex[] out = null;
        for (int i = 0; i < t.columns.size(); i++) {
            Node g = t.columns.get(i).generated;
            if (g == null) continue;
            if (out == null) out = new Ex[t.columns.size()];
            out[i] = new Planner(db, null).compile(Planner.tableScope(t, t.name), g).f;
        }
        return out;
    }

    /** computes the generated columns of row from its other columns, then checks the row's constraints */
    static Object[] checkRow(Table t, Object[] row, Ctx c) {
        if (t.generated != null)
            for (int i = 0; i < row.length; i++) {
                if (t.generated[i] == null) continue;
                Column col = t.columns.get(i);
                row[i] = checkNotNull(t, col, Values.coerce(t.generated[i].ev(row, c), col.type, col.args));
            }
        if (t.routing != null && !Boolean.TRUE.equals(t.routing.ev(row, c)))
            throw SqlErr.of("23514", "no partition of relation \"%s\" found for row", Names.bare(t.name));
        for (Check k : t.checks)
            if (Boolean.FALSE.equals(k.f.ev(row, c)))
                throw SqlErr.of("23514", "new row for relation \"%s\" violates check constraint \"%s\"", t.name, k.name);
        return row;
    }

    static Object[] buildRow(Table t, Object[] planned, X[] defaults, Ctx c, Object[] source) {
        // every value, sequence defaults included, is computed before constraints are checked
        int n = t.columns.size();
        Object[] row = new Object[n];
        for (int i = 0; i < n; i++) {
            Column col = t.columns.get(i);
            row[i] = planned[i] == Planner.DEFAULT ? defaultValue(col, defaults[i], c) : assign(col, (X) planned[i], c, source);
        }
        // postgres routes a row to its partition before checking it
        if (t.routing != null && !Boolean.TRUE.equals(t.routing.ev(row, c)))
            throw SqlErr.of("23514", "no partition of relation \"%s\" found for row", Names.bare(t.name));
        for (int i = 0; i < n; i++) if (t.columns.get(i).generated == null) checkNotNull(t, t.columns.get(i), row[i]);
        return checkRow(t, row, c);
    }

    static Object[] applyAssignments(Table t, Object[] old, List<Object[]> assignments, X[] defaults, Ctx c, Object[] erow) {
        Object[] r = old.clone();
        for (Object[] a : assignments) {
            int idx = (Integer) a[0];
            Column col = t.columns.get(idx);
            Object v = a[1] == Planner.DEFAULT ? defaultValue(col, defaults[idx], c) : assign(col, (X) a[1], c, erow);
            r[idx] = col.generated != null ? v : checkNotNull(t, col, v);
        }
        return checkRow(t, r, c);
    }

    /** inserts rows one at a time, resolving arbiter conflicts by skipping or updating the existing row */
    static Object[] upsert(Table t, ConflictPlan cp, X[] defaults, List<Object[]> newRows, Ctx c) {
        PVec rows = t.rows;
        List<Unique> uniques = t.uniques;
        List<Object[]> written = new ArrayList<>(), replaced = new ArrayList<>();
        Set<Integer> touched = new HashSet<>();
        for (Object[] row : newRows) {
            Integer pos = null;
            for (int i : cp.arbiters) {
                Unique u = uniques.get(i);
                Object k = u.key(row);
                Object p = k == null ? null : u.index.valAt(k);
                if (p != null) { pos = ((Number) p).intValue(); break; }
            }
            if (pos == null) {
                int at = rows.count();
                rows = rows.conj(row);
                uniques = indexRows(uniques, java.util.Collections.singletonList(row), at);
                written.add(row);
                touched.add(at);
                continue;
            }
            if ("nothing".equals(cp.action)) continue;
            if (touched.contains(pos)) throw SqlErr.of("21000", "ON CONFLICT DO UPDATE command cannot affect row a second time");
            Object[] existing = (Object[]) rows.nth(pos);
            Object[] combined = Ops.concat(existing, row);
            if (cp.pred != null && !Boolean.TRUE.equals(cp.pred.ev(combined, c))) continue;
            Object[] updated = applyAssignments(t, existing, cp.assignments, defaults, c, combined);
            int at = rows.count();
            rows = rows.assocN(pos, null).conj(updated);
            uniques = indexRows(unindexRows(uniques, java.util.Collections.singletonList(existing)), java.util.Collections.singletonList(updated), at);
            written.add(updated);
            replaced.add(existing);
            touched.add(at);
        }
        Table n = t.copy();
        n.rows = rows;
        n.uniques = uniques;
        return new Object[]{n, written, replaced};
    }

    static Outcome insert(Db db, M stmt, Ctx c) {
        String table = stmt.s("table");
        Table t = findTable(db, table);
        InsertPlan plan = cachedPlan(db, stmt, c.returnKeys, c.paramTypes,
            () -> { Planner p = new Planner(db, c.paramTypes); return p.withCtes(stmt, () -> p.planInsert(t, stmt, c.returnKeys)); });
        List<Object[]> newRows = new ArrayList<>();
        if (plan.select != null) {
            Object[] planned = plan.rows.get(0);
            for (Object[] r : Query.run(db, plan.select, c)) newRows.add(buildRow(t, planned, plan.defaults, c, r));
        } else for (Object[] planned : plan.rows) newRows.add(buildRow(t, planned, plan.defaults, c, Ctx.NO_ROW));
        checkPartition(plan.partitionCheck, plan.partitionName, newRows, c);
        Table nt;
        List<Object[]> written, replaced;
        if (plan.conflict != null) {
            Object[] r = upsert(t, plan.conflict, plan.defaults, newRows, c);
            nt = (Table) r[0];
            written = (List<Object[]>) r[1];
            replaced = (List<Object[]>) r[2];
        } else {
            nt = t.copy();
            nt.rows = Table.replace(t.rows, new int[0], newRows);
            nt.uniques = indexRows(t.uniques, newRows, t.rows.count());
            written = newRows;
            replaced = List.of();
        }
        Outcome o = new Outcome(db.putTable(table, nt));
        o.changes = List.of(new Change(table, replaced.isEmpty() ? "insert" : "update", replaced, written));
        o.updateCount = written.size();
        if (plan.outs != null) o.result = Result.of(plan.outs, Query.outputValues(plan.outs, written, c));
        return o;
    }

    /** rows written through a partition must belong to it */
    static void checkPartition(Ex check, String partition, List<Object[]> rows, Ctx c) {
        if (check == null) return;
        for (Object[] r : rows)
            if (!Boolean.TRUE.equals(check.ev(r, c)))
                throw SqlErr.of("23514", "new row for relation \"%s\" violates partition constraint", Names.bare(partition));
    }

    // update / delete / truncate

    /** [position, row-for-expressions] per matched row, each table row at most once */
    static List<Object[]> targetMatches(Db db, Table t, TargetPlan tp, Ctx c) {
        List<Object[]> out = new ArrayList<>();
        if (tp.from != null) {
            Set<Integer> seen = new HashSet<>();
            for (Object[] row : Query.fromRows(db, tp.from, c)) {
                if (tp.pred != null && !Boolean.TRUE.equals(tp.pred.ev(row, c))) continue;
                int pos = (Integer) row[tp.width];
                if (seen.add(pos)) out.add(new Object[]{pos, row});
            }
            return out;
        }
        for (int pos : Query.matchingPositions(t, tp.access, tp.pred, c)) out.add(new Object[]{pos, t.rows.nth(pos)});
        return out;
    }

    static int[] positionsOf(List<Object[]> matches) {
        int[] ps = new int[matches.size()];
        for (int i = 0; i < ps.length; i++) ps[i] = (Integer) matches.get(i)[0];
        return ps;
    }

    static Outcome updateRows(Db db, M stmt, Ctx c) {
        String table = stmt.s("table");
        Table t = findTable(db, table);
        UpdatePlan plan = cachedPlan(db, stmt, c.returnKeys, c.paramTypes,
            () -> { Planner p = new Planner(db, c.paramTypes); return p.withCtes(stmt, () -> p.planUpdate(t, stmt, c.returnKeys)); });
        List<Object[]> matches = targetMatches(db, t, plan.target, c);
        int[] positions = positionsOf(matches);
        List<Object[]> oldRows = new ArrayList<>(), newRows = new ArrayList<>();
        // every SET expression sees the old row, so SET a = b, b = a swaps
        for (Object[] m : matches) {
            Object[] old = (Object[]) t.rows.nth((Integer) m[0]);
            oldRows.add(old);
            newRows.add(applyAssignments(t, old, plan.assignments, plan.defaults, c, (Object[]) m[1]));
        }
        checkPartition(plan.partitionCheck, plan.partitionName, newRows, c);
        // like postgres, the new row versions go to the end of the heap
        int start = t.rows.count();
        Table nt = t.copy();
        nt.uniques = indexRows(unindexRows(t.uniques, oldRows), newRows, start);
        nt.rows = Table.replace(t.rows, positions, newRows);
        Outcome o = new Outcome(db.putTable(table, nt));
        o.changes = List.of(new Change(table, "update", oldRows, newRows));
        o.updateCount = positions.length;
        if (plan.outs != null) {
            List<Object[]> rows = newRows;
            if (plan.target.from != null) {
                // RETURNING sees the new row followed by the FROM columns
                rows = new ArrayList<>();
                int w = t.columns.size();
                for (int i = 0; i < matches.size(); i++) {
                    Object[] erow = (Object[]) matches.get(i)[1];
                    Object[] tagged = Ops.append(newRows.get(i), matches.get(i)[0]);
                    rows.add(Ops.append(tagged, erow, w + 1));
                }
            }
            o.result = Result.of(plan.outs, Query.outputValues(plan.outs, rows, c));
        }
        return o;
    }

    static Outcome deleteRows(Db db, M stmt, Ctx c) {
        String table = stmt.s("table");
        Table t = findTable(db, table);
        DeletePlan plan = cachedPlan(db, stmt, c.returnKeys, c.paramTypes,
            () -> { Planner p = new Planner(db, c.paramTypes); return p.withCtes(stmt, () -> p.planDelete(t, stmt, c.returnKeys)); });
        List<Object[]> matches = targetMatches(db, t, plan.target, c);
        int[] positions = positionsOf(matches);
        List<Object[]> oldRows = new ArrayList<>();
        for (int p : positions) oldRows.add((Object[]) t.rows.nth(p));
        Table nt = t.copy();
        nt.rows = Table.replace(t.rows, positions, List.of());
        nt.uniques = unindexRows(t.uniques, oldRows);
        Outcome o = new Outcome(db.putTable(table, nt));
        o.changes = List.of(new Change(table, "delete", oldRows, List.of()));
        o.updateCount = positions.length;
        if (plan.outs != null) {
            List<Object[]> rows = oldRows;
            if (plan.target.from != null) { rows = new ArrayList<>(); for (Object[] m : matches) rows.add((Object[]) m[1]); }
            o.result = Result.of(plan.outs, Query.outputValues(plan.outs, rows, c));
        }
        return o;
    }

    static Set<String> referencingTables(Db db, Set<String> names) {
        Set<String> out = new HashSet<>();
        for (Table t : db.tableList()) for (Fk fk : t.fks) if (names.contains(fk.refTable)) out.add(t.name);
        return out;
    }

    static Outcome truncate(Db db, M stmt) {
        List<String> tables = stmt.l("tables");
        for (String n : tables) findTable(db, n);
        Set<String> named = new HashSet<>(tables);
        Set<String> all = new HashSet<>(named);
        // CASCADE also empties every table that references one being emptied
        if (stmt.b("cascade")) while (true) {
            Set<String> more = new HashSet<>(all);
            more.addAll(referencingTables(db, all));
            if (more.equals(all)) break;
            all = more;
        }
        for (String r : referencingTables(db, all))
            if (!all.contains(r)) throw SqlErr.of("0A000", "cannot truncate a table referenced in a foreign key constraint");
        List<String> order = new ArrayList<>(tables);
        for (Table t : db.tableList()) if (all.contains(t.name) && !named.contains(t.name)) order.add(t.name);
        return truncateTables(db, order, stmt.b("restart-identity"));
    }

    static Outcome truncateTables(Db db, List<String> tables, boolean restartIdentity) {
        db = Partitions.removeRows(db, tables);
        for (String n : tables) {
            Table t = db.table(n);
            Table nt = t.copy();
            nt.rows = PVec.EMPTY;
            nt.uniques = emptyIndexes(t.uniques);
            db = db.putTable(n, nt);
            if (restartIdentity)
                // fresh state in the db value keeps the restart transactional
                for (Column col : t.columns) {
                    Sequence s = col.sequence == null ? null : db.sequence(col.sequence);
                    if (s == null) continue;
                    Sequence ns = s.copy();
                    ns.state = new SeqState(s.start, false);
                    db = db.putSequence(s.name, ns);
                }
        }
        return Outcome.ddl(db);
    }

    // foreign keys

    /** normalized key of a row's columns at idxs, null when any is null */
    static List<Object> rowKey(Object[] row, int[] idxs) {
        List<Object> k = new ArrayList<>(idxs.length);
        for (int i : idxs) {
            Object v = row[i];
            if (v == null) return null;
            k.add(Values.indexKey(v));
        }
        return k;
    }

    /** whether table holds a row whose columns (in the given order) equal k */
    static boolean keyPresent(Table table, List<String> columns, List<Object> k) {
        Set<String> want = new HashSet<>(columns);
        for (Unique u : table.uniques) {
            if (!(u.fullUnique() && want.equals(new HashSet<>(u.columns)))) continue;
            Object key;
            if (u.columns.size() == 1) key = k.get(0);
            else {
                List<Object> ordered = new ArrayList<>(u.columns.size());
                for (String c : u.columns) ordered.add(k.get(columns.indexOf(c)));
                key = ordered;
            }
            return u.index.valAt(key) != null;
        }
        return false;
    }

    /** child rows with the foreign key columns set to null or their defaults */
    static List<Object[]> setColumns(Db db, Table child, Fk fk, String action, List<Object[]> old, Ctx c) {
        List<Object[]> out = new ArrayList<>();
        Planner p = new Planner(db, null);
        for (Object[] row : old) {
            Object[] r = row.clone();
            for (int idx : fk.idxs) {
                Column col = child.columns.get(idx);
                Object v = "set-default".equals(action) ? defaultValue(col, col.dflt == null ? null : p.compile(List.of(), col.dflt), c) : null;
                r[idx] = checkNotNull(child, col, v);
            }
            out.add(checkRow(child, r, c));
        }
        return out;
    }

    record Applied(Db db, List<Change> follow, List<Change> rewritten) {}

    /** carries out one foreign key's action for parent keys that disappeared */
    static Applied applyAction(Db db, String table, String op, Table child0, Fk fk, Set<List<Object>> gone, Map<List<Object>, Object[]> moved, Ctx c) {
        Table child = db.table(child0.name);
        PVec rows = child.rows;
        List<Integer> hitList = new ArrayList<>();
        for (int i = 0; i < rows.count(); i++) {
            Object[] r = (Object[]) rows.nth(i);
            if (r != null) {
                List<Object> k = rowKey(r, fk.idxs);
                if (k != null && gone.contains(k)) hitList.add(i);
            }
        }
        if (hitList.isEmpty()) return new Applied(db, List.of(), List.of());
        int[] hits = hitList.stream().mapToInt(Integer::intValue).toArray();
        List<Object[]> old = new ArrayList<>();
        for (int h : hits) old.add((Object[]) rows.nth(h));
        String action = "delete".equals(op) ? fk.onDelete : fk.onUpdate;
        if ("no-action".equals(action) || "restrict".equals(action))
            throw SqlErr.of("23503", "update or delete on table \"%s\" violates foreign key constraint \"%s\" on table \"%s\"", table, fk.name, child.name);
        if ("cascade".equals(action) && "delete".equals(op)) {
            Table nt = child.copy();
            nt.rows = Table.replace(rows, hits, List.of());
            nt.uniques = unindexRows(child.uniques, old);
            return new Applied(db.putTable(child.name, nt), List.of(new Change(child.name, "delete", old, List.of())), List.of());
        }
        List<Object[]> nw;
        if ("cascade".equals(action)) {
            Table parent = db.table(table);
            nw = new ArrayList<>();
            for (Object[] row : old) {
                Object[] to = moved.get(rowKey(row, fk.idxs));
                Object[] r = row.clone();
                for (int i = 0; i < fk.idxs.length; i++) {
                    int idx = fk.idxs[i], refIdx = fk.refIdxs[i];
                    Column col = child.columns.get(idx);
                    r[idx] = checkNotNull(child, col, to == null ? null : Ops.conform(to[refIdx], parent.columns.get(refIdx).type, col.type));
                }
                nw.add(checkRow(child, r, c));
            }
        } else nw = setColumns(db, child, fk, action, old, c);
        Table nt = child.copy();
        nt.rows = Table.replace(rows, hits, nw);
        nt.uniques = indexRows(unindexRows(child.uniques, old), nw, rows.count());
        return new Applied(db.putTable(child.name, nt), List.of(new Change(child.name, "update", old, nw)), List.of(new Change(child.name, null, List.of(), nw)));
    }

    /** applies ON DELETE / ON UPDATE actions for rows removed from referenced tables */
    static Object[] parentActions(Db db, List<Change> changes, Ctx c) {
        java.util.ArrayDeque<Change> queue = new java.util.ArrayDeque<>();
        for (Change ch : changes) if (!ch.removed.isEmpty()) queue.add(ch);
        List<Change> rewritten = new ArrayList<>();
        while (!queue.isEmpty()) {
            Change ch = queue.poll();
            for (Db.Ref ref : db.referencedBy().getOrDefault(ch.table, List.of())) {
                Fk fk = ref.fk();
                Table parent = db.table(ch.table);
                Set<List<Object>> gone = new HashSet<>();
                for (Object[] r : ch.removed) {
                    List<Object> k = rowKey(r, fk.refIdxs);
                    if (k != null && !keyPresent(parent, fk.refColumns, k)) gone.add(k);
                }
                if (gone.isEmpty()) continue;
                Map<List<Object>, Object[]> moved = new HashMap<>();
                if ("update".equals(ch.op))
                    for (int i = 0; i < ch.removed.size() && i < ch.added.size(); i++) moved.put(rowKey(ch.removed.get(i), fk.refIdxs), ch.added.get(i));
                Applied a = applyAction(db, ch.table, ch.op, db.table(ref.child()), fk, gone, moved, c);
                db = a.db();
                queue.addAll(a.follow());
                rewritten.addAll(a.rewritten());
            }
        }
        return new Object[]{db, rewritten};
    }

    /** every written row's foreign keys must point at existing rows */
    static void checkReferences(Db db, List<Change> changes) {
        for (Change ch : changes) {
            if (ch.added.isEmpty()) continue;
            Table t = db.table(ch.table);
            if (t == null) continue;
            for (Fk fk : t.fks) {
                Table parent = db.table(fk.refTable);
                for (Object[] row : ch.added) {
                    List<Object> k = rowKey(row, fk.idxs);
                    if (k != null && !keyPresent(parent, fk.refColumns, k))
                        throw SqlErr.of("23503", "insert or update on table \"%s\" violates foreign key constraint \"%s\"", ch.table, fk.name);
                }
            }
        }
    }

    /** postgres checks foreign keys once the statement's rows are all written */
    static Outcome withForeignKeys(Outcome o, Ctx c) {
        if (!o.db.referencedBy().isEmpty()) {
            Object[] r = parentActions(o.db, o.changes, c);
            o.db = (Db) r[0];
            List<Change> all = new ArrayList<>(o.changes);
            all.addAll((List<Change>) r[1]);
            checkReferences(o.db, all);
        }
        o.changes = List.of();
        return o;
    }

    // merging concurrent transactions

    static SqlErr conflict() { return SqlErr.of("40001", "could not serialize access due to concurrent update"); }

    static List<String> names(List<?> xs) {
        List<String> out = new ArrayList<>();
        for (Object x : xs) out.add(x instanceof Check k ? k.name : ((Fk) x).name);
        return out;
    }

    /** mine's row changes since base applied on top of theirs. rows untouched by a side are the same object in all three */
    static Table mergeTable(Table b, Table m, Table t) {
        PVec baseRows = b.rows, myRows = m.rows, theirRows = t.rows;
        int n = baseRows.count();
        if (!(Objects.equals(b.schemaKey, m.schemaKey) && Objects.equals(m.schemaKey, t.schemaKey)
            && b.columns.equals(m.columns) && m.columns.equals(t.columns)
            && names(b.checks).equals(names(m.checks)) && names(m.checks).equals(names(t.checks))
            && names(b.fks).equals(names(m.fks)) && names(m.fks).equals(names(t.fks))
            && n <= myRows.count() && n <= theirRows.count()))
            throw conflict();
        PVec.Builder acc = theirRows.asTransient();
        for (int i = 0; i < n; i++) {
            Object br = baseRows.nth(i), mr = myRows.nth(i);
            if (br == mr) continue;
            if (br == theirRows.nth(i)) acc = acc.assocN(i, mr);
            else throw conflict();
        }
        for (int i = n; i < myRows.count(); i++) acc = acc.conj(myRows.nth(i));
        PVec rows = acc.persistent();
        Table out = t.copy();
        out.rows = rows;
        List<Object[]> all = new ArrayList<>(rows.count());
        for (Object r : rows) all.add((Object[]) r);
        out.uniques = indexRows(emptyIndexes(t.uniques), all, 0);
        return out;
    }

    static PMap pick(PMap b, PMap m, PMap t) {
        if (b == m) return t;
        if (b == t) return m;
        if (m.equals(t)) return m;
        throw conflict();
    }

    /** applies the changes a transaction made since base onto theirs, the db committed since */
    public static Db mergeDb(Db base, Db mine, Db theirs) {
        if (base == theirs) return mine;
        Set<String> names = new LinkedHashSet<>();
        for (Table x : base.tableList()) names.add(x.name);
        for (Table x : mine.tableList()) names.add(x.name);
        for (Table x : theirs.tableList()) names.add(x.name);
        Set<String> mineChanged = new HashSet<>(), theirsChanged = new HashSet<>();
        for (String n : names) {
            if (base.table(n) != mine.table(n)) mineChanged.add(n);
            if (base.table(n) != theirs.table(n)) theirsChanged.add(n);
        }
        PMap tables = PMap.EMPTY;
        for (String n : names) {
            Table b = base.table(n), m = mine.table(n), t = theirs.table(n);
            Table merged;
            if (!mineChanged.contains(n)) merged = t;
            else if (!theirsChanged.contains(n)) merged = m;
            else if (b == null || m == null || t == null) throw conflict();
            else merged = mergeTable(b, m, t);
            if (merged != null) tables = tables.assoc(n, merged);
        }
        java.util.Set<String> schemas = base.schemas.equals(mine.schemas) ? theirs.schemas
            : base.schemas.equals(theirs.schemas) || mine.schemas.equals(theirs.schemas) ? mine.schemas : null;
        if (schemas == null) throw conflict();
        Db db = new Db(schemas, tables, pick(base.sequences, mine.sequences, theirs.sequences), pick(base.indexes, mine.indexes, theirs.indexes),
            pick(base.types, mine.types, theirs.types), pick(base.views, mine.views, theirs.views));
        // a foreign key between a table one side changed and a table the other changed is rechecked
        Set<String> linked = new LinkedHashSet<>();
        for (Table t : db.tableList()) for (Fk fk : t.fks) {
            String child = t.name, parent = fk.refTable;
            if ((mineChanged.contains(child) && theirsChanged.contains(parent)) || (theirsChanged.contains(child) && mineChanged.contains(parent))
                || (mineChanged.contains(child) && theirsChanged.contains(child)))
                linked.add(child);
        }
        for (String child : linked) checkReferences(db, List.of(new Change(child, null, List.of(), db.table(child).liveRows())));
        return db;
    }

    // alter table

    /** recomputes everything derived from a table's columns after ALTER TABLE */
    static Db rebuildTable(Db db, Table t0) {
        String name = t0.name;
        Table t = t0.copy();
        t.colIndex = Table.colIndex(t.columns);
        Map<String, Integer> ci = t.colIndex;
        List<Entry> scope = Planner.tableScope(t, name);
        List<Unique> uniques = new ArrayList<>();
        for (Unique u : t.uniques) {
            M def = u.indexOnly ? db.index(u.name) : null;
            Unique base;
            if (def != null) base = uniqueFromIndex(db, t, def);
            else {
                base = u.copy();
                base.idxs = u.columns.stream().mapToInt(ci::get).toArray();
            }
            uniques.add(indexAll(base, t.rows));
        }
        List<Fk> fks = new ArrayList<>();
        for (Fk fk0 : t.fks) {
            Fk fk = fk0.copy();
            fk.idxs = fk.columns.stream().mapToInt(ci::get).toArray();
            if (name.equals(fk.refTable)) fk.refIdxs = fk.refColumns.stream().mapToInt(ci::get).toArray();
            fks.add(fk);
        }
        Planner p = new Planner(db, null);
        List<Check> checks = mapv(t.checks, k -> new Check(k.name, k.expr, p.compile(scope, k.expr).f));
        t.uniques = uniques;
        t.fks = fks;
        t.checks = checks;
        t.generated = generatedFns(db, t);
        t.routing = t.partitionBy != null && t.partitionOf == null ? Partitions.routing(db, t) : null;
        t.schemaKey = Table.schemaKey(name, t.columns, uniques);
        PMap tables = mapTables(db, other -> {
            boolean any = false;
            for (Fk fk : other.fks) if (name.equals(fk.refTable)) any = true;
            if (!any) return other;
            Table o = other.copy();
            o.fks = mapv(other.fks, fk -> {
                if (!name.equals(fk.refTable)) return fk;
                Fk x = fk.copy();
                x.refIdxs = fk.refColumns.stream().mapToInt(ci::get).toArray();
                return x;
            });
            return o;
        });
        return db.withTables(tables).putTable(name, t);
    }

    static int columnPosition(Table t, String col) {
        Integer i = t.col(col);
        if (i == null) throw SqlErr.of("42703", "column \"%s\" of relation \"%s\" does not exist", col, t.name);
        return i;
    }

    /** fails when an existing row holds null in the column at i */
    static void nullsIn(Table t, int i, String col) {
        for (Object r : t.rows) if (r != null && ((Object[]) r)[i] == null)
            throw SqlErr.of("23502", "column \"%s\" of relation \"%s\" contains null values", col, t.name);
    }

    static boolean readsColumn(Object ast, String col) {
        boolean[] found = {false};
        Parser.walk(ast, x -> { if (x instanceof Node n && n.is("col") && col.equals(n.get(1))) found[0] = true; });
        return found[0];
    }

    static Object renameInAst(Object ast, String from, String to) {
        return Parser.transform(ast, x -> x instanceof Node n && n.is("col") && from.equals(n.get(1)) ? Node.of("col", n.get(0), to) : x);
    }

    /** one select's sources: qualifiers naming the target table, all qualifiers, and whether an unqualified column resolves here */
    record ColScope(Set<String> target, Set<String> quals, boolean provides) {}

    /** applies f to the column references in a view query that resolve to table's column col; a star over the table counts too */
    static Object mapTableColumn(Db db, Object x, String table, String col, Function<Node, Node> f, List<ColScope> scopes) {
        if (x instanceof Node n) {
            if (n.is("col") && col.equals(n.get(1))) {
                String qual = (String) n.get(0);
                for (int i = scopes.size() - 1; i >= 0; i--) {
                    ColScope s = scopes.get(i);
                    if (qual == null ? s.provides() : s.quals().contains(qual))
                        return (qual == null ? !s.target().isEmpty() : s.target().contains(qual)) ? f.apply(n) : n;
                }
                return n;
            }
            Object[] args = new Object[n.a.length];
            for (int i = 0; i < args.length; i++) args[i] = mapTableColumn(db, n.a[i], table, col, f, scopes);
            return new Node(n.op, args);
        }
        if (x instanceof List<?> l) return mapv(l, v -> mapTableColumn(db, v, table, col, f, scopes));
        if (!(x instanceof M m)) return x;
        List<ColScope> inner = scopes;
        if (m.containsKey("items")) {
            List<M> sources = new ArrayList<>();
            if (m.m("from") != null) sources.add(m.m("from"));
            for (Object j : m.l("joins")) if (((M) j).m("item") != null) sources.add(((M) j).m("item"));
            Set<String> target = new HashSet<>(), quals = new HashSet<>();
            boolean provides = false;
            for (M item : sources) {
                String qual = item.has("alias") ? item.s("alias") : item.has("table") ? Names.bare(item.s("table")) : null;
                if (qual != null) quals.add(qual);
                List<String> aliases = item.l("columns");
                if (table.equals(item.s("table")) && aliases.isEmpty()) { target.add(qual); provides = true; continue; }
                Table other = db.table(item.s("table"));
                View view = other == null ? db.view(item.s("table")) : null;
                // sources whose columns are unknown here are assumed to have it, so outer references are left alone
                provides |= !aliases.isEmpty() ? aliases.contains(col)
                        : other != null ? other.col(col) != null : view != null ? view.columns.contains(col) : true;
            }
            for (M item : m.<M>l("items"))
                if ("all".equals(item.s("kind")) && (item.has("table") ? target.contains(item.s("table")) : !target.isEmpty()))
                    f.apply(Node.of("col", item.get("table"), col));
            inner = new ArrayList<>(scopes);
            inner.add(new ColScope(target, quals, provides));
        }
        M out = new M();
        for (Map.Entry<String, Object> e : m.entrySet()) out.put(e.getKey(), mapTableColumn(db, e.getValue(), table, col, f, inner));
        return out;
    }

    static Db addConstraint(Db db, Table t, M c, Ctx ctx) {
        String name = t.name;
        Set<String> names = new HashSet<>();
        for (Unique u : t.uniques) names.add(u.name);
        for (Fk fk : t.fks) names.add(fk.name);
        for (Check k : t.checks) names.add(k.name);
        String type = c.s("type");
        if (c.has("name")) {
            if (("primary-key".equals(type) || "unique".equals(type)) && relationExists(db, sibling(name, c.s("name"))))
                throw SqlErr.of("42P07", "relation \"%s\" already exists", c.s("name"));
            if (names.contains(c.s("name")))
                throw SqlErr.of("42710", "constraint \"%s\" for relation \"%s\" already exists", c.s("name"), name);
        }
        switch (type) {
            case "primary-key": case "unique": {
                Unique u = uniqueConstraints(name, List.of(), List.of(c)).get(0);
                if (u.primary) for (Unique x : t.uniques) if (x.primary) throw SqlErr.of("42P16", "multiple primary keys for table \"%s\" are not allowed", name);
                for (String col : u.columns) if (t.col(col) == null) throw SqlErr.of("42703", "column \"%s\" named in key does not exist", col);
                Set<String> pk = u.primary ? new HashSet<>(u.columns) : Set.of();
                for (String col : pk) nullsIn(t, t.col(col), col);
                Table nt = t.copy();
                nt.columns = mapv(t.columns, col -> pk.contains(col.name) ? col.withNotNull(true) : col);
                nt.uniques = plus(t.uniques, u);
                return rebuildTable(db, nt);
            }
            case "foreign-key": {
                Fk fk = foreignKeys(db, name, t.columns, t.colIndex, t.uniques, List.of(), List.of(c)).get(0);
                Table nt = t.copy();
                nt.fks = plus(t.fks, fk);
                Db d = rebuildTable(db, nt);
                checkReferences(d, List.of(new Change(name, null, List.of(), t.liveRows())));
                return d;
            }
            default: {
                Check chk = checkConstraints(db, name, t.columns, List.of(), List.of(c)).get(0);
                for (Object r : t.rows)
                    if (r != null && Boolean.FALSE.equals(chk.f.ev((Object[]) r, ctx)))
                        throw SqlErr.of("23514", "check constraint \"%s\" of relation \"%s\" is violated by some row", chk.name, name);
                Table nt = t.copy();
                nt.checks = plus(t.checks, chk);
                return rebuildTable(db, nt);
            }
        }
    }

    static Db addColumn(Db db, Table t, M a, Ctx ctx) {
        String name = t.name;
        M def = a.m("column");
        String colName = def.s("name");
        if (def.has("generated")) throw SqlErr.unsupported("ADD COLUMN ... GENERATED ALWAYS AS");
        if (t.col(colName) != null) {
            if (a.b("if-not-exists")) return db;
            throw SqlErr.of("42701", "column \"%s\" of relation \"%s\" already exists", colName, name);
        }
        checkType(db, (Type) def.get("type"));
        if (def.has("default") && Planner.containsSubquery(def.get("default"))) throw SqlErr.of("0A000", "cannot use subquery in DEFAULT expression");
        Column col = column(def);
        if (def.b("serial") || def.has("identity")) {
            String sq = freeSequenceName(db, name + "_" + colName + "_seq", true);
            db = db.putSequence(sq, makeSequence(sq, M.of("type", sequenceTypeName(col.type)), List.of(name, colName), null));
            col = col.withSequence(sq);
        }
        if (def.b("primary-key")) col = col.withNotNull(true);
        X dflt = col.dflt == null ? null : new Planner(db, null).compile(List.of(), col.dflt);
        // existing rows get the default, evaluated once per row like postgres
        Ctx c = ctx.withDb(db);
        PVec.Builder rows = PVec.EMPTY.asTransient();
        for (Object r : t.rows) {
            if (r == null) { rows = rows.conj(null); continue; }
            Object v = defaultValue(col, dflt, c);
            if (v == null && col.notNull) throw SqlErr.of("23502", "column \"%s\" of relation \"%s\" contains null values", colName, name);
            rows = rows.conj(Ops.append((Object[]) r, v));
        }
        Table nt = t.copy();
        nt.columns = plus(t.columns, col);
        nt.rows = rows.persistent();
        db = rebuildTable(db, nt);
        List<M> constraints = new ArrayList<>();
        if (def.b("primary-key")) constraints.add(M.of("type", "primary-key", "columns", List.of(colName)));
        if (def.b("unique")) constraints.add(M.of("type", "unique", "columns", List.of(colName)));
        for (M r : def.<M>l("references")) constraints.add(r.with("type", "foreign-key").with("columns", List.of(colName)));
        for (M k : def.<M>l("checks")) constraints.add(k.with("type", "check").with("col", colName));
        for (M k : constraints) db = addConstraint(db, db.table(name), k, ctx);
        return db;
    }

    static Object[] cut(Object[] row, int i) {
        Object[] out = new Object[row.length - 1];
        System.arraycopy(row, 0, out, 0, i);
        System.arraycopy(row, i + 1, out, i, row.length - i - 1);
        return out;
    }

    static Db dropColumn(Db db, Table t, M a) {
        String colName = a.s("column");
        if (t.col(colName) == null) {
            if (a.b("if-exists")) return db;
            throw SqlErr.of("42703", "column \"%s\" of relation \"%s\" does not exist", colName, t.name);
        }
        String name = t.name;
        int i = t.col(colName);
        Set<String> droppedIndexes = new HashSet<>();
        for (M d : db.indexList()) {
            if (!name.equals(d.s("table"))) continue;
            boolean uses = readsColumn(d.get("where"), colName);
            for (M e : d.<M>l("elements")) if (colName.equals(e.s("column")) || readsColumn(e.get("expr"), colName)) uses = true;
            if (uses) droppedIndexes.add(d.s("name"));
        }
        Set<String> droppedUniques = new HashSet<>();
        for (Unique u : t.uniques) if ((u.columns != null && u.columns.contains(colName)) || droppedIndexes.contains(u.name)) droppedUniques.add(u.name);
        java.util.function.Predicate<Fk> depends = fk -> name.equals(fk.refTable) && fk.refColumns.contains(colName);
        boolean dependents = false;
        for (Table other : db.tableList()) for (Fk fk : other.fks) if (depends.test(fk)) dependents = true;
        Set<String> readers = new LinkedHashSet<>();
        for (View v : db.viewList())
            if (v.depends.contains(name)) mapTableColumn(db, v.query, name, colName, n -> { readers.add(v.name); return n; }, List.of());
        if (!readers.isEmpty()) {
            if (!a.b("cascade")) throw SqlErr.of("2BP01", "cannot drop column %s of table %s because other objects depend on it", colName, name);
            readers.addAll(dependentViews(db, readers));
            db = db.withViews(Db.without(db.views, readers));
        }
        if (dependents && !a.b("cascade")) throw SqlErr.of("2BP01", "cannot drop column %s of table %s because other objects depend on it", colName, name);
        Table nt = t.copy();
        List<Column> cols = new ArrayList<>(t.columns);
        cols.remove(i);
        nt.columns = cols;
        PVec.Builder rows = PVec.EMPTY.asTransient();
        for (Object r : t.rows) rows = rows.conj(r == null ? null : cut((Object[]) r, i));
        nt.rows = rows.persistent();
        nt.uniques = keep(t.uniques, u -> !droppedUniques.contains(u.name));
        nt.fks = keep(t.fks, fk -> !(fk.columns.contains(colName) || depends.test(fk)));
        nt.checks = keep(t.checks, k -> !readsColumn(k.expr, colName));
        PMap tables = mapTables(db, other -> {
            boolean any = false;
            for (Fk fk : other.fks) if (depends.test(fk)) any = true;
            if (!any) return other;
            Table o = other.copy();
            o.fks = keep(other.fks, fk -> !depends.test(fk));
            return o;
        });
        PMap sqs = db.sequences;
        for (Sequence s : db.sequenceList()) if (List.of(name, colName).equals(s.ownedBy)) sqs = sqs.without(s.name);
        db = db.withTables(tables).withIndexes(Db.without(db.indexes, droppedIndexes)).withSequences(sqs);
        return rebuildTable(db, nt);
    }

    static Db renameColumn(Db db, Table t, M a) {
        String from = a.s("from"), to = a.s("to");
        columnPosition(t, from);
        if (t.col(to) != null) throw SqlErr.of("42701", "column \"%s\" of relation \"%s\" already exists", to, t.name);
        String name = t.name;
        Function<String, String> ren = x -> from.equals(x) ? to : x;
        Function<List<String>, List<String>> renAll = l -> mapv(l, ren);
        Function<Fk, Fk> refRen = fk -> {
            if (!name.equals(fk.refTable)) return fk;
            Fk x = fk.copy();
            x.refColumns = renAll.apply(fk.refColumns);
            return x;
        };
        Table nt = t.copy();
        nt.columns = mapv(t.columns, c -> c.withName(ren.apply(c.name)));
        nt.uniques = mapv(t.uniques, u -> {
            if (u.columns == null) return u;
            Unique x = u.copy();
            x.columns = renAll.apply(u.columns);
            return x;
        });
        nt.fks = mapv(t.fks, fk -> {
            Fk x = fk.copy();
            x.columns = renAll.apply(fk.columns);
            return refRen.apply(x);
        });
        nt.checks = mapv(t.checks, k -> new Check(k.name, (Node) renameInAst(k.expr, from, to), k.f));
        nt.columns = mapv(nt.columns, col -> col.generated == null ? col : col.withGenerated((Node) renameInAst(col.generated, from, to)));
        PMap tables = mapTables(db, other -> {
            boolean any = false;
            for (Fk fk : other.fks) if (name.equals(fk.refTable)) any = true;
            if (!any) return other;
            Table o = other.copy();
            o.fks = mapv(other.fks, refRen);
            return o;
        });
        PMap ixs = db.indexes;
        for (M d : db.indexList()) {
            if (!name.equals(d.s("table"))) continue;
            M nd = new M(d);
            nd.put("elements", mapv(d.<M>l("elements"), e -> {
                M x = new M(e);
                if (e.has("column")) x.put("column", ren.apply(e.s("column")));
                if (e.has("expr")) x.put("expr", renameInAst(e.get("expr"), from, to));
                return x;
            }));
            if (d.has("where")) nd.put("where", renameInAst(d.get("where"), from, to));
            ixs = ixs.assoc(d.s("name"), nd);
        }
        PMap sqs = db.sequences;
        for (Sequence s : db.sequenceList())
            if (List.of(name, from).equals(s.ownedBy)) { Sequence x = s.copy(); x.ownedBy = List.of(name, to); sqs = sqs.assoc(s.name, x); }
        // views keep their output column names, which come from v.columns
        PMap views = db.views;
        for (View v : db.viewList()) {
            if (!v.depends.contains(name)) continue;
            M q = (M) mapTableColumn(db, v.query, name, from, n -> Node.of("col", n.get(0), to), List.of());
            views = views.assoc(v.name, new View(v.name, q, v.columns, v.types, v.depends));
        }
        return rebuildTable(db.withTables(tables).withIndexes(ixs).withSequences(sqs).withViews(views), nt);
    }

    static Db renameTable(Db db, Table t, M a) {
        String to = a.s("to"), from = t.name;
        if (relationExists(db, to)) throw SqlErr.of("42P07", "relation \"%s\" already exists", to);
        Function<Fk, Fk> refRen = fk -> {
            if (!from.equals(fk.refTable)) return fk;
            Fk x = fk.copy();
            x.refTable = to;
            return x;
        };
        Db d = db.withTables(db.tables.without(from));
        PMap tables = mapTables(d, other -> {
            boolean any = false;
            for (Fk fk : other.fks) if (from.equals(fk.refTable)) any = true;
            if (!any && !from.equals(other.partitionOf)) return other;
            Table o = other.copy();
            o.fks = mapv(other.fks, refRen);
            if (from.equals(other.partitionOf)) o.partitionOf = to;
            return o;
        });
        PMap ixs = db.indexes;
        for (M ix : db.indexList()) if (from.equals(ix.s("table"))) ixs = ixs.assoc(ix.s("name"), ix.with("table", to));
        PMap sqs = db.sequences;
        for (Sequence s : db.sequenceList())
            if (s.ownedBy != null && from.equals(s.ownedBy.get(0))) { Sequence x = s.copy(); x.ownedBy = List.of(to, s.ownedBy.get(1)); sqs = sqs.assoc(s.name, x); }
        // views keep reading the table under its old name as an alias
        PMap views = db.views;
        for (View v : db.viewList()) {
            M q = (M) Parser.transform(v.query, x -> {
                if (x instanceof M m && from.equals(m.get("table")) && !m.containsKey("kind") && !m.containsKey("op")) {
                    M y = new M(m);
                    y.put("table", to);
                    if (!y.has("alias")) y.put("alias", Names.bare(from));
                    return y;
                }
                return x;
            });
            views = views.assoc(v.name, new View(v.name, q, v.columns, v.types, mapv(v.depends, n -> from.equals(n) ? to : n)));
        }
        Table nt = t.copy();
        nt.name = to;
        nt.fks = mapv(t.fks, refRen);
        // partitions now name the new table, so it must be present while routing is rebuilt
        if (nt.partitionBy != null) tables = tables.assoc(to, nt);
        return rebuildTable(d.withTables(tables).withIndexes(ixs).withSequences(sqs).withViews(views), nt);
    }

    static Db alterColumnType(Db db, Table t, M a, Ctx ctx) {
        String colName = a.s("column");
        int i = columnPosition(t, colName);
        Column col = t.columns.get(i);
        Type type = (Type) a.get("type");
        int[] args = (int[]) a.get("args");
        checkType(db, type);
        Column nc = col.withType(type, args);
        Function<Object[], Object> convert;
        if (a.has("using")) {
            X x = new Planner(db, null).compile(Planner.tableScope(t, t.name), a.n("using"));
            convert = row -> assign(nc, x, ctx, row);
        } else {
            if (!Values.assignable(col.type, type))
                throw SqlErr.of("42804", "column \"%s\" cannot be cast automatically to type %s", colName, type.pgName);
            convert = row -> Values.coerce(row[i], type, args);
        }
        PVec.Builder rows = PVec.EMPTY.asTransient();
        for (Object r : t.rows) {
            if (r == null) { rows = rows.conj(null); continue; }
            Object[] row = ((Object[]) r).clone();
            row[i] = convert.apply((Object[]) r);
            rows = rows.conj(row);
        }
        Table nt = t.copy();
        nt.rows = rows.persistent();
        List<Column> cols = new ArrayList<>(t.columns);
        cols.set(i, nc);
        nt.columns = cols;
        return rebuildTable(db, nt);
    }

    static Db setDefault(Db db, Table t, M a, Ctx ctx) {
        String colName = a.s("column");
        int i = columnPosition(t, colName);
        Column col = t.columns.get(i);
        Node dflt = a.n("default");
        if (dflt != null) {
            if (Planner.containsSubquery(dflt)) throw SqlErr.of("0A000", "cannot use subquery in DEFAULT expression");
            X x = new Planner(db, null).compile(List.of(), dflt);
            if (!Values.assignable(x.type, col.type))
                throw SqlErr.of("42804", "column \"%s\" is of type %s but default expression is of type %s", colName, col.type.pgName, x.type.pgName);
            // an untyped literal is converted now, so a bad one fails here
            if (x.type == Type.UNKNOWN) Values.coerce(x.f.ev(Ctx.NO_ROW, ctx), col.type, col.args);
        }
        // a new default replaces a serial column's sequence
        Table nt = t.copy();
        List<Column> cols = new ArrayList<>(t.columns);
        cols.set(i, col.withDefault(dflt));
        nt.columns = cols;
        return rebuildTable(db, nt);
    }

    static Db setNotNull(Db db, Table t, M a) {
        String colName = a.s("column");
        int i = columnPosition(t, colName);
        boolean notNull = a.b("not-null");
        if (notNull) nullsIn(t, i, colName);
        else for (Unique u : t.uniques) if (u.primary && u.columns.contains(colName)) throw SqlErr.of("42P16", "column \"%s\" is in a primary key", colName);
        Table nt = t.copy();
        List<Column> cols = new ArrayList<>(t.columns);
        cols.set(i, cols.get(i).withNotNull(notNull));
        nt.columns = cols;
        return rebuildTable(db, nt);
    }

    static Db dropConstraint(Db db, Table t, M a) {
        String cName = a.s("name"), name = t.name;
        Unique u = null;
        for (Unique x : t.uniques) if (cName.equals(x.name) && !x.indexOnly) u = x;
        if (u != null) {
            Set<String> cols = new HashSet<>(u.columns);
            java.util.function.Predicate<Fk> depends = fk -> name.equals(fk.refTable) && cols.equals(new HashSet<>(fk.refColumns));
            boolean dependents = false;
            for (Table other : db.tableList()) for (Fk fk : other.fks) if (depends.test(fk)) dependents = true;
            if (dependents && !a.b("cascade"))
                throw SqlErr.of("2BP01", "cannot drop constraint %s on table %s because other objects depend on it", cName, name);
            PMap tables = mapTables(db, other -> {
                boolean any = false;
                for (Fk fk : other.fks) if (depends.test(fk)) any = true;
                if (!any) return other;
                Table o = other.copy();
                o.fks = keep(other.fks, fk -> !depends.test(fk));
                return o;
            });
            Table nt = db.withTables(tables).table(name).copy();
            nt.uniques = keep(t.uniques, x -> !cName.equals(x.name));
            nt.fks = keep(nt.fks, fk -> !depends.test(fk));
            return rebuildTable(db.withTables(tables), nt);
        }
        for (Fk fk : t.fks) if (cName.equals(fk.name)) {
            Table nt = t.copy();
            nt.fks = keep(t.fks, x -> !cName.equals(x.name));
            return rebuildTable(db, nt);
        }
        for (Check k : t.checks) if (cName.equals(k.name)) {
            Table nt = t.copy();
            nt.checks = keep(t.checks, x -> !cName.equals(x.name));
            return rebuildTable(db, nt);
        }
        if (a.b("if-exists")) return db;
        throw SqlErr.of("42704", "constraint \"%s\" of relation \"%s\" does not exist", cName, name);
    }

    static Db renameConstraint(Db db, Table t, M a) {
        String from = a.s("from"), to = a.s("to"), name = t.name;
        Unique u = null;
        for (Unique x : t.uniques) if (from.equals(x.name) && !x.indexOnly) u = x;
        boolean named = u != null;
        for (Fk fk : t.fks) if (from.equals(fk.name)) named = true;
        for (Check k : t.checks) if (from.equals(k.name)) named = true;
        if (!named) throw SqlErr.of("42704", "constraint \"%s\" for table \"%s\" does not exist", from, name);
        boolean taken = u != null && relationExists(db, sibling(name, to));
        for (Unique x : t.uniques) if (to.equals(x.name)) taken = true;
        for (Fk fk : t.fks) if (to.equals(fk.name)) taken = true;
        for (Check k : t.checks) if (to.equals(k.name)) taken = true;
        if (taken) {
            if (u != null) throw SqlErr.of("42P07", "relation \"%s\" already exists", to);
            throw SqlErr.of("42710", "constraint \"%s\" for relation \"%s\" already exists", to, name);
        }
        Table nt = t.copy();
        nt.uniques = mapv(t.uniques, x -> { if (!from.equals(x.name)) return x; Unique y = x.copy(); y.name = to; return y; });
        nt.fks = mapv(t.fks, x -> { if (!from.equals(x.name)) return x; Fk y = x.copy(); y.name = to; return y; });
        nt.checks = mapv(t.checks, x -> from.equals(x.name) ? new Check(to, x.expr, x.f) : x);
        return rebuildTable(db, nt);
    }

    static Outcome alterTable(Db db, M stmt, Ctx ctx) {
        String table = stmt.s("table");
        if (stmt.b("if-exists") && db.table(table) == null) return Outcome.ddl(db);
        findTable(db, table);
        for (M a : stmt.<M>l("actions")) {
            Table t = findTable(db, table);
            if (a.s("action").equals("attach-partition")) { db = Partitions.attach(db, t, a.s("child"), a.m("bound")); continue; }
            if (t.partitionOf != null) { db = alterPartition(db, t, a, ctx); continue; }
            switch (a.s("action")) {
                case "add-column": db = addColumn(db, t, a, ctx); break;
                case "add-constraint": db = addConstraint(db, t, a.m("constraint"), ctx); break;
                case "drop-column": db = dropColumn(db, t, a); break;
                case "drop-constraint": db = dropConstraint(db, t, a); break;
                case "rename-column": db = renameColumn(db, t, a); break;
                case "rename-constraint": db = renameConstraint(db, t, a); break;
                case "rename-table": db = renameTable(db, t, a); table = a.s("to"); break;
                case "alter-type": db = alterColumnType(db, t, a, ctx); break;
                case "set-default": db = setDefault(db, t, a, ctx); break;
                case "not-null": db = setNotNull(db, t, a); break;
                case "replica-identity": break;
                default: throw SqlErr.unsupported("ALTER TABLE action %s", a.s("action"));
            }
        }
        return Outcome.ddl(db);
    }

    /** a partition's rows live in its root, so its constraints and defaults go there, limited to its rows */
    static Db alterPartition(Db db, Table t, M a, Ctx ctx) {
        Table root = Partitions.root(db, t);
        switch (a.s("action")) {
            case "add-constraint": {
                M c = a.m("constraint");
                String type = c.s("type");
                if (type.equals("primary-key") || type.equals("unique")) {
                    String bare = Names.bare(t.name);
                    String name = c.has("name") ? c.s("name") : type.equals("primary-key") ? bare + "_pkey" : bare + "_" + String.join("_", c.<String>l("columns")) + "_key";
                    return Partitions.uniqueIndex(db, t, sibling(t.name, name), mapv(c.<String>l("columns"), col -> M.of("column", col)), null, c.b("nulls-not-distinct"));
                }
                if (type.equals("check")) return addConstraint(db, root, c.with("expr", Partitions.guarded(db, t, c.n("expr"))), ctx);
                return addConstraint(db, root, c, ctx);
            }
            case "set-default": {
                Column col = root.col(a.s("column")) == null ? null : root.columns.get(root.col(a.s("column")));
                return col != null && col.dflt == null && col.sequence == null ? setDefault(db, root, a, ctx) : db;
            }
            // the root's columns decide
            case "not-null": case "replica-identity": return db;
            default: throw SqlErr.unsupported("ALTER TABLE action %s on a partition", a.s("action"));
        }
    }

    static Outcome renameEnumValue(Db db, M stmt) {
        String name = stmt.s("name"), from = stmt.s("from"), to = stmt.s("to");
        EnumDef e = db.enumDef(name);
        if (e == null) throw SqlErr.of("42704", "type \"%s\" does not exist", name);
        if (!e.positions.containsKey(from)) throw SqlErr.of("22023", "\"%s\" is not an existing enum label", from);
        if (e.positions.containsKey(to)) throw SqlErr.of("42710", "enum label \"%s\" already exists", to);
        db = db.withTypes(db.types.assoc(name, new EnumDef(mapv(e.labels, l -> from.equals(l) ? to : l))));
        Function<Object, Object> swap = v -> v instanceof List<?> l ? mapv(l, x -> from.equals(x) ? to : x) : from.equals(v) ? to : v;
        for (Table t : new ArrayList<>(db.tableList())) {
            List<Integer> idxs = new ArrayList<>();
            for (int i = 0; i < t.columns.size(); i++) if (name.equals(enumBase(t.columns.get(i).type).enumName)) idxs.add(i);
            if (idxs.isEmpty()) continue;
            PVec.Builder rows = PVec.EMPTY.asTransient();
            for (Object r : t.rows) {
                if (r == null) { rows = rows.conj(null); continue; }
                Object[] row = ((Object[]) r).clone();
                for (int i : idxs) row[i] = swap.apply(row[i]);
                rows = rows.conj(row);
            }
            Table nt = t.copy();
            nt.rows = rows.persistent();
            db = rebuildTable(db, nt);
        }
        return Outcome.ddl(db);
    }

    // views

    static List<String> viewDepends(Db db, M query) {
        return keep(Planner.referencedTables(query), n -> db.table(n) != null || db.view(n) != null);
    }

    static List<String> queryColumnNames(List<String> names, List<Out> outs, String tooMany) {
        int nn = names == null ? 0 : names.size();
        if (nn > outs.size()) throw SqlErr.of("42601", tooMany);
        List<String> cols = new ArrayList<>();
        if (names != null) cols.addAll(names);
        for (int i = nn; i < outs.size(); i++) cols.add(outs.get(i).label);
        String dup = duplicate(cols);
        if (dup != null) throw SqlErr.of("42701", "column \"%s\" specified more than once", dup);
        return cols;
    }

    static Type storedType(Type t) { return t == Type.UNKNOWN || t == Type.DYNAMIC ? Type.TEXT : t; }

    static Outcome createView(Db db, M stmt) {
        String name = stmt.s("name");
        View existing = db.view(name);
        if (relationExists(db, name) && !(stmt.b("replace") && existing != null)) throw SqlErr.of("42P07", "relation \"%s\" already exists", name);
        M query = stmt.m("query");
        Plan plan = new Planner(db, null).planQuery(query);
        List<String> cols = queryColumnNames((List<String>) stmt.get("columns"), plan.outs, "CREATE VIEW specifies more column names than columns");
        List<Type> types = mapv(plan.outs, o -> storedType(o.type));
        if (existing != null) {
            if (cols.size() < existing.columns.size()) throw SqlErr.of("42P16", "cannot drop columns from view");
            for (int i = 0; i < existing.columns.size(); i++) {
                String old = existing.columns.get(i), nw = cols.get(i);
                if (!old.equals(nw)) throw SqlErr.of("42P16", "cannot change name of view column \"%s\" to \"%s\"", old, nw);
                if (existing.types.get(i) != types.get(i))
                    throw SqlErr.of("42P16", "cannot change data type of view column \"%s\" from %s to %s", old, existing.types.get(i).pgName, types.get(i).pgName);
            }
        }
        return Outcome.ddl(db.withViews(db.views.assoc(name, new View(name, query, cols, types, viewDepends(db, query)))));
    }

    static Outcome dropView(Db db, M stmt) {
        List<String> tables = stmt.l("tables");
        for (String n : tables) {
            if (db.view(n) != null) continue;
            if (db.table(n) != null) throw SqlErr.of("42809", "\"%s\" is not a view", n);
            if (!stmt.b("if-exists")) throw SqlErr.of("42P01", "view \"%s\" does not exist", n);
        }
        Db d0 = db;
        List<String> names = keep(tables, n -> d0.view(n) != null);
        db = dropDependentViews(db, names, stmt.b("cascade"));
        return Outcome.ddl(db.withViews(Db.without(db.views, names)));
    }

    static Outcome createTableAs(Db db, M stmt, Ctx c) {
        String table = stmt.s("table");
        if (stmt.b("if-not-exists") && relationExists(db, table)) return Outcome.ddl(db);
        Plan plan = new Planner(db, c.paramTypes).planQuery(stmt.m("query"));
        List<String> cols = queryColumnNames((List<String>) stmt.get("columns"), plan.outs, "too many column names were specified");
        List<M> defs = new ArrayList<>();
        for (int i = 0; i < cols.size(); i++) defs.add(M.of("name", cols.get(i), "type", storedType(plan.outs.get(i).type)));
        Db d = createTable(db, M.of("table", table, "columns", defs, "constraints", List.of())).db;
        List<Object[]> rows = new ArrayList<>();
        if (stmt.b("with-data")) {
            List<Type> from = Query.outTypes(plan), to = mapv(defs, x -> (Type) x.get("type"));
            for (Object[] r : Query.run(d, plan, c)) rows.add(Query.conformRow(r, from, to));
        }
        Table nt = d.table(table).copy();
        nt.rows = Table.vec(rows);
        if (stmt.b("matview")) nt.refreshQuery = stmt.m("query");
        Outcome o = Outcome.ddl(d.putTable(table, nt));
        o.updateCount = rows.size();
        return o;
    }

    /** a materialized view is a table filled from its query, refilled by REFRESH */
    static Outcome refreshMatview(Db db, M stmt, Ctx c) {
        Table t = findTable(db, stmt.s("table"));
        if (t.refreshQuery == null) throw SqlErr.of("0A000", "\"%s\" is not a materialized view", t.name);
        List<Object[]> rows = new ArrayList<>();
        if (stmt.b("with-data")) {
            Plan plan = new Planner(db, c.paramTypes).planQuery(t.refreshQuery);
            List<Type> from = Query.outTypes(plan), to = mapv(t.columns, col -> col.type);
            for (Object[] r : Query.run(db, plan, c)) rows.add(Query.conformRow(r, from, to));
        }
        Table nt = t.copy();
        nt.rows = Table.vec(rows);
        nt.uniques = indexRows(emptyIndexes(t.uniques), rows, 0);
        return Outcome.ddl(db.putTable(t.name, nt));
    }

    static Outcome select(Db db, M stmt, Ctx c) {
        Plan plan = cachedPlan(db, stmt, null, c.paramTypes, () -> new Planner(db, c.paramTypes).planQuery(stmt));
        Outcome o = new Outcome(db);
        o.result = Result.of(plan.outs, Query.run(db, plan, c));
        return o;
    }

    /** a new execution context. params are 1-based; untyped marks parameters sent without a type */
    public static Ctx context(Object[] params, Map<Integer, Type> untyped, Object now, Object returnKeys, Session session) {
        Ctx c = new Ctx();
        Map<Integer, Type> pt = new HashMap<>();
        // parameters sent untyped (setObject with Types.OTHER) act like literals
        for (int i = 1; i < params.length; i++) pt.put(i, Values.valueType(params[i]));
        // java.time parameters take the stored form; their types come from the original values
        Object[] stored = params.clone();
        for (int i = 1; i < stored.length; i++) {
            Object v = stored[i];
            if (v instanceof java.time.LocalDateTime || v instanceof java.time.OffsetDateTime || v instanceof java.time.LocalDate)
                stored[i] = Values.coerce(v, pt.get(i), null);
        }
        c.params = stored;
        if (untyped != null) pt.putAll(untyped);
        c.paramTypes = pt;
        c.now = now;
        c.returnKeys = returnKeys;
        c.session = session;
        return c;
    }

    // schema resolution

    /** q with each table or view it reads named by its key, so a view keeps reading the
     *  same relations whatever the search_path is when it runs */
    static M qualifyTables(Db db, M q) {
        Set<String> ctes = new HashSet<>();
        Planner.eachMap(q, m -> { for (Object w : m.l("with")) if (w instanceof M wm) ctes.add(wm.s("name")); });
        return (M) Parser.transform(q, x -> {
            if (x instanceof M m && m.get("table") instanceof String t && !m.containsKey("kind") && !m.containsKey("op")
                && !ctes.contains(t)) {
                String k = Names.lookupRel(db, t);
                if (k == null) return x;
                M y = new M(m);
                y.put("table", k);
                if (!y.has("alias")) y.put("alias", Names.bare(t));
                return y;
            }
            return x;
        });
    }

    /** a REFERENCES target; a table may reference itself before it exists */
    static M fkRef(Db db, String self, M c) {
        String rt = c.s("ref-table");
        if (rt == null) return c;
        String k = Names.lookup(db, rt, db::table);
        if (k == null && self.equals(rt)) k = self;
        // unqualified, it is the new table only if the path reaches its schema
        if (k == null && Names.bare(self).equals(rt) && Names.pathSchemas(db).contains(Names.schemaOf(self))) k = self;
        return c.with("ref-table", k != null ? k : rt);
    }

    static M resolveColumn(Db db, String self, M c) {
        M out = c.with("type", Planner.resolveType(db, (Type) c.get("type")));
        if (c.has("references")) out.put("references", mapv(c.<M>l("references"), r -> fkRef(db, self, r)));
        return out;
    }

    /** stmt with the objects it names resolved to their keys. DML keeps the statement as
     *  written in "orig", which its plan is cached under */
    static M resolveStmt(Db db, M stmt) {
        Function<String, String> rel = n -> Names.resolveRel(db, n);
        switch (stmt.s("op")) {
            case "insert": case "update": case "delete": {
                M m = new M(stmt);
                m.put("table", rel.apply(stmt.s("table")));
                m.put("orig", stmt);
                Table target = db.table(m.s("table"));
                if (target != null && target.partitionOf != null) Partitions.rewriteDml(db, m, target);
                return m;
            }
            case "create-partition":
                return stmt.with("table", Names.creationName(db, stmt.s("table"))).with("parent", rel.apply(stmt.s("parent")));
            case "drop-table": case "drop-view": case "truncate":
                return stmt.with("tables", mapv(stmt.<String>l("tables"), rel::apply));
            case "create-table": {
                String t = Names.creationName(db, stmt.s("table"));
                M m = new M(stmt);
                m.put("table", t);
                m.put("columns", mapv(stmt.<M>l("columns"), c -> resolveColumn(db, t, c)));
                m.put("constraints", mapv(stmt.<M>l("constraints"), c -> fkRef(db, t, c)));
                return m;
            }
            case "create-table-as": {
                M m = stmt.with("table", Names.creationName(db, stmt.s("table")));
                // a materialized view's query is kept for REFRESH, so it names its tables in full
                return stmt.b("matview") ? m.with("query", qualifyTables(db, stmt.m("query"))) : m;
            }
            case "refresh-matview": return stmt.with("table", rel.apply(stmt.s("table")));
            case "create-sequence": case "create-type": return stmt.with("name", Names.creationName(db, stmt.s("name")));
            case "create-view": return stmt.with("name", Names.creationName(db, stmt.s("name"))).with("query", qualifyTables(db, stmt.m("query")));
            case "alter-sequence": return stmt.with("name", Names.resolveSequence(db, stmt.s("name")));
            case "drop-sequence": return stmt.with("names", mapv(stmt.<String>l("names"), n -> Names.resolveSequence(db, n)));
            case "alter-type": case "rename-enum-value": return stmt.with("name", Names.resolveType(db, stmt.s("name")));
            case "drop-type": return stmt.with("names", mapv(stmt.<String>l("names"), n -> Names.resolveType(db, n)));
            case "drop-index": return stmt.with("names", mapv(stmt.<String>l("names"), n -> Names.resolveIndex(db, n)));
            case "create-index": {
                String t = rel.apply(stmt.s("table"));
                M m = stmt.with("table", t);
                if (stmt.has("name")) m.put("name", sibling(t, stmt.s("name")));
                return m;
            }
            case "alter-table": {
                String t = rel.apply(stmt.s("table"));
                List<M> actions = mapv(stmt.<M>l("actions"), a -> switch (a.s("action")) {
                    case "rename-table" -> a.with("to", sibling(t, a.s("to")));
                    case "add-constraint" -> a.with("constraint", fkRef(db, t, a.m("constraint")));
                    case "add-column" -> a.with("column", resolveColumn(db, t, a.m("column")));
                    case "alter-type" -> a.with("type", Planner.resolveType(db, (Type) a.get("type")));
                    case "attach-partition" -> a.with("child", rel.apply(a.s("child")));
                    default -> a;
                });
                return stmt.with("table", t).with("actions", actions);
            }
            default: return stmt;
        }
    }

    // schemas

    static Type retype(Type t, Function<String, String> ft) {
        if (t == null) return null;
        Type b = t.isArray() ? t.elem : t;
        if (b.enumName == null) return t;
        Type r = Type.enumType(ft.apply(b.enumName));
        return t.isArray() ? Type.arrayOf(r) : r;
    }

    /** db with relation keys mapped through f and type keys through ft, everywhere they are referenced */
    static Db rekeyDb(Db db, Function<String, String> f, Function<String, String> ft) {
        PMap tables = PMap.EMPTY;
        for (Table t : db.tableList()) {
            Table n = t.copy();
            n.name = f.apply(t.name);
            n.fks = mapv(t.fks, fk -> { Fk x = fk.copy(); x.refTable = f.apply(fk.refTable); return x; });
            n.uniques = mapv(t.uniques, u -> { if (!u.indexOnly) return u; Unique x = u.copy(); x.name = f.apply(u.name); return x; });
            n.columns = mapv(t.columns, c -> new Column(c.name, retype(c.type, ft), c.args, c.notNull, c.dflt,
                c.sequence == null ? null : f.apply(c.sequence), c.identity, c.generated));
            tables = tables.assoc(n.name, n);
        }
        PMap sequences = PMap.EMPTY;
        for (Sequence sq : db.sequenceList()) {
            Sequence x = sq.copy();
            x.name = f.apply(sq.name);
            if (sq.ownedBy != null) x.ownedBy = List.of(f.apply(sq.ownedBy.get(0)), sq.ownedBy.get(1));
            sequences = sequences.assoc(x.name, x);
        }
        PMap indexes = PMap.EMPTY;
        for (M ix : db.indexList()) {
            String k = f.apply(ix.s("name"));
            indexes = indexes.assoc(k, ix.with("name", k).with("table", f.apply(ix.s("table"))));
        }
        PMap views = PMap.EMPTY;
        for (View v : db.viewList()) {
            M q = (M) Parser.transform(v.query, x -> x instanceof M m && m.get("table") instanceof String t
                && !m.containsKey("kind") && !m.containsKey("op") ? m.with("table", f.apply(t)) : x);
            String k = f.apply(v.name);
            views = views.assoc(k, new View(k, q, v.columns, mapv(v.types, t -> retype(t, ft)), mapv(v.depends, f::apply)));
        }
        PMap types = PMap.EMPTY;
        for (Map.Entry<String, EnumDef> e : db.typeMap().entrySet()) types = types.assoc(ft.apply(e.getKey()), e.getValue());
        Db d = db.withTables(tables).withSequences(sequences).withIndexes(indexes).withViews(views).withTypes(types);
        for (Table t : new ArrayList<>(d.tableList())) d = rebuildTable(d, t);
        return d;
    }

    static void checkSchemaName(String s) {
        if (s.startsWith("pg_")) throw SqlErr.of("42939", "unacceptable schema name \"%s\"", s);
    }

    static Outcome createSchema(Db db, M stmt, Ctx c) {
        String schema = stmt.s("name");
        List<M> elements = stmt.l("elements");
        if (stmt.b("if-not-exists") && !elements.isEmpty())
            throw SqlErr.of("0A000", "CREATE SCHEMA IF NOT EXISTS cannot include schema elements");
        if (db.schemas.contains(schema)) {
            if (stmt.b("if-not-exists")) return Outcome.ddl(db);
            throw SqlErr.of("42P06", "schema \"%s\" already exists", schema);
        }
        checkSchemaName(schema);
        Set<String> schemas = new HashSet<>(db.schemas);
        schemas.add(schema);
        db = db.withSchemas(schemas);
        // elements are created in the new schema, which leads the path while they run
        List<String> saved = Names.PATH.get();
        List<String> path = new ArrayList<>();
        path.add(schema);
        path.addAll(saved);
        Names.PATH.set(path);
        try {
            for (M e : elements) {
                String n = e.has("table") ? e.s("table") : e.s("name");
                String other = Names.schemaOf(n);
                if (other != null && !other.equals(schema))
                    throw SqlErr.of("42P15", "CREATE specifies a schema (%s) different from the one being created (%s)", other, schema);
                Ctx ec = c.copy();
                ec.db = db;
                db = dispatch(db, e, ec).db;
            }
        } finally {
            Names.PATH.set(saved);
        }
        return Outcome.ddl(db);
    }

    static List<String> inSchema(Db db, PMap m, String s) {
        List<String> out = new ArrayList<>();
        for (Object k : ((Map<?, ?>) m).keySet()) if (s.equals(Names.schemaOf((String) k))) out.add((String) k);
        return out;
    }

    static Outcome dropSchema(Db db, M stmt) {
        boolean cascade = stmt.b("cascade");
        for (String s : stmt.<String>l("names"))
            if (!stmt.b("if-exists") && !db.schemas.contains(s)) throw SqlErr.of("3F000", "schema \"%s\" does not exist", s);
        for (String s : stmt.<String>l("names")) {
            if (!db.schemas.contains(s)) continue;
            boolean any = false;
            for (PMap m : List.of(db.tables, db.views, db.sequences, db.types, db.indexes)) if (!inSchema(db, m, s).isEmpty()) any = true;
            if (any && !cascade) throw SqlErr.of("2BP01", "cannot drop schema %s because other objects depend on it", s);
            db = dropView(db, M.of("tables", inSchema(db, db.views, s), "if-exists", true, "cascade", true)).db;
            db = dropTable(db, M.of("tables", inSchema(db, db.tables, s), "if-exists", true, "cascade", true)).db;
            db = dropSequence(db, M.of("names", inSchema(db, db.sequences, s), "if-exists", true, "cascade", true)).db;
            db = dropIndex(db, M.of("names", inSchema(db, db.indexes, s), "if-exists", true)).db;
            db = dropType(db, M.of("names", inSchema(db, db.types, s), "if-exists", true, "cascade", true)).db;
            Set<String> schemas = new HashSet<>(db.schemas);
            schemas.remove(s);
            db = db.withSchemas(schemas);
        }
        return Outcome.ddl(db);
    }

    static Outcome renameSchema(Db db, M stmt) {
        String from = stmt.s("name"), to = stmt.s("to");
        Names.checkSchema(db, from);
        if (db.schemas.contains(to)) throw SqlErr.of("42P06", "schema \"%s\" already exists", to);
        checkSchemaName(to);
        Function<String, String> f = k -> k != null && from.equals(Names.schemaOf(k)) ? Names.qualify(to, Names.bare(k)) : k;
        Db d = rekeyDb(db, f, f);
        Set<String> schemas = new HashSet<>(d.schemas);
        schemas.remove(from);
        schemas.add(to);
        return Outcome.ddl(d.withSchemas(schemas));
    }

    /** ALTER ... SET SCHEMA. a table takes its indexes and owned sequences along */
    static Outcome setSchema(Db db, M stmt) {
        String kind = stmt.s("kind"), name = stmt.s("name"), schema = stmt.s("schema");
        String k = switch (kind) {
            case "table" -> Names.lookup(db, name, db::table);
            case "sequence" -> Names.lookup(db, name, db::sequence);
            case "view" -> Names.lookup(db, name, db::view);
            default -> Names.lookup(db, name, db::enumDef);
        };
        if (k == null) {
            if (stmt.b("if-exists")) return Outcome.ddl(db);
            if (kind.equals("type")) throw SqlErr.of("42704", "type \"%s\" does not exist", name);
            throw SqlErr.of("42P01", "relation \"%s\" does not exist", name);
        }
        Names.checkSchema(db, schema);
        if (kind.equals("sequence") && db.sequence(k).ownedBy != null)
            throw SqlErr.of("0A000", "cannot move an owned sequence into another schema");
        if (schema.equals(Names.schemaOf(k))) return Outcome.ddl(db);
        Set<String> moved = new HashSet<>();
        moved.add(k);
        if (kind.equals("table")) {
            for (Sequence sq : db.sequenceList()) if (sq.ownedBy != null && k.equals(sq.ownedBy.get(0))) moved.add(sq.name);
            for (M ix : db.indexList()) if (k.equals(ix.s("table"))) moved.add(ix.s("name"));
        }
        Function<String, String> f = x -> x != null && moved.contains(x) ? Names.qualify(schema, Names.bare(x)) : x;
        for (String m : moved) {
            if (kind.equals("type")) {
                if (db.enumDef(f.apply(m)) != null) throw SqlErr.of("42710", "type \"%s\" already exists in schema \"%s\"", Names.bare(m), schema);
            } else if (relationExists(db, f.apply(m)))
                throw SqlErr.of("42P07", "relation \"%s\" already exists in schema \"%s\"", Names.bare(m), schema);
        }
        return Outcome.ddl(kind.equals("type") ? rekeyDb(db, x -> x, f) : rekeyDb(db, f, x -> x));
    }

    static Outcome show(Db db) {
        Outcome o = new Outcome(db);
        List<Object[]> rows = new ArrayList<>();
        rows.add(new Object[]{Names.pathText(Names.path())});
        o.result = new Result(List.of("search_path"), java.util.Arrays.asList((String) null), List.of(Type.TEXT), rows);
        return o;
    }

    /** data-modifying WITH queries the statement already ran, by name; null until one runs them */
    static final ThreadLocal<Map<String, Cte>> DML_CTES = new ThreadLocal<>();

    static Cte dmlCte(String name) {
        Map<String, Cte> m = DML_CTES.get();
        Cte cte = m == null ? null : m.get(name);
        if (cte == null) throw SqlErr.of("0A000", "WITH clause containing a data-modifying statement must be at the top level");
        return cte;
    }

    /** one data-modifying statement, its foreign keys left for the caller to check */
    static Outcome runDml(Db db, M stmt0, Ctx c) {
        Map<String, Map<String, Integer>> savedEnums = Values.ENUMS.get();
        Values.ENUMS.set(db.enumPositions());
        try {
            M stmt = resolveStmt(db, stmt0);
            switch (stmt.s("op")) {
                case "insert": return insert(db, stmt, c);
                case "update": return updateRows(db, stmt, c);
                default: return deleteRows(db, stmt, c);
            }
        } finally {
            Values.ENUMS.set(savedEnums);
        }
    }

    /**
     * runs the data-modifying WITH queries in order, then the statement, which reads their
     * RETURNING rows. foreign keys are checked once every part has run, as postgres checks
     * them at the end of the statement
     */
    static Outcome executeWithDml(Db db, M stmt, Ctx c) {
        Map<String, Cte> shapes = new HashMap<>();
        List<Change> changes = new ArrayList<>();
        try {
            for (M item : stmt.<M>l("with")) {
                M sub = item.m("dml");
                if (sub == null) continue;
                DML_CTES.set(new HashMap<>(shapes));
                Ctx sc = c.copy();
                sc.returnKeys = null;
                Outcome o = runDml(db, sub, sc);
                Cte cte = new Cte();
                List<String> labels = o.result == null ? List.of() : o.result.labels;
                List<String> columns = new ArrayList<>(item.<String>l("columns"));
                for (int i = columns.size(); i < labels.size(); i++) columns.add(labels.get(i));
                cte.columns = columns;
                cte.types = o.result == null ? List.of() : o.result.types;
                cte.tables = o.result == null ? List.of() : o.result.tables;
                cte.key = java.util.Arrays.asList("dml", item.s("name"));
                c.subqueryCache.put(cte.key, o.result == null ? List.of() : o.result.rows);
                shapes.put(item.s("name"), cte);
                db = o.db;
                changes.addAll(o.changes);
            }
            DML_CTES.set(shapes);
            Outcome o = dispatch(db, stmt, c);
            Outcome all = new Outcome(o.db);
            all.changes = changes;
            o.db = withForeignKeys(all, c).db;
            return o;
        } finally {
            DML_CTES.remove();
        }
    }

    static Outcome dispatch(Db db, M stmt0, Ctx c) {
        if (DML_CTES.get() == null) {
            for (M item : stmt0.<M>l("with")) if (item.has("dml")) return executeWithDml(db, stmt0, c);
        }
        Map<String, Map<String, Integer>> savedEnums = Values.ENUMS.get();
        Values.ENUMS.set(db.enumPositions());
        try {
            M stmt = resolveStmt(db, stmt0);
            switch (stmt.s("op")) {
                case "create-table": return createTable(db, stmt);
                case "drop-table": return dropTable(db, stmt);
                case "insert": return withForeignKeys(insert(db, stmt, c), c);
                case "select": return select(db, stmt, c);
                case "update": return withForeignKeys(updateRows(db, stmt, c), c);
                case "delete": return withForeignKeys(deleteRows(db, stmt, c), c);
                case "truncate": return truncate(db, stmt);
                case "create-sequence": return createSequence(db, stmt);
                case "alter-sequence": return alterSequence(db, stmt);
                case "drop-sequence": return dropSequence(db, stmt);
                case "create-index": return createIndex(db, stmt);
                case "alter-table": return alterTable(db, stmt, c);
                case "create-type": return createType(db, stmt);
                case "alter-type": return alterType(db, stmt);
                case "drop-type": return dropType(db, stmt);
                case "drop-index": return dropIndex(db, stmt);
                case "rename-enum-value": return renameEnumValue(db, stmt);
                case "create-view": return createView(db, stmt);
                case "drop-view": return dropView(db, stmt);
                case "create-table-as": return createTableAs(db, stmt, c);
                case "refresh-matview": return refreshMatview(db, stmt, c);
                case "create-partition": return Partitions.create(db, stmt);
                case "create-schema": return createSchema(db, stmt, c);
                case "drop-schema": return dropSchema(db, stmt);
                case "rename-schema": return renameSchema(db, stmt);
                case "set-schema": return setSchema(db, stmt);
                case "show": return show(db);
                default: throw SqlErr.unsupported("statement %s", stmt.s("op"));
            }
        } finally {
            Values.ENUMS.set(savedEnums);
        }
    }

    /** runs stmt against db */
    public static Outcome execute(Db db, M stmt, Ctx in) {
        Ctx c = in.copy();
        // subqueries read the db as it was when the statement started
        c.db = db;
        c.subqueryCache = new HashMap<>();
        List<String> savedPath = Names.PATH.get();
        Names.PATH.set(c.session != null ? c.session.effectivePath() : Names.DEFAULT_PATH);
        try {
            return dispatch(db, stmt, c);
        } finally {
            Names.PATH.set(savedPath);
        }
    }
}
