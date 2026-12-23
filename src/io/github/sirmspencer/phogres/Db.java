package io.github.sirmspencer.phogres;


import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/** an immutable database value. every write produces a new Db sharing what didn't change */
final class Db {
    final PMap tables, sequences, indexes, types, views;
    final java.util.Set<String> schemas;
    private Map<String, Map<String, Integer>> enumPositions;

    Db(java.util.Set<String> schemas, PMap tables, PMap sequences, PMap indexes, PMap types, PMap views) {
        this.schemas = schemas;
        this.tables = tables; this.sequences = sequences; this.indexes = indexes; this.types = types; this.views = views;
    }

    static final Db EMPTY = new Db(java.util.Set.of("public"), PMap.EMPTY, PMap.EMPTY, PMap.EMPTY, PMap.EMPTY, PMap.EMPTY);

    Table table(String n) { return n == null ? null : (Table) tables.valAt(n); }
    Sequence sequence(String n) { return n == null ? null : (Sequence) sequences.valAt(n); }
    M index(String n) { return n == null ? null : (M) indexes.valAt(n); }
    EnumDef enumDef(String n) { return n == null ? null : (EnumDef) types.valAt(n); }
    View view(String n) { return n == null ? null : (View) views.valAt(n); }

    @SuppressWarnings("unchecked") Collection<Table> tableList() { return ((Map<String, Table>) (Map<?, ?>) tables).values(); }
    @SuppressWarnings("unchecked") Collection<Sequence> sequenceList() { return ((Map<String, Sequence>) (Map<?, ?>) sequences).values(); }
    @SuppressWarnings("unchecked") Collection<M> indexList() { return ((Map<String, M>) (Map<?, ?>) indexes).values(); }
    @SuppressWarnings("unchecked") Collection<View> viewList() { return ((Map<String, View>) (Map<?, ?>) views).values(); }
    @SuppressWarnings("unchecked") Map<String, EnumDef> typeMap() { return (Map<String, EnumDef>) (Map<?, ?>) types; }

    Db withTables(PMap m) { return new Db(schemas, m, sequences, indexes, types, views); }
    Db withSequences(PMap m) { return new Db(schemas, tables, m, indexes, types, views); }
    Db withIndexes(PMap m) { return new Db(schemas, tables, sequences, m, types, views); }
    Db withTypes(PMap m) { return new Db(schemas, tables, sequences, indexes, m, views); }
    Db withViews(PMap m) { return new Db(schemas, tables, sequences, indexes, types, m); }
    Db withSchemas(java.util.Set<String> s) { return new Db(java.util.Set.copyOf(s), tables, sequences, indexes, types, views); }

    /** a table that references a parent through fk */
    record Ref(String child, Fk fk) {}

    private volatile Map<String, List<Ref>> referencedBy;

    /** parent table -> the foreign keys pointing at it. built once per schema and kept
     *  across writes that leave every table's foreign keys alone */
    Map<String, List<Ref>> referencedBy() {
        Map<String, List<Ref>> m = referencedBy;
        if (m == null) {
            m = new HashMap<>();
            for (Table t : tableList()) for (Fk fk : t.fks) m.computeIfAbsent(fk.refTable, k -> new ArrayList<>()).add(new Ref(t.name, fk));
            referencedBy = m;
        }
        return m;
    }

    Db putTable(String n, Table t) {
        Db d = withTables(tables.assoc(n, t));
        Table old = table(n);
        if (old != null && old.fks == t.fks) d.referencedBy = referencedBy;
        return d;
    }
    Db putSequence(String n, Sequence s) { return withSequences(sequences.assoc(n, s)); }

    /** enum name -> label -> position, for Values.ENUMS */
    Map<String, Map<String, Integer>> enumPositions() {
        Map<String, Map<String, Integer>> m = enumPositions;
        if (m == null) {
            m = new HashMap<>();
            for (Map.Entry<String, EnumDef> e : typeMap().entrySet()) m.put(e.getKey(), e.getValue().positions);
            enumPositions = m;
        }
        return m;
    }

    static PMap without(PMap m, Collection<String> ks) {
        for (String k : ks) m = m.without(k);
        return m;
    }
}

final class Column {
    final String name;
    final Type type;
    final int[] args;
    final boolean notNull;
    final Node dflt;
    final String sequence;
    final String identity;
    final Node generated;   // GENERATED ALWAYS AS (generated) STORED

    Column(String name, Type type, int[] args, boolean notNull, Node dflt, String sequence, String identity) {
        this(name, type, args, notNull, dflt, sequence, identity, null);
    }

    Column(String name, Type type, int[] args, boolean notNull, Node dflt, String sequence, String identity, Node generated) {
        this.name = name; this.type = type; this.args = args; this.notNull = notNull; this.dflt = dflt; this.sequence = sequence; this.identity = identity;
        this.generated = generated;
    }

    Column withName(String n) { return new Column(n, type, args, notNull, dflt, sequence, identity, generated); }
    Column withNotNull(boolean b) { return new Column(name, type, args, b, dflt, sequence, identity, generated); }
    Column withSequence(String s) { return new Column(name, type, args, notNull, dflt, s, identity, generated); }
    Column withType(Type t, int[] a) { return new Column(name, t, a, notNull, dflt, sequence, identity, generated); }
    Column withDefault(Node d) { return new Column(name, type, args, notNull, d, null, identity, generated); }
    Column withoutSequenceDefault() { return new Column(name, type, args, notNull, null, null, identity, generated); }
    Column withGenerated(Node g) { return new Column(name, type, args, notNull, dflt, sequence, identity, g); }

    /** a column only DEFAULT can be written to */
    boolean writesDefaultOnly() { return "always".equals(identity) || generated != null; }

    @Override public boolean equals(Object o) {
        return o instanceof Column c && c.name.equals(name) && c.type == type && Arrays.equals(c.args, args) && c.notNull == notNull
            && Objects.equals(c.dflt, dflt) && Objects.equals(c.sequence, sequence) && Objects.equals(c.identity, identity)
            && Objects.equals(c.generated, generated);
    }

    @Override public int hashCode() { return Objects.hash(name, type, Arrays.hashCode(args), notNull, dflt, sequence, identity, generated); }
}

/** a unique constraint or unique index, with its index of normalized key -> row position */
final class Unique {
    String name;
    List<String> columns;   // null for an expression index
    int[] idxs;             // null for an expression index
    boolean primary;
    boolean indexOnly;
    boolean nullsNotDistinct;
    Ex[] keyFns;            // expression index elements
    Ex pred;                // partial index predicate
    PMap index = PMap.EMPTY;

    Unique copy() {
        Unique u = new Unique();
        u.name = name; u.columns = columns; u.idxs = idxs; u.primary = primary; u.indexOnly = indexOnly; u.nullsNotDistinct = nullsNotDistinct;
        u.keyFns = keyFns; u.pred = pred; u.index = index;
        return u;
    }

    Unique withIndex(PMap m) { Unique u = copy(); u.index = m; return u; }

    boolean fullUnique() { return idxs != null && pred == null; }

    /** stands in for null in the key of a NULLS NOT DISTINCT index */
    static final Object NULL_KEY = new Object();

    /** normalized key of row, null when the row can't conflict: deleted, a null key column, or outside a partial index */
    Object key(Object[] row) {
        if (row == null) return null;
        if (pred != null && !Boolean.TRUE.equals(pred.ev(row, Ctx.EMPTY))) return null;
        int n = idxs != null ? idxs.length : keyFns.length;
        if (n == 1) {
            Object v = idxs != null ? row[idxs[0]] : keyFns[0].ev(row, Ctx.EMPTY);
            return v != null ? Values.indexKey(v) : nullsNotDistinct ? NULL_KEY : null;
        }
        List<Object> k = new ArrayList<>(n);
        for (int i = 0; i < n; i++) {
            Object v = idxs != null ? row[idxs[i]] : keyFns[i].ev(row, Ctx.EMPTY);
            if (v == null && !nullsNotDistinct) return null;
            k.add(v == null ? NULL_KEY : Values.indexKey(v));
        }
        return k;
    }
}

final class Fk {
    String name;
    List<String> columns;
    int[] idxs;
    String refTable;
    List<String> refColumns;
    int[] refIdxs;
    String onDelete, onUpdate;

    Fk copy() {
        Fk f = new Fk();
        f.name = name; f.columns = columns; f.idxs = idxs; f.refTable = refTable; f.refColumns = refColumns;
        f.refIdxs = refIdxs; f.onDelete = onDelete; f.onUpdate = onUpdate;
        return f;
    }
}

final class Check {
    final String name;
    final Node expr;
    final Ex f;

    Check(String name, Node expr, Ex f) { this.name = name; this.expr = expr; this.f = f; }
}

final class Table {
    String name;
    List<Column> columns;
    Map<String, Integer> colIndex;
    PVec rows = PVec.EMPTY;
    List<Unique> uniques = List.of();
    List<Fk> fks = List.of();
    List<Check> checks = List.of();
    Object schemaKey;
    M refreshQuery;         // a materialized view's query, null for a table
    Ex[] generated;         // by column position, null for a column that is not generated
    M partitionBy;          // a partitioned table's strategy and key, as written
    String partitionOf;     // a partition's parent; its rows are stored in the root of its tree
    M bound;                // a partition's bound
    Ex routing;             // a partitioned root: whether a row belongs to some partition
    Object partitionsKey;   // a partitioned root: changes when its tree does

    Table copy() {
        Table t = new Table();
        t.name = name; t.columns = columns; t.colIndex = colIndex; t.rows = rows; t.uniques = uniques;
        t.fks = fks; t.checks = checks; t.schemaKey = schemaKey; t.refreshQuery = refreshQuery; t.generated = generated;
        t.partitionBy = partitionBy; t.partitionOf = partitionOf; t.bound = bound; t.routing = routing; t.partitionsKey = partitionsKey;
        return t;
    }

    Integer col(String n) { return colIndex.get(n); }

    int[] pk() {
        for (Unique u : uniques) if (u.primary) return u.idxs;
        return null;
    }

    static Object schemaKey(String table, List<Column> columns, List<Unique> uniques) {
        List<Object> us = new ArrayList<>();
        for (Unique u : uniques) us.add(Arrays.asList(u.name, u.columns));
        return new Key(table, columns, us);
    }

    static Map<String, Integer> colIndex(List<Column> columns) {
        Map<String, Integer> m = new HashMap<>();
        for (int i = 0; i < columns.size(); i++) m.put(columns.get(i).name, i);
        return m;
    }

    /** rows with the given positions set to null (deleted) and extra appended */
    static PVec replace(PVec rows, int[] positions, List<Object[]> extra) {
        PVec.Builder tv = rows.asTransient();
        for (int p : positions) tv = tv.assocN(p, null);
        for (Object[] r : extra) tv = tv.conj(r);
        return tv.persistent();
    }

    static PVec vec(List<Object[]> rows) {
        PVec.Builder tv = PVec.EMPTY.asTransient();
        for (Object[] r : rows) tv = tv.conj(r);
        return tv.persistent();
    }

    /** live (non-deleted) rows */
    List<Object[]> liveRows() {
        List<Object[]> out = new ArrayList<>(rows.count());
        for (Object o : rows) if (o != null) out.add((Object[]) o);
        return out;
    }

}

/** sequence state is shared by every db value holding the same definition, so rollback keeps it */
final class SeqState {
    long value;
    boolean called;

    SeqState(long value, boolean called) { this.value = value; this.called = called; }
}

final class Sequence {
    String name;
    String typeName;
    long increment, min, max, start;
    boolean cycle;
    List<String> ownedBy;  // [table, column] or null
    SeqState state;

    Sequence copy() {
        Sequence s = new Sequence();
        s.name = name; s.typeName = typeName; s.increment = increment; s.min = min; s.max = max; s.start = start;
        s.cycle = cycle; s.ownedBy = ownedBy; s.state = state;
        return s;
    }
}

final class EnumDef {
    final List<String> labels;
    final Map<String, Integer> positions;

    EnumDef(List<String> labels) {
        this.labels = List.copyOf(labels);
        Map<String, Integer> p = new HashMap<>();
        for (int i = 0; i < labels.size(); i++) p.put(labels.get(i), i);
        this.positions = p;
    }

    @Override public boolean equals(Object o) { return o instanceof EnumDef e && e.labels.equals(labels); }
    @Override public int hashCode() { return labels.hashCode(); }
}

final class View {
    final String name;
    final M query;
    final List<String> columns;
    final List<Type> types;
    final List<String> depends;

    View(String name, M query, List<String> columns, List<Type> types, List<String> depends) {
        this.name = name; this.query = query; this.columns = columns; this.types = types; this.depends = depends;
    }
}
