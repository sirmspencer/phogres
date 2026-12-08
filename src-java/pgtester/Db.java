package pgtester;

import clojure.lang.IPersistentMap;
import clojure.lang.ITransientCollection;
import clojure.lang.ITransientMap;
import clojure.lang.PersistentArrayMap;
import clojure.lang.PersistentHashMap;
import clojure.lang.PersistentVector;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/** an immutable database value. every write produces a new Db sharing what didn't change */
final class Db {
    final IPersistentMap tables, sequences, indexes, types, views;
    final java.util.Set<String> schemas;
    private Map<String, Map<String, Integer>> enumPositions;

    Db(java.util.Set<String> schemas, IPersistentMap tables, IPersistentMap sequences, IPersistentMap indexes, IPersistentMap types, IPersistentMap views) {
        this.schemas = schemas;
        this.tables = tables; this.sequences = sequences; this.indexes = indexes; this.types = types; this.views = views;
    }

    static final Db EMPTY = new Db(java.util.Set.of("public"), PersistentArrayMap.EMPTY, PersistentArrayMap.EMPTY, PersistentArrayMap.EMPTY, PersistentArrayMap.EMPTY, PersistentArrayMap.EMPTY);

    Table table(String n) { return n == null ? null : (Table) tables.valAt(n); }
    Sequence sequence(String n) { return n == null ? null : (Sequence) sequences.valAt(n); }
    M index(String n) { return n == null ? null : (M) indexes.valAt(n); }
    EnumDef enumDef(String n) { return n == null ? null : (EnumDef) types.valAt(n); }
    View view(String n) { return n == null ? null : (View) views.valAt(n); }

    @SuppressWarnings("unchecked") Collection<Table> tableList() { return ((Map<String, Table>) tables).values(); }
    @SuppressWarnings("unchecked") Collection<Sequence> sequenceList() { return ((Map<String, Sequence>) sequences).values(); }
    @SuppressWarnings("unchecked") Collection<M> indexList() { return ((Map<String, M>) indexes).values(); }
    @SuppressWarnings("unchecked") Collection<View> viewList() { return ((Map<String, View>) views).values(); }
    @SuppressWarnings("unchecked") Map<String, EnumDef> typeMap() { return (Map<String, EnumDef>) types; }

    Db withTables(IPersistentMap m) { return new Db(schemas, m, sequences, indexes, types, views); }
    Db withSequences(IPersistentMap m) { return new Db(schemas, tables, m, indexes, types, views); }
    Db withIndexes(IPersistentMap m) { return new Db(schemas, tables, sequences, m, types, views); }
    Db withTypes(IPersistentMap m) { return new Db(schemas, tables, sequences, indexes, m, views); }
    Db withViews(IPersistentMap m) { return new Db(schemas, tables, sequences, indexes, types, m); }
    Db withSchemas(java.util.Set<String> s) { return new Db(java.util.Set.copyOf(s), tables, sequences, indexes, types, views); }

    Db putTable(String n, Table t) { return withTables(tables.assoc(n, t)); }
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

    static IPersistentMap without(IPersistentMap m, Collection<String> ks) {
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

    Column(String name, Type type, int[] args, boolean notNull, Node dflt, String sequence, String identity) {
        this.name = name; this.type = type; this.args = args; this.notNull = notNull; this.dflt = dflt; this.sequence = sequence; this.identity = identity;
    }

    Column withName(String n) { return new Column(n, type, args, notNull, dflt, sequence, identity); }
    Column withNotNull(boolean b) { return new Column(name, type, args, b, dflt, sequence, identity); }
    Column withSequence(String s) { return new Column(name, type, args, notNull, dflt, s, identity); }
    Column withType(Type t, int[] a) { return new Column(name, t, a, notNull, dflt, sequence, identity); }
    Column withDefault(Node d) { return new Column(name, type, args, notNull, d, null, identity); }
    Column withoutSequenceDefault() { return new Column(name, type, args, notNull, null, null, identity); }

    @Override public boolean equals(Object o) {
        return o instanceof Column c && c.name.equals(name) && c.type == type && Arrays.equals(c.args, args) && c.notNull == notNull
            && Objects.equals(c.dflt, dflt) && Objects.equals(c.sequence, sequence) && Objects.equals(c.identity, identity);
    }

    @Override public int hashCode() { return Objects.hash(name, type, Arrays.hashCode(args), notNull, dflt, sequence, identity); }
}

/** a unique constraint or unique index, with its index of normalized key -> row position */
final class Unique {
    String name;
    List<String> columns;   // null for an expression index
    int[] idxs;             // null for an expression index
    boolean primary;
    boolean indexOnly;
    Ex[] keyFns;            // expression index elements
    Ex pred;                // partial index predicate
    IPersistentMap index = PersistentHashMap.EMPTY;

    Unique copy() {
        Unique u = new Unique();
        u.name = name; u.columns = columns; u.idxs = idxs; u.primary = primary; u.indexOnly = indexOnly;
        u.keyFns = keyFns; u.pred = pred; u.index = index;
        return u;
    }

    Unique withIndex(IPersistentMap m) { Unique u = copy(); u.index = m; return u; }

    boolean fullUnique() { return idxs != null && pred == null; }

    /** normalized key of row, null when the row can't conflict: deleted, a null key column, or outside a partial index */
    Object key(Object[] row) {
        if (row == null) return null;
        if (pred != null && !Boolean.TRUE.equals(pred.ev(row, Ctx.EMPTY))) return null;
        int n = idxs != null ? idxs.length : keyFns.length;
        if (n == 1) {
            Object v = idxs != null ? row[idxs[0]] : keyFns[0].ev(row, Ctx.EMPTY);
            return v == null ? null : Values.indexKey(v);
        }
        List<Object> k = new ArrayList<>(n);
        for (int i = 0; i < n; i++) {
            Object v = idxs != null ? row[idxs[i]] : keyFns[i].ev(row, Ctx.EMPTY);
            if (v == null) return null;
            k.add(Values.indexKey(v));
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
    PersistentVector rows = PersistentVector.EMPTY;
    List<Unique> uniques = List.of();
    List<Fk> fks = List.of();
    List<Check> checks = List.of();
    Object schemaKey;

    Table copy() {
        Table t = new Table();
        t.name = name; t.columns = columns; t.colIndex = colIndex; t.rows = rows; t.uniques = uniques;
        t.fks = fks; t.checks = checks; t.schemaKey = schemaKey;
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
    static PersistentVector replace(PersistentVector rows, int[] positions, List<Object[]> extra) {
        ITransientCollection tr = rows.asTransient();
        clojure.lang.ITransientVector tv = (clojure.lang.ITransientVector) tr;
        for (int p : positions) tv = (clojure.lang.ITransientVector) tv.assocN(p, null);
        for (Object[] r : extra) tv = (clojure.lang.ITransientVector) tv.conj(r);
        return (PersistentVector) tv.persistent();
    }

    static PersistentVector vec(List<Object[]> rows) {
        clojure.lang.ITransientVector tv = (clojure.lang.ITransientVector) PersistentVector.EMPTY.asTransient();
        for (Object[] r : rows) tv = (clojure.lang.ITransientVector) tv.conj(r);
        return (PersistentVector) tv.persistent();
    }

    /** live (non-deleted) rows */
    List<Object[]> liveRows() {
        List<Object[]> out = new ArrayList<>(rows.count());
        for (Object o : rows) if (o != null) out.add((Object[]) o);
        return out;
    }

    static IPersistentMap emptyIndex() { return PersistentHashMap.EMPTY; }

    static ITransientMap transientIndex(IPersistentMap m) {
        return ((clojure.lang.IEditableCollection) m).asTransient() instanceof ITransientMap tm ? tm : null;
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
