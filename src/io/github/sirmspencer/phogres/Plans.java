package io.github.sirmspencer.phogres;

import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Set;

/** a value-equal key with its hash computed once */
final class Key {
    final Object[] parts;
    private final int hash;

    Key(Object... parts) { this.parts = parts; this.hash = Arrays.deepHashCode(parts); }

    @Override public boolean equals(Object o) { return o instanceof Key k && k.hash == hash && Arrays.deepEquals(k.parts, parts); }
    @Override public int hashCode() { return hash; }
}

/** compares by identity, for keys built from objects that are reused, like parsed statements */
final class Id {
    final Object o;

    Id(Object o) { this.o = o; }

    @Override public boolean equals(Object x) { return x instanceof Id i && i.o == o; }
    @Override public int hashCode() { return System.identityHashCode(o); }
}

/** an immutable list, consed onto at the front, for the planner's nested scopes */
final class PList<T> {
    final T head;
    final PList<T> tail;

    PList(T head, PList<T> tail) { this.head = head; this.tail = tail; }

    static <T> PList<T> cons(T head, PList<T> tail) { return new PList<>(head, tail); }
}

abstract class Plan {
    List<Out> outs;
}

final class OrderKey {
    Ex f;
    Comparator<Object> cmp;
    boolean asc;
    boolean nullsFirst;
    Type type;

    OrderKey(Ex f, Comparator<Object> cmp, boolean asc, boolean nullsFirst, Type type) {
        this.f = f; this.cmp = cmp; this.asc = asc; this.nullsFirst = nullsFirst; this.type = type;
    }
}

interface Rows { List<Object[]> get(Object[] row, Ctx c); }

/** one aggregate over a group's rows, with a running form for growing window frames */
final class Agg {
    interface F { Object ap(List<Object[]> rows, Ctx c); }
    interface Step { Object ap(Object state, Object[] row, Ctx c); }
    interface Done { Object ap(Object state); }

    F f;
    Type type;
    Object init;
    Step step;
    Done done;

    Agg(F f, Type type) { this.f = f; this.type = type; }

    boolean running() { return step != null; }

    Agg copy() {
        Agg a = new Agg(f, type);
        a.init = init; a.step = step; a.done = done;
        return a;
    }
}

final class Bound {
    String kind;   // unbounded-preceding, preceding, current, following, unbounded-following
    X offset;

    Bound(String kind, X offset) { this.kind = kind; this.offset = offset; }
}

final class Frame {
    String mode;   // rows, range, groups
    Bound start, end;

    Frame(String mode, Bound start, Bound end) { this.mode = mode; this.start = start; this.end = end; }
}

final class WindowFn {
    String kind;
    OrderKey[] partitionKeys;
    OrderKey[] orderKeys;
    Frame frame;
    Ex[] argFs;
    Agg agg;
    Type type;
}

/** where an index lookup finds rows: the unique constraint's position and a value per key column */
final class Access {
    int unique;
    X[] lookups;
    Type[] types;
}

/** a correlated subquery's equality keys against outer values */
final class Corr {
    Ex[] inner, outer;
    Ex pred;
    Object cacheKey = new Object();
    Node localWhere;
}

final class Cte {
    Plan plan;
    List<String> columns;
    List<Type> types;
    List<String> tables;
    boolean correlated;
    Object key = new Object();
    Object worktable;          // set while planning a recursive step
    Plan base, step;           // recursive
    boolean all;
    Object recursiveKey;

    boolean recursive() { return step != null; }
}

final class Source {
    String kind;               // table, tagged, subquery, lateral, cte, worktable, catalog
    String table;
    Plan plan;
    Cte cte;
    Object key;
    Catalog.Relation relation;
    int width;
    int offset;
    List<Entry> local;
    Ex pred;

    Source copy() {
        Source s = new Source();
        s.kind = kind; s.table = table; s.plan = plan; s.cte = cte; s.key = key; s.relation = relation;
        s.width = width; s.offset = offset; s.local = local; s.pred = pred;
        return s;
    }
}

final class Join {
    String kind;
    int leftWidth, rightWidth;
    Ex on;
    Node onAst;
    Ex[] hashLeft, hashRight;

    Join copy() {
        Join j = new Join();
        j.kind = kind; j.leftWidth = leftWidth; j.rightWidth = rightWidth; j.on = on; j.onAst = onAst;
        j.hashLeft = hashLeft; j.hashRight = hashRight;
        return j;
    }
}

final class FromPlan {
    List<Entry> scope;
    List<Entry> star;
    int width;
    Set<String> aliases;
    List<Source> sources;
    List<Join> joins;

    FromPlan copy() {
        FromPlan f = new FromPlan();
        f.scope = scope; f.star = star; f.width = width; f.aliases = aliases; f.sources = sources; f.joins = joins;
        return f;
    }
}

final class SelectPlan extends Plan {
    List<WindowFn> windows;
    FromPlan from;
    String singleTable;
    Access access;
    Ex pred;
    Corr corr;
    boolean grouped;
    X[] groupXs;
    Agg[] aggs;
    int width;
    Ex having;
    OrderKey[] orderKeys;
    boolean distinct;
    Ex[] distinctOn;
    X limit, offset;
}

final class SetPlan extends Plan {
    String setOp;
    boolean all;
    Plan left, right;
    OrderKey[] orderKeys;
    X limit, offset;
}

final class SrfPlan extends Plan {
    Ex[] fs;
    boolean ordinality;
}

final class ValuesPlan extends Plan {
    Ex[][] values;
    Type[][] rowTypes;
}

/** an expression's subquery: its plan and how to get its rows for the current row */
final class Sub {
    Plan plan;
    boolean correlated;
    Rows values;
}

final class Slot {
    final int idx;
    final Type type;

    Slot(int idx, Type type) { this.idx = idx; this.type = type; }
}

final class Resolved {
    final Entry entry;
    final int depth;   // -1 for a column of this query

    Resolved(Entry entry, int depth) { this.entry = entry; this.depth = depth; }

    boolean outer() { return depth >= 0; }
}

final class InsertPlan {
    Plan select;
    List<Object[]> rows;        // per row, per column: Planner.DEFAULT or an X
    X[] defaults;
    ConflictPlan conflict;
    List<Out> outs;
    Ex partitionCheck;          // rows written through a partition must satisfy it
    String partitionName;
}

final class ConflictPlan {
    int[] arbiters;
    String action;
    List<Object[]> assignments;   // [idx, X or Planner.DEFAULT]
    Ex pred;
}

final class TargetPlan {
    List<Entry> scope, star;
    Ex pred;
    Access access;
    FromPlan from;
    int width;
}

final class UpdatePlan {
    TargetPlan target;
    List<Object[]> assignments;
    X[] defaults;
    List<Out> outs;
    Ex partitionCheck;
    String partitionName;
}

final class DeletePlan {
    TargetPlan target;
    List<Out> outs;
}
