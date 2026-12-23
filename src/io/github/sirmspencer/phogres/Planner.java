package io.github.sirmspencer.phogres;

import java.math.BigDecimal;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.regex.Pattern;
import java.util.regex.PatternSyntaxException;

/** compiles expressions and plans statements against a db's schemas. plans never depend on data */
@SuppressWarnings("unchecked")
final class Planner {
    static final Object DEFAULT = new Object();

    static final Set<String> WINDOW_ONLY = Set.of("row_number", "rank", "dense_rank", "percent_rank", "cume_dist", "ntile", "lag", "lead",
        "first_value", "last_value", "nth_value");
    static final Set<String> AGGREGATES = Set.of("count", "sum", "avg", "min", "max", "bool_and", "bool_or", "every", "string_agg",
        "array_agg", "json_agg", "jsonb_agg", "json_object_agg", "jsonb_object_agg");

    final Db db;
    final Map<Integer, Type> paramTypes;
    PList<List<Entry>> outerScopes;
    PList<boolean[]> correlated;
    Map<Integer, Slot> aggSlots = Map.of();
    Map<Integer, Slot> winSlots = Map.of();
    Map<String, Cte> ctes = Map.of();

    Planner(Db db, Map<Integer, Type> paramTypes) {
        this.db = db;
        this.paramTypes = paramTypes == null ? Map.of() : paramTypes;
    }

    // scopes

    static List<Entry> tableScope(Table t, String source) {
        List<Entry> out = new ArrayList<>(t.columns.size());
        for (int i = 0; i < t.columns.size(); i++) {
            Column c = t.columns.get(i);
            out.add(Entry.of(source, t.name, c.name, c.type, i));
        }
        return out;
    }

    static Table findTable(Db db, String name) {
        Table t = db.table(name);
        if (t != null) return t;
        if (db.view(name) != null) throw SqlErr.unsupported("changing view \"%s\"", name);
        throw SqlErr.of("42P01", "relation \"%s\" does not exist", name);
    }

    /** the entry for a column reference in one scope, null when it isn't there */
    static Entry findColumn(List<Entry> scope, String qualifier, String name) {
        if (qualifier == null) {
            Entry last = null;
            for (Entry e : scope) if (e.merged && name.equals(e.name)) last = e;
            if (last != null) return last;
        }
        Entry hit = null;
        for (Entry e : scope) {
            if (!e.merged && name.equals(e.name) && (qualifier == null || qualifier.equals(e.source))) {
                if (hit != null) throw SqlErr.of("42702", "column reference \"%s\" is ambiguous", name);
                hit = e;
            }
        }
        return hit;
    }

    /** the scope entry for a column reference, searching enclosing queries after this one */
    Resolved resolveColumn(List<Entry> scope, String qualifier, String name) {
        Entry e = findColumn(scope, qualifier, name);
        if (e != null) return new Resolved(e, -1);
        int d = 0;
        for (PList<List<Entry>> p = outerScopes; p != null; p = p.tail, d++) {
            Entry o = findColumn(p.head, qualifier, name);
            if (o != null) return new Resolved(o, d);
        }
        if (qualifier != null) {
            boolean known = false;
            for (Entry x : scope) if (qualifier.equals(x.source)) known = true;
            for (PList<List<Entry>> p = outerScopes; p != null; p = p.tail) for (Entry x : p.head) if (qualifier.equals(x.source)) known = true;
            if (!known) throw SqlErr.of("42P01", "missing FROM-clause entry for table \"%s\"", qualifier);
        }
        throw SqlErr.of("42703", "column \"%s\" does not exist", qualifier != null ? qualifier + "." + name : name);
    }

    /** the entry for a column of this query, null for a column of an enclosing query */
    Entry localColumn(List<Entry> scope, String qualifier, String name) {
        Resolved r = resolveColumn(scope, qualifier, name);
        return r.outer() ? null : r.entry;
    }

    static boolean subqueryNode(Object x) {
        return x instanceof Node n && (n.is("subquery") || n.is("exists") || n.is("quantified") || n.is("row-subquery"));
    }

    static boolean containsSubquery(Object x) {
        if (subqueryNode(x)) return true;
        if (x instanceof Node n) { for (Object a : n.a) if (containsSubquery(a)) return true; }
        else if (x instanceof List<?> l) { for (Object a : l) if (containsSubquery(a)) return true; }
        return false;
    }

    /** every node of an expression tree, not descending into statements */
    static void eachNode(Object x, Consumer<Node> f) {
        if (x instanceof Node n) {
            f.accept(n);
            for (Object a : n.a) eachNode(a, f);
        } else if (x instanceof List<?> l) for (Object a : l) eachNode(a, f);
    }

    /** an enum type named without a schema, or an array of one, as the type the path finds */
    static Type resolveType(Db db, Type t) {
        if (t == null) return null;
        Type b = t.isArray() ? t.elem : t;
        if (b.enumName == null || Names.qualified(b.enumName)) return t;
        String k = Names.lookup(db, b.enumName, db::enumDef);
        if (k == null) return t;
        Type r = Type.enumType(k);
        return t.isArray() ? Type.arrayOf(r) : r;
    }

    static Type checkType(Db db, Type t) {
        Type b = t.isArray() ? t.elem : t;
        if (b.enumName != null && db.enumDef(b.enumName) == null) throw SqlErr.of("42704", "type \"%s\" does not exist", b.enumName);
        return t;
    }

    static List<Type> types(List<X> xs) {
        List<Type> ts = new ArrayList<>(xs.size());
        for (X x : xs) ts.add(x.type);
        return ts;
    }

    /** postgres converts unknown literals to the resolved type at plan time, even in branches never taken */
    static X resolveLiteral(Node ast, X x, Type t) {
        if (ast != null && ast.is("lit") && x.type == Type.UNKNOWN && t != Type.UNKNOWN)
            return X.constant(Values.coerce(ast.get(0), t, null), t);
        return x;
    }

    // expressions

    interface Test { boolean ok(int c); }

    static Test testFor(String op) {
        switch (op) {
            case "=": return c -> c == 0;
            case "<>": return c -> c != 0;
            case "<": return c -> c < 0;
            case ">": return c -> c > 0;
            case "<=": return c -> c <= 0;
            case ">=": return c -> c >= 0;
            default: throw SqlErr.unsupported("operator %s", op);
        }
    }

    static Node cmpNode(String op, Object l, Object r) { return Node.of("cmp", op, l, r); }

    static Node refNode(int idx, Type t) { return Node.of("ref", Entry.of(null, null, null, t, idx)); }

    X compile(List<Entry> scope, Node e) {
        switch (e.op) {
            case "lit": return X.constant(e.get(0), (Type) e.get(1));
            case "param": {
                int i = (Integer) e.get(0);
                return new X((r, c) -> c.param(i), paramTypes.getOrDefault(i, Type.DYNAMIC));
            }
            case "col": {
                Resolved col = resolveColumn(scope, e.str(0), e.str(1));
                if (col.outer()) {
                    Entry en = col.entry;
                    Ex g = en.reader();
                    int depth = col.depth;
                    PList<boolean[]> p = correlated;
                    for (int i = 0; i <= depth && p != null; i++, p = p.tail) p.head[0] = true;
                    return new X((r, c) -> g.ev(c.outer.nth(depth), c), en.type, en);
                }
                return new X(col.entry.reader(), col.entry.type, col.entry);
            }
            case "ref": {
                Entry en = (Entry) e.get(0);
                return new X(en.reader(), en.type, en);
            }
            case "default": throw SqlErr.of("42601", "DEFAULT is not allowed in this context");
            case "not": {
                Ex f = compile(scope, e.node(0)).f;
                return new X((r, c) -> { Object v = f.ev(r, c); return v == null ? null : !(Boolean) v; }, Type.BOOL);
            }
            case "and": case "or": {
                Ex l = compile(scope, e.node(0)).f, rt = compile(scope, e.node(1)).f;
                if (e.is("and")) return new X((r, c) -> Ops.and(l.ev(r, c), rt.ev(r, c)), Type.BOOL);
                return new X((r, c) -> Ops.or(l.ev(r, c), rt.ev(r, c)), Type.BOOL);
            }
            case "cmp": return compileCmp(scope, e);
            case "is-null": {
                Ex f = compile(scope, e.node(0)).f;
                boolean negated = Boolean.TRUE.equals(e.get(1));
                return new X((r, c) -> (f.ev(r, c) == null) != negated, Type.BOOL);
            }
            case "cast": {
                Parser.TypeSpec ts = (Parser.TypeSpec) e.get(1);
                X x = compile(scope, e.node(0));
                Ex f0 = x.f;
                Ex f = x.type == Type.TIMESTAMPTZ && ts.type().isString()
                    ? (r, c) -> { Object v = f0.ev(r, c); return v == null ? null : Values.timestamptzText((Timestamp) v); }
                    : f0;
                Type t = checkType(db, resolveType(db, ts.type()));
                int[] args = ts.args();
                return new X((r, c) -> Values.coerce(f.ev(r, c), t, args), t);
            }
            case "neg": {
                X x = compile(scope, e.node(0));
                Ex f = x.f;
                return new X((r, c) -> { Object v = f.ev(r, c); return v == null ? null : Ops.negate(v); }, x.type);
            }
            case "fn": {
                String fname = e.str(0);
                // built-ins live in pg_catalog; another schema must exist to be told the function doesn't
                if (Names.schemaOf(fname) != null) Names.checkSchema(db, Names.schemaOf(fname));
                if (AGGREGATES.contains(fname)) throw SqlErr.of("42803", "aggregate functions are not allowed in this context");
                if (WINDOW_ONLY.contains(fname)) throw SqlErr.of("42809", "window function %s requires an OVER clause", fname);
                if (e.get(4) != null) throw SqlErr.of("42809", "FILTER specified, but %s is not an aggregate function", fname);
                if ("distinct".equals(e.get(2))) throw SqlErr.of("42809", "DISTINCT specified, but %s is not an aggregate function", fname);
                return compileFn(scope, fname, e.get(1));
            }
            case "agg": case "win": {
                Slot s = (e.is("agg") ? aggSlots : winSlots).get((Integer) e.get(0));
                int idx = s.idx;
                return new X((r, c) -> r[idx], s.type);
            }
            case "window": throw SqlErr.of("42P20", "window functions are not allowed in this context");
            case "arith": {
                X l = compile(scope, e.node(1)), rx = compile(scope, e.node(2));
                Ops.Arith a = Ops.arithFn(e.str(0), l.type, rx.type);
                Ex lf = l.f, rf = rx.f;
                Ops.BinOp op = a.f();
                return new X((r, c) -> {
                    Object x = lf.ev(r, c), y = rf.ev(r, c);
                    return x == null || y == null ? null : op.apply(x, y);
                }, a.type());
            }
            case "concat": {
                X l = compile(scope, e.node(0)), rx = compile(scope, e.node(1));
                if (l.type == Type.TSVECTOR && rx.type == Type.TSVECTOR) {
                    Ex lf = l.f, rf = rx.f;
                    return new X((r, c) -> {
                        Object a = lf.ev(r, c), b = rf.ev(r, c);
                        return a == null || b == null ? null : TextSearch.concat((TextSearch.TsVector) a, (TextSearch.TsVector) b);
                    }, Type.TSVECTOR);
                }
                X coll = collectionConcat(l.f, l.type, rx.f, rx.type);
                if (coll != null) return coll;
                if (!(textish(l.type) || textish(rx.type)))
                    throw SqlErr.of("42883", "operator does not exist: %s || %s", l.type.pgName, rx.type.pgName);
                Ex lf = l.f, rf = rx.f;
                Type lt = l.type, rt = rx.type;
                return new X((r, c) -> {
                    Object a = lf.ev(r, c), b = rf.ev(r, c);
                    return a == null || b == null ? null : Ops.textOf(a, lt) + Ops.textOf(b, rt);
                }, Type.TEXT);
            }
            case "like": return compileLike(scope, e);
            case "regex": {
                X x = compile(scope, e.node(0)), p = compile(scope, e.node(1));
                M opts = (M) e.get(2);
                boolean ci = opts.b("case-insensitive"), negated = opts.b("negated");
                Map<String, Pattern> cache = new ConcurrentHashMap<>();
                Ex xf = x.f, pf = p.f;
                return new X((r, c) -> {
                    Object v = xf.ev(r, c), pat = pf.ev(r, c);
                    if (v == null || pat == null) return null;
                    Pattern re = cache.get((String) pat);
                    if (re == null) {
                        try { re = Pattern.compile((String) pat, ci ? Pattern.CASE_INSENSITIVE | Pattern.UNICODE_CASE : 0); }
                        catch (PatternSyntaxException ex) { throw SqlErr.of("2201B", "invalid regular expression: %s", ex.getDescription()); }
                        if (cache.size() > 256) cache.clear();
                        cache.put((String) pat, re);
                    }
                    return re.matcher(Values.textForm(v)).find() != negated;
                }, Type.BOOL);
            }
            case "distinct-from": {
                Ex lf = compile(scope, e.node(0)).f, rf = compile(scope, e.node(1)).f;
                Ex eq = compile(scope, cmpNode("=", e.get(0), e.get(1))).f;
                boolean negated = Boolean.TRUE.equals(e.get(2));
                return new X((r, c) -> {
                    Object a = lf.ev(r, c), b = rf.ev(r, c);
                    boolean distinct = a == null && b == null ? false : a == null || b == null ? true : !Boolean.TRUE.equals(eq.ev(r, c));
                    return distinct != negated;
                }, Type.BOOL);
            }
            case "is-bool": {
                X x = compile(scope, e.node(0));
                Boolean want = (Boolean) e.get(1);
                boolean negated = Boolean.TRUE.equals(e.get(2));
                if (!(x.type == Type.BOOL || Ops.unknown(x.type)))
                    throw SqlErr.of("42804", "argument of IS %s must be type boolean, not type %s", want ? "TRUE" : "FALSE", x.type.pgName);
                Ex f = x.f;
                return new X((r, c) -> want.equals(f.ev(r, c)) != negated, Type.BOOL);
            }
            case "bit": return compileBit(scope, e);
            case "in": {
                Node x = e.node(0);
                List<Node> vals = (List<Node>) e.get(1);
                Node test = cmpNode("=", x, vals.get(0));
                for (int i = 1; i < vals.size(); i++) test = Node.of("or", test, cmpNode("=", x, vals.get(i)));
                return compile(scope, Boolean.TRUE.equals(e.get(2)) ? Node.of("not", test) : test);
            }
            case "case": return compileCase(scope, e);
            case "subquery": {
                Sub s = planSubquery(scope, (M) e.get(0));
                if (s.plan.outs.size() != 1) throw SqlErr.of("42601", "subquery must return only one column");
                Rows values = s.values;
                return new X((r, c) -> {
                    List<Object[]> rows = values.get(r, c);
                    if (rows.size() > 1) throw SqlErr.of("21000", "more than one row returned by a subquery used as an expression");
                    return rows.isEmpty() ? null : rows.get(0)[0];
                }, subqueryType(s.plan));
            }
            case "exists": {
                Sub s = planSubquery(scope, (M) e.get(0));
                if (s.correlated && s.plan instanceof SelectPlan sp && !sp.grouped && sp.limit == null && sp.offset == null)
                    // only whether a row passes WHERE matters, so skip outputs
                    return new X((r, c) -> !Query.filteredRows(c.db, sp, c.withOuter(r)).isEmpty(), Type.BOOL);
                Rows values = s.values;
                return new X((r, c) -> !values.get(r, c).isEmpty(), Type.BOOL);
            }
            case "quantified": return compileQuantified(scope, e);
            case "row-subquery": return compileRowSubquery(scope, e);
            case "array": {
                List<Node> asts = (List<Node>) e.get(0);
                List<X> xs = new ArrayList<>();
                for (Node a : asts) xs.add(compile(scope, a));
                Type t0 = Ops.commonType("ARRAY", types(xs));
                Type t = Ops.unknown(t0) ? Type.TEXT : t0;
                X[] rs = new X[xs.size()];
                for (int i = 0; i < rs.length; i++) rs[i] = resolveLiteral(asts.get(i), xs.get(i), t);
                return new X((r, c) -> {
                    List<Object> out = new ArrayList<>(rs.length);
                    for (X x : rs) out.add(Ops.conform(x.f.ev(r, c), x.type, t));
                    return out;
                }, t.isArray() ? t : Type.arrayOf(t));
            }
            case "subscript": {
                // a[i][j] indexes one multi-dimensional array
                List<Node> idxs = new ArrayList<>();
                Node base = e;
                while (base.is("subscript")) { idxs.add(0, base.node(1)); base = base.node(0); }
                X x = compile(scope, base);
                if (x.type == Type.JSON) throw SqlErr.of("42804", "cannot subscript type json because it does not support subscripting");
                if (x.type == Type.JSONB) {
                    Node acc = base;
                    for (Node k : idxs) acc = Node.of("json-op", "->", acc, k);
                    return compile(scope, acc);
                }
                if (!(x.type.isArray() || Ops.unknown(x.type)))
                    throw SqlErr.of("42804", "cannot subscript type %s because it does not support subscripting", x.type.pgName);
                Ex[] nfs = new Ex[idxs.size()];
                for (int i = 0; i < nfs.length; i++) nfs[i] = compile(scope, idxs.get(i)).f;
                Ex xf = x.f;
                return new X((r, c) -> {
                    Object v = xf.ev(r, c);
                    for (Ex nf : nfs) {
                        Object n = nf.ev(r, c);
                        if (!(v instanceof List<?> l) || n == null) return null;
                        long i = ((Number) n).longValue();
                        if (i < 1 || i > l.size()) return null;
                        v = l.get((int) i - 1);
                    }
                    return v;
                }, x.type.isArray() ? x.type.elem : Type.DYNAMIC);
            }
            case "slice": {
                X x = compile(scope, e.node(0));
                Ex lof = e.get(1) == null ? null : compile(scope, e.node(1)).f;
                Ex hif = e.get(2) == null ? null : compile(scope, e.node(2)).f;
                if (!(x.type.isArray() || Ops.unknown(x.type)))
                    throw SqlErr.of("42804", "cannot subscript type %s because it does not support subscripting", x.type.pgName);
                Ex xf = x.f;
                return new X((r, c) -> {
                    List<Object> a = (List<Object>) xf.ev(r, c);
                    Object l = lof == null ? 1 : lof.ev(r, c), h = hif == null ? Integer.MAX_VALUE : hif.ev(r, c);
                    if (a == null || l == null || h == null) return null;
                    long from = Math.max(1, ((Number) l).longValue()), to = Math.min(a.size(), ((Number) h).longValue());
                    return from > to ? List.of() : new ArrayList<>(a.subList((int) from - 1, (int) to));
                }, Ops.unknown(x.type) ? Type.DYNAMIC : x.type);
            }
            case "json-exists": {
                X x = compile(scope, e.node(0)), k = compile(scope, e.node(1));
                String mode = e.str(2);
                String op = mode.equals("one") ? "?" : mode.equals("any") ? "?|" : "?&";
                if (!(x.type == Type.JSONB || Ops.unknown(x.type))) throw Ops.noOperator(x.type, op, k.type);
                Ex xf = x.f, kf = k.f;
                Type textArray = Type.arrayOf(Type.TEXT);
                return new X((r, c) -> {
                    Object v = xf.ev(r, c), key = kf.ev(r, c);
                    if (v == null || key == null) return null;
                    Json j = (Json) Values.coerce(v, Type.JSONB, null);
                    if (mode.equals("one")) return j.hasKey(String.valueOf(key));
                    List<Object> ks = (List<Object>) Values.coerce(key, textArray, null);
                    if (mode.equals("any")) { for (Object kk : ks) if (kk != null && j.hasKey((String) kk)) return true; return false; }
                    for (Object kk : ks) if (kk == null || !j.hasKey((String) kk)) return false;
                    return true;
                }, Type.BOOL);
            }
            case "hash-minus": {
                X x = compile(scope, e.node(0));
                if (x.type != Type.JSONB) return compile(scope, e.node(2));
                Ex xf = x.f, pf = compile(scope, e.node(1)).f;
                Type textArray = Type.arrayOf(Type.TEXT);
                return new X((r, c) -> {
                    Object v = xf.ev(r, c), path = pf.ev(r, c);
                    return v == null || path == null ? null : ((Json) v).deletePath((List<?>) Values.coerce(path, textArray, null));
                }, Type.JSONB);
            }
            case "quantified-array": {
                String o = e.str(0);
                X x = compile(scope, e.node(1)), arr = compile(scope, e.node(2));
                Type elem;
                if (arr.type.isArray()) elem = arr.type.elem;
                else if (Ops.unknown(arr.type)) elem = Type.DYNAMIC;
                else throw SqlErr.of("42809", "op ANY/ALL (array) requires array on right side");
                Type arrayType = Type.arrayOf(Ops.unknown(x.type) ? Type.TEXT : x.type);
                Ex test = new Planner(db, paramTypes).compile(List.of(), cmpNode(o, refNode(0, x.type), refNode(1, elem))).f;
                boolean any = "any".equals(e.get(3));
                Ex xf = x.f, af = arr.f;
                return new X((r, c) -> {
                    Object v = xf.ev(r, c), a = af.ev(r, c);
                    if (a instanceof String s) a = Values.coerce(s, arrayType, null);
                    if (a == null) return null;
                    return quantify(test, v, Values.flatten((List<?>) a), any, c);
                }, Type.BOOL);
            }
            case "json-op": {
                String o = e.str(0);
                X x = compile(scope, e.node(1)), k = compile(scope, e.node(2));
                if (!(x.type == Type.JSON || x.type == Type.JSONB || Ops.unknown(x.type))) throw Ops.noOperator(x.type, o, k.type);
                Type kind = x.type == Type.JSON ? Type.JSON : Type.JSONB;
                boolean text = o.equals("->>") || o.equals("#>>"), path = o.equals("#>") || o.equals("#>>");
                Ex xf = x.f, kf = k.f;
                Type textArray = Type.arrayOf(Type.TEXT);
                return new X((r, c) -> {
                    Object v = xf.ev(r, c), key = kf.ev(r, c);
                    if (v == null || key == null) return null;
                    Json j = (Json) Values.coerce(v, kind, null);
                    Json res = path ? j.path((List<?>) Values.coerce(key, textArray, null))
                        : j.field(key instanceof String s ? s : (Object) ((Number) key).longValue());
                    return text ? Json.asText(res) : res;
                }, text ? Type.TEXT : kind);
            }
            case "contains": {
                X l = compile(scope, e.node(0)), rx = compile(scope, e.node(1));
                Type t0 = !Ops.unknown(l.type) ? l.type : !Ops.unknown(rx.type) ? rx.type : null;
                Type t = t0 != null && t0.isJson() ? Type.JSONB : t0;
                if (!(t == null || t.isArray() || t == Type.JSONB))
                    throw SqlErr.of("42883", "operator does not exist: %s @> %s", l.type.pgName, rx.type.pgName);
                Ex lf = l.f, rf = rx.f;
                return new X((r, c) -> {
                    Object a = lf.ev(r, c), b = rf.ev(r, c);
                    if (a == null || b == null) return null;
                    Type tt = t != null ? t : Values.valueType(a);
                    Object ca = Values.coerce(a, tt, null), cb = Values.coerce(b, tt, null);
                    if (ca instanceof Json ja) return Json.contains(ja, (Json) cb);
                    Set<Object> ks = keySet((List<?>) ca);
                    for (Object x : Values.flatten((List<?>) cb)) if (x == null || !ks.contains(Values.indexKey(x))) return false;
                    return true;
                }, Type.BOOL);
            }
            case "overlap": {
                X l = compile(scope, e.node(0)), rx = compile(scope, e.node(1));
                Type t = !Ops.unknown(l.type) ? l.type : !Ops.unknown(rx.type) ? rx.type : null;
                if (!(t == null || t.isArray()))
                    throw SqlErr.of("42883", "operator does not exist: %s && %s", l.type.pgName, rx.type.pgName);
                Ex lf = l.f, rf = rx.f;
                return new X((r, c) -> {
                    Object a = lf.ev(r, c), b = rf.ev(r, c);
                    if (a == null || b == null) return null;
                    Type tt = t != null ? t : Values.valueType(a);
                    Set<Object> ks = keySet((List<?>) Values.coerce(a, tt, null));
                    for (Object x : Values.flatten((List<?>) Values.coerce(b, tt, null))) if (x != null && ks.contains(Values.indexKey(x))) return true;
                    return false;
                }, Type.BOOL);
            }
            default: throw SqlErr.unsupported("expression %s", e);
        }
    }

    static Set<Object> keySet(List<?> a) {
        Set<Object> ks = new HashSet<>();
        for (Object x : Values.flatten(a)) if (x != null) ks.add(Values.indexKey(x));
        return ks;
    }

    static Boolean quantify(Ex test, Object v, Iterable<?> items, boolean any, Ctx c) {
        Boolean acc = !any;
        Object[] pair = new Object[2];
        pair[0] = v;
        for (Object item : items) {
            pair[1] = item;
            Object r = test.ev(pair, c);
            if (any) {
                if (Boolean.TRUE.equals(r)) return true;
                acc = Ops.or(acc, r);
            } else {
                if (Boolean.FALSE.equals(r)) return false;
                acc = Ops.and(acc, r);
            }
        }
        return acc;
    }

    static boolean textish(Type t) { return Ops.unknown(t) || t.isString(); }

    X compileCmp(List<Entry> scope, Node e) {
        String o = e.str(0);
        X lx = compile(scope, e.node(1)), rx = compile(scope, e.node(2));
        Type lt = lx.type, rt = rx.type;
        // postgres rejects mismatched operand types at plan time, even with no rows
        if (!Ops.unknown(lt) && !Ops.unknown(rt)
            && (!Objects.equals(lt.category, rt.category) || (lt.isArray() && rt.isArray() && !Objects.equals(lt.elem.category, rt.elem.category))))
            throw Ops.noOperator(lt, o, rt);
        if (lt == Type.JSON || rt == Type.JSON) throw Ops.noOperator(lt, o, rt);
        Ex lf = lx.f, rf = rx.f;
        Test test = testFor(o);
        boolean direct = !Ops.unknown(lt) && !Ops.unknown(rt) && lt != Type.BPCHAR && rt != Type.BPCHAR && (!lt.isDatetime() || lt == rt);
        if (direct) {
            Comparator<Object> cmp = Ops.comparatorFor(lt, db);
            return new X((r, c) -> {
                Object a = lf.ev(r, c), b = rf.ev(r, c);
                return a == null || b == null ? null : test.ok(cmp.compare(a, b));
            }, Type.BOOL);
        }
        // an enum compared to a literal still orders by label position
        Type et = lt.enumName != null ? lt : rt.enumName != null ? rt : null;
        Comparator<Object> cmp = et != null ? Ops.comparatorFor(et, db) : Ops.GENERIC;
        return new X((r, c) -> {
            Object a = lf.ev(r, c), b = rf.ev(r, c);
            if (a == null || b == null) return null;
            Object[] ab = Ops.align(a, lx.runtimeType(a), b, rx.runtimeType(b), o);
            return test.ok(cmp.compare(ab[0], ab[1]));
        }, Type.BOOL);
    }

    X compileLike(List<Entry> scope, Node e) {
        X x = compile(scope, e.node(0)), p = compile(scope, e.node(1));
        M opts = (M) e.get(2);
        boolean ci = opts.b("case-insensitive"), negated = opts.b("negated"), similar = opts.b("similar");
        String escape = opts.s("escape");
        for (Type t : new Type[]{x.type, p.type})
            if (!textish(t)) throw SqlErr.of("42883", "operator does not exist: %s %s %s", x.type.pgName, ci ? "~~*" : "~~", p.type.pgName);
        Map<String, Pattern> cache = new ConcurrentHashMap<>();
        Ex xf = x.f, pf = p.f;
        return new X((r, c) -> {
            Object v = xf.ev(r, c), pat = pf.ev(r, c);
            if (v == null || pat == null) return null;
            Pattern re = cache.get((String) pat);
            if (re == null) {
                re = similar ? Functions.similarPattern((String) pat, escape) : Ops.likeRegex((String) pat, escape, ci);
                if (cache.size() > 256) cache.clear();
                cache.put((String) pat, re);
            }
            return re.matcher(String.valueOf(v)).matches() != negated;
        }, Type.BOOL);
    }

    X compileBit(List<Entry> scope, Node e) {
        String o = e.str(0);
        List<X> cs = new ArrayList<>();
        for (int i = 1; i < e.a.length; i++) cs.add(compile(scope, e.node(i)));
        List<Type> ts = types(cs);
        for (Type t : ts)
            if (!(t.intRank >= 0 || t == Type.DYNAMIC)) {
                List<String> names = new ArrayList<>();
                for (Type x : ts) names.add(x.pgName);
                throw SqlErr.of("42883", "operator does not exist: %s", String.join(" " + o + " ", names));
            }
        Type t = Set.of("shl", "shr", "not").contains(o) ? ts.get(0)
            : ts.contains(Type.INT8) ? Type.INT8 : ts.contains(Type.INT4) || ts.contains(Type.DYNAMIC) ? Type.INT4 : Type.INT2;
        Function<Long, Object> out = t == Type.INT8 ? v -> v : t == Type.INT2 ? v -> (int) (short) (long) v : v -> (int) (long) v;
        Ex af = cs.get(0).f;
        if (o.equals("not")) return new X((r, c) -> { Object v = af.ev(r, c); return v == null ? null : out.apply(~((Number) v).longValue()); }, t);
        Ex bf = cs.get(1).f;
        java.util.function.LongBinaryOperator op = switch (o) {
            case "and" -> (a, b) -> a & b;
            case "or" -> (a, b) -> a | b;
            case "xor" -> (a, b) -> a ^ b;
            case "shl" -> (a, b) -> a << b;
            default -> (a, b) -> a >> b;
        };
        return new X((r, c) -> {
            Object a = af.ev(r, c), b = bf.ev(r, c);
            return a == null || b == null ? null : out.apply(op.applyAsLong(((Number) a).longValue(), ((Number) b).longValue()));
        }, t);
    }

    X compileCase(List<Entry> scope, Node e) {
        Node sw = e.node(0);
        List<List<Node>> whens = (List<List<Node>>) e.get(1);
        Node elseAst = e.node(2);
        Ex[] conds = new Ex[whens.size()];
        List<X> thens = new ArrayList<>();
        for (int i = 0; i < whens.size(); i++) {
            Node w = whens.get(i).get(0);
            conds[i] = compile(scope, sw != null ? cmpNode("=", sw, w) : w).f;
            thens.add(compile(scope, whens.get(i).get(1)));
        }
        X elseX = elseAst == null ? null : compile(scope, elseAst);
        List<Type> bts = types(thens);
        if (elseX != null) bts.add(elseX.type);
        Type t = Ops.commonType("CASE", bts);
        X[] ths = new X[thens.size()];
        for (int i = 0; i < ths.length; i++) ths[i] = resolveLiteral(whens.get(i).get(1), thens.get(i), t);
        X el = elseX == null ? null : resolveLiteral(elseAst, elseX, t);
        return new X((r, c) -> {
            X pick = el;
            for (int i = 0; i < conds.length; i++) if (Boolean.TRUE.equals(conds[i].ev(r, c))) { pick = ths[i]; break; }
            return pick == null ? null : Ops.conform(pick.f.ev(r, c), pick.type, t);
        }, t);
    }

    /** (a, b) op ANY/ALL (select x, y ...), op = or <>: a row matches when every field is equal, and differs when any field differs */
    @SuppressWarnings("unchecked")
    X compileRowQuantified(List<Entry> scope, Node e) {
        String o = e.str(0);
        if (!o.equals("=") && !o.equals("<>")) throw SqlErr.unsupported("row comparison %s with a subquery", o);
        List<Node> xs = (List<Node>) e.node(1).get(0);
        Sub s = planSubquery(scope, (M) e.get(2));
        int n = xs.size();
        if (n != s.plan.outs.size()) throw SqlErr.of("42601", n < s.plan.outs.size() ? "subquery has too many columns" : "subquery has too few columns");
        Ex[] fs = new Ex[n];
        Ex[] tests = new Ex[n];
        for (int i = 0; i < n; i++) {
            X x = compile(scope, xs.get(i));
            fs[i] = x.f;
            tests[i] = new Planner(db, paramTypes).compile(List.of(), cmpNode(o, refNode(0, x.type), refNode(1, s.plan.outs.get(i).type))).f;
        }
        boolean eq = o.equals("=");
        boolean any = "any".equals(e.get(3));
        Rows values = s.values;
        return new X((r, c) -> {
            Object[] vs = new Object[n];
            for (int i = 0; i < n; i++) vs[i] = fs[i].ev(r, c);
            Boolean acc = !any;
            Object[] pair = new Object[2];
            for (Object[] row : values.get(r, c)) {
                Boolean m = null;
                for (int i = 0; i < n; i++) {
                    pair[0] = vs[i];
                    pair[1] = row[i];
                    Object t = tests[i].ev(pair, c);
                    m = i == 0 ? (Boolean) t : eq ? Ops.and(m, t) : Ops.or(m, t);
                }
                if (any) {
                    if (Boolean.TRUE.equals(m)) return true;
                    acc = Ops.or(acc, m);
                } else {
                    if (Boolean.FALSE.equals(m)) return false;
                    acc = Ops.and(acc, m);
                }
            }
            return acc;
        }, Type.BOOL);
    }

    /** a row compared with the single row a subquery returns. no row makes the comparison
     *  null; more than one is an error, as for any subquery used as a value */
    @SuppressWarnings("unchecked")
    X compileRowSubquery(List<Entry> scope, Node e) {
        String o = e.str(0);
        List<Node> xs = (List<Node>) e.node(1).get(0);
        Sub s = planSubquery(scope, (M) e.get(2));
        int n = xs.size();
        if (n != s.plan.outs.size()) throw SqlErr.of("42601", n < s.plan.outs.size() ? "subquery has too many columns" : "subquery has too few columns");
        Ex[] fs = new Ex[n];
        List<Node> mine = new ArrayList<>(), theirs = new ArrayList<>();
        for (int i = 0; i < n; i++) {
            X x = compile(scope, xs.get(i));
            fs[i] = x.f;
            mine.add(refNode(i, x.type));
            theirs.add(refNode(n + i, s.plan.outs.get(i).type));
        }
        Node test = Parser.rowCmp(o, Node.of("row", mine), Node.of("row", theirs));
        Ex t = new Planner(db, paramTypes).compile(List.of(), test).f;
        Rows values = s.values;
        return new X((r, c) -> {
            List<Object[]> rows = values.get(r, c);
            if (rows.isEmpty()) return null;
            if (rows.size() > 1) throw SqlErr.of("21000", "more than one row returned by a subquery used as an expression");
            Object[] both = new Object[2 * n];
            for (int i = 0; i < n; i++) both[i] = fs[i].ev(r, c);
            System.arraycopy(rows.get(0), 0, both, n, n);
            return t.ev(both, c);
        }, Type.BOOL);
    }

    X compileQuantified(List<Entry> scope, Node e) {
        if (e.node(1) != null && e.node(1).is("row")) return compileRowQuantified(scope, e);
        String o = e.str(0);
        Sub s = planSubquery(scope, (M) e.get(2));
        if (s.plan.outs.size() != 1) throw SqlErr.of("42601", "subquery has too many columns");
        X x = compile(scope, e.node(1));
        Type st = subqueryType(s.plan);
        Ex test = new Planner(db, paramTypes).compile(List.of(), cmpNode(o, refNode(0, x.type), refNode(1, st))).f;
        boolean any = "any".equals(e.get(3));
        Ex xf = x.f;
        Rows values = s.values;
        if (any && o.equals("=") && !s.correlated && Ops.hashable(x.type, st)) {
            // uncorrelated IN probes a hash set built once per execution
            Object setKey = new Object();
            return new X((r, c) -> {
                Object[] probe = c.perExecution(setKey, () -> {
                    Set<Object> ks = new HashSet<>();
                    boolean hasNull = false;
                    for (Object[] row : values.get(r, c)) {
                        if (row[0] == null) hasNull = true;
                        else ks.add(Values.indexKey(row[0]));
                    }
                    return new Object[]{ks, hasNull};
                });
                Set<Object> ks = (Set<Object>) probe[0];
                boolean hasNull = (Boolean) probe[1];
                Object v = xf.ev(r, c);
                if (ks.isEmpty() && !hasNull) return false;
                if (v == null) return null;
                if (ks.contains(Values.indexKey(v))) return true;
                return hasNull ? null : false;
            }, Type.BOOL);
        }
        return new X((r, c) -> {
            Object v = xf.ev(r, c);
            List<Object> items = new ArrayList<>();
            for (Object[] row : values.get(r, c)) items.add(row[0]);
            return quantify(test, v, items, any, c);
        }, Type.BOOL);
    }

    static Type subqueryType(Plan plan) {
        Type t = plan.outs.get(0).type;
        return t == Type.UNKNOWN ? Type.TEXT : t;
    }

    /** a subquery inside an expression. an uncorrelated one runs once per execution */
    Sub planSubquery(List<Entry> scope, M sel) {
        boolean[] flag = {false};
        PList<List<Entry>> so = outerScopes;
        PList<boolean[]> sc = correlated;
        outerScopes = PList.cons(scope, outerScopes);
        correlated = PList.cons(flag, correlated);
        Plan plan;
        try { plan = planQuery(sel); } finally { outerScopes = so; correlated = sc; }
        Sub s = new Sub();
        s.plan = plan;
        s.correlated = flag[0];
        Rows run = (row, c) -> Query.run(c.db, plan, c.withOuter(row));
        s.values = s.correlated ? run : (row, c) -> c.perExecution(plan, () -> run.get(row, c));
        return s;
    }

    /** || for arrays and jsonb, null for text concatenation */
    static X collectionConcat(Ex lf, Type lt, Ex rf, Type rt) {
        if (lt.isArray() || rt.isArray()) {
            Type t = lt.isArray() ? lt : rt;
            Type elem = t.elem;
            Function<Object[], List<Object>> asArray = vt -> {
                Object v = vt[0];
                Type tt = (Type) vt[1];
                if (v == null) return List.of();
                if (tt.isArray()) return (List<Object>) Values.coerce(v, t, null);
                if (tt == Type.UNKNOWN && v instanceof String s && s.trim().startsWith("{")) return (List<Object>) Values.coerce(v, t, null);
                List<Object> one = new ArrayList<>();
                one.add(Values.coerce(v, elem, null));
                return one;
            };
            return new X((r, c) -> {
                Object a = lf.ev(r, c), b = rf.ev(r, c);
                if (a == null && b == null) return null;
                List<Object> out = new ArrayList<>(asArray.apply(new Object[]{a, lt}));
                out.addAll(asArray.apply(new Object[]{b, rt}));
                return out;
            }, t);
        }
        if (lt == Type.JSONB || rt == Type.JSONB)
            return new X((r, c) -> {
                Object a = lf.ev(r, c), b = rf.ev(r, c);
                if (a == null || b == null) return null;
                return Json.concat((Json) Values.coerce(a, Type.JSONB, null), (Json) Values.coerce(b, Type.JSONB, null));
            }, Type.JSONB);
        return null;
    }

    static void checkArity(String fname, List<X> xs, int n) {
        if (xs.size() != n) throw SqlErr.of("42883", "function %s does not exist", fname);
    }

    X compileFn(List<Entry> scope, String fname, Object args) {
        List<Node> asts = args instanceof List<?> l ? (List<Node>) l : List.of();
        List<X> xs = new ArrayList<>();
        for (Node a : asts) xs.add(compile(scope, a));
        switch (fname) {
            case "now": case "current_timestamp":
                checkArity(fname, xs, 0);
                return new X((r, c) -> c.now, Type.TIMESTAMPTZ);
            case "current_date":
                return new X((r, c) -> Values.coerce(c.now, Type.DATE, null), Type.DATE);
            case "gen_random_uuid":
                checkArity(fname, xs, 0);
                return new X((r, c) -> java.util.UUID.randomUUID(), Type.UUID);
            case "coalesce": {
                Type t = Ops.commonType("COALESCE", types(xs));
                X[] rs = new X[xs.size()];
                for (int i = 0; i < rs.length; i++) rs[i] = resolveLiteral(asts.get(i), xs.get(i), t);
                return new X((r, c) -> {
                    for (X x : rs) {
                        Object v = x.f.ev(r, c);
                        if (v != null) return Ops.conform(v, x.type, t);
                    }
                    return null;
                }, t);
            }
            case "greatest": case "least": {
                if (xs.isEmpty()) throw SqlErr.of("42601", "syntax error at or near \")\"");
                Type t = Ops.commonType(fname.toUpperCase(), types(xs));
                X[] rs = new X[xs.size()];
                for (int i = 0; i < rs.length; i++) rs[i] = resolveLiteral(asts.get(i), xs.get(i), t);
                Comparator<Object> cmp = Ops.comparatorFor(t, db);
                boolean greatest = fname.equals("greatest");
                return new X((r, c) -> {
                    Object best = null;
                    for (X x : rs) {
                        Object v = x.f.ev(r, c);
                        if (v == null) continue;
                        v = Ops.conform(v, x.type, t);
                        if (best == null) { best = v; continue; }
                        int k = cmp.compare(v, best);
                        if (greatest ? k > 0 : k < 0) best = v;
                    }
                    return best;
                }, t);
            }
            case "nullif": {
                checkArity(fname, xs, 2);
                Ex af = xs.get(0).f;
                Type t = xs.get(0).type;
                Ex eq = compile(scope, cmpNode("=", asts.get(0), asts.get(1))).f;
                return new X((r, c) -> {
                    Object a = af.ev(r, c);
                    if (a == null) return null;
                    return Boolean.TRUE.equals(eq.ev(r, c)) ? null : a;
                }, t == Type.UNKNOWN ? Type.TEXT : t);
            }
            case "lower": case "upper": {
                checkArity(fname, xs, 1);
                Ex f = xs.get(0).f;
                boolean lower = fname.equals("lower");
                return new X((r, c) -> {
                    Object v = f.ev(r, c);
                    if (v == null) return null;
                    String s = v instanceof String x ? x : Values.textForm(v);
                    return lower ? s.toLowerCase() : s.toUpperCase();
                }, Type.TEXT);
            }
            default:
        }
        X s = sequenceFn(fname, xs);
        if (s != null) return s;
        X f = Functions.compile(fname, xs);
        if (f != null) return f;
        return collectionFn(fname, xs);
    }

    static Sequence findSequence(Ctx c, Object name) {
        String n = Values.regclassName(name);
        Sequence sq = c.db.sequence(Names.resolveSequence(c.db, n));
        if (sq == null) throw SqlErr.of("42P01", "relation \"%s\" does not exist", n);
        return sq;
    }

    /** nextval, currval, setval, lastval and pg_get_serial_sequence */
    static X sequenceFn(String fname, List<X> xs) {
        switch (fname) {
            case "nextval": {
                checkArity(fname, xs, 1);
                Ex f = xs.get(0).f;
                return new X((r, c) -> {
                    Object n = f.ev(r, c);
                    return n == null ? null : Query.nextValue(findSequence(c, n), c);
                }, Type.INT8);
            }
            case "currval": {
                checkArity(fname, xs, 1);
                Ex f = xs.get(0).f;
                return new X((r, c) -> {
                    Object n = f.ev(r, c);
                    if (n == null) return null;
                    Sequence sq = findSequence(c, n);
                    Long v = c.session == null ? null : c.session.currval.get(sq.name);
                    if (v == null) throw SqlErr.of("55000", "currval of sequence \"%s\" is not yet defined in this session", sq.name);
                    return v;
                }, Type.INT8);
            }
            case "lastval":
                checkArity(fname, xs, 0);
                return new X((r, c) -> {
                    Long v = c.session == null ? null : c.session.lastval;
                    if (v == null) throw SqlErr.of("55000", "lastval is not yet defined in this session");
                    return v;
                }, Type.INT8);
            case "setval": {
                if (xs.size() < 2 || xs.size() > 3) checkArity(fname, xs, 2);
                Ex nf = xs.get(0).f, vf = xs.get(1).f, cf = xs.size() > 2 ? xs.get(2).f : null;
                return new X((r, c) -> {
                    Sequence sq = findSequence(c, nf.ev(r, c));
                    Object v0 = vf.ev(r, c);
                    Object called = cf == null ? Boolean.TRUE : cf.ev(r, c);
                    if (v0 == null) return null;
                    long v = ((Number) v0).longValue();
                    if (v < sq.min || v > sq.max)
                        throw SqlErr.of("22003", "setval: value %d is out of bounds for sequence \"%s\" (%d..%d)", v, sq.name, sq.min, sq.max);
                    boolean isCalled = Boolean.TRUE.equals(called);
                    synchronized (sq.state) { sq.state.value = v; sq.state.called = isCalled; }
                    if (isCalled && c.session != null) c.session.currval.put(sq.name, v);
                    return v;
                }, Type.INT8);
            }
            case "pg_get_serial_sequence": {
                checkArity(fname, xs, 2);
                Ex tf = xs.get(0).f, cf = xs.get(1).f;
                return new X((r, c) -> {
                    String tn = Values.regclassName(tf.ev(r, c));
                    Table t = c.db.table(Names.resolveTable(c.db, tn));
                    if (t == null) throw SqlErr.of("42P01", "relation \"%s\" does not exist", tn);
                    String cn = Values.regclassName(cf.ev(r, c));
                    Integer i = t.col(cn);
                    if (i == null) throw SqlErr.of("42703", "column \"%s\" of relation \"%s\" does not exist", cn, tn);
                    String sq = t.columns.get(i).sequence;
                    return sq;
                }, Type.TEXT);
            }
            default: return null;
        }
    }

    static long arrayLengthOf(Object v, long dim) {
        Object x = v;
        long d = dim;
        while (true) {
            if (!(x instanceof List<?> l) || l.isEmpty()) return -1;
            if (d == 1) return l.size();
            x = l.get(0);
            d--;
        }
    }

    /** array and json functions */
    static X collectionFn(String fname, List<X> xs) {
        Runnable noFn = () -> { throw Functions.noFunction(fname, xs); };
        Ex[] fs = Functions.fns(xs);
        Type t0 = xs.isEmpty() ? null : xs.get(0).type;
        Type textArray = Type.arrayOf(Type.TEXT);
        Function<Functions.FN, Ex> call = f -> (r, c) -> {
            Object[] vs = new Object[fs.length];
            for (int i = 0; i < fs.length; i++) vs[i] = fs[i].ev(r, c);
            return f.ap(vs);
        };
        java.util.function.IntPredicate is = n -> xs.size() == n;
        switch (fname) {
            case "array_length":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> { if (v[0] == null || v[1] == null) return null; long n = arrayLengthOf(v[0], ((Number) v[1]).longValue()); return n < 0 ? null : (int) n; }), Type.INT4);
            case "cardinality":
                if (!is.test(1)) noFn.run();
                return new X(call.apply(v -> v[0] == null ? null : Values.flatten((List<?>) v[0]).size()), Type.INT4);
            case "array_append":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> { List<Object> out = v[0] == null ? new ArrayList<>() : new ArrayList<>((List<?>) v[0]); out.add(v[1]); return out; }), t0);
            case "array_prepend":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> { List<Object> out = new ArrayList<>(); out.add(v[0]); if (v[1] != null) out.addAll((List<?>) v[1]); return out; }), xs.get(1).type);
            case "array_cat":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null && v[1] == null) return null;
                    List<Object> out = v[0] == null ? new ArrayList<>() : new ArrayList<>((List<?>) v[0]);
                    if (v[1] != null) out.addAll((List<?>) v[1]);
                    return out;
                }), t0.isArray() ? t0 : xs.get(1).type);
            case "array_position":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null) return null;
                    List<?> a = (List<?>) v[0];
                    Object k = Values.indexKey(v[1]);
                    for (int i = 0; i < a.size(); i++) if (Objects.equals(Values.indexKey(a.get(i)), k)) return i + 1;
                    return null;
                }), Type.INT4);
            case "array_remove":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null) return null;
                    Object k = Values.indexKey(v[1]);
                    List<Object> out = new ArrayList<>();
                    for (Object x : (List<?>) v[0]) if (!Objects.equals(Values.indexKey(x), k)) out.add(x);
                    return out;
                }), t0);
            case "array_to_string":
                if (!(is.test(2) || is.test(3))) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null || v[1] == null) return null;
                    Object nullText = v.length > 2 ? v[2] : null;
                    List<String> parts = new ArrayList<>();
                    for (Object x : Values.flatten((List<?>) v[0])) {
                        if (x != null) parts.add(Values.textForm(x));
                        else if (nullText != null) parts.add((String) nullText);
                    }
                    return String.join((String) v[1], parts);
                }), Type.TEXT);
            case "jsonb_build_object":
                if (xs.size() % 2 == 1) throw SqlErr.of("22023", "argument list must have even number of elements");
                return new X(call.apply(v -> {
                    Map<String, Object> m = new HashMap<>();
                    for (int i = 0; i < v.length; i += 2) {
                        if (v[i] == null) throw SqlErr.of("22004", "argument 1: key must not be null");
                        m.put(Values.textForm(v[i]), Ops.jsonScalar(v[i + 1]));
                    }
                    return Json.fromData(m);
                }), Type.JSONB);
            case "jsonb_build_array":
                return new X(call.apply(v -> {
                    List<Object> l = new ArrayList<>();
                    for (Object x : v) l.add(Ops.jsonScalar(x));
                    return Json.fromData(l);
                }), Type.JSONB);
            case "json_build_object":
                if (xs.size() % 2 == 1) throw SqlErr.of("22023", "argument list must have even number of elements");
                return new X(call.apply(v -> {
                    List<String> parts = new ArrayList<>();
                    for (int i = 0; i < v.length; i += 2) {
                        if (v[i] == null) throw SqlErr.of("22004", "argument 1: key must not be null");
                        parts.add(Json.dataText(Values.textForm(v[i])) + " : " + Ops.jsonText(v[i + 1]));
                    }
                    return Json.jsonValue("{" + String.join(", ", parts) + "}");
                }), Type.JSON);
            case "json_build_array":
                return new X(call.apply(v -> {
                    List<String> parts = new ArrayList<>();
                    for (Object x : v) parts.add(Ops.jsonText(x));
                    return Json.jsonValue("[" + String.join(", ", parts) + "]");
                }), Type.JSON);
            case "to_json":
                if (!is.test(1)) noFn.run();
                return new X(call.apply(v -> v[0] == null ? null : Json.jsonValue(Ops.jsonText(v[0]))), Type.JSON);
            case "json_typeof": case "json_array_length": case "jsonb_strip_nulls": case "json_strip_nulls": case "jsonb_pretty": {
                if (!is.test(1)) noFn.run();
                Type kind = fname.startsWith("jsonb") ? Type.JSONB : Type.JSON;
                if (!(t0 == kind || Ops.unknown(t0))) noFn.run();
                switch (fname) {
                    case "json_typeof":
                        return new X(call.apply(v -> v[0] == null ? null : ((Json) Values.coerce(v[0], Type.JSON, null)).typeOf()), Type.TEXT);
                    case "json_array_length":
                        return new X(call.apply(v -> {
                            if (v[0] == null) return null;
                            Object data = ((Json) Values.coerce(v[0], Type.JSON, null)).data;
                            if (data instanceof List<?> l) return l.size();
                            throw SqlErr.of("22023", "cannot get array length of a scalar");
                        }), Type.INT4);
                    case "jsonb_pretty":
                        return new X(call.apply(v -> v[0] == null ? null : ((Json) Values.coerce(v[0], Type.JSONB, null)).pretty()), Type.TEXT);
                    default:
                        return new X(call.apply(v -> v[0] == null ? null : ((Json) Values.coerce(v[0], kind, null)).stripNulls()), kind);
                }
            }
            case "jsonb_extract_path": case "jsonb_extract_path_text": case "json_extract_path": case "json_extract_path_text": {
                if (xs.isEmpty()) noFn.run();
                Type kind = fname.startsWith("jsonb") ? Type.JSONB : Type.JSON;
                boolean text = fname.endsWith("_text");
                return new X(call.apply(v -> {
                    if (v[0] == null) return null;
                    List<Object> steps = new ArrayList<>();
                    for (int i = 1; i < v.length; i++) { if (v[i] == null) return null; steps.add(Values.textForm(v[i])); }
                    Json r = ((Json) Values.coerce(v[0], kind, null)).path(steps);
                    return text ? Json.asText(r) : r;
                }), text ? Type.TEXT : kind);
            }
            case "jsonb_set": case "jsonb_insert":
                if (!(is.test(3) || is.test(4))) noFn.run();
                if (!(t0 == Type.JSONB || Ops.unknown(t0))) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null || v[1] == null || v[2] == null) return null;
                    Json j = (Json) Values.coerce(v[0], Type.JSONB, null);
                    List<?> path = (List<?>) Values.coerce(v[1], textArray, null);
                    Json nv = (Json) Values.coerce(v[2], Type.JSONB, null);
                    boolean flag = v.length > 3 ? Boolean.TRUE.equals(v[3]) : fname.equals("jsonb_set");
                    return fname.equals("jsonb_set") ? j.setPath(path, nv, flag) : j.insertPath(path, nv, flag);
                }), Type.JSONB);
            case "jsonb_exists": case "jsonb_exists_any": case "jsonb_exists_all":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null || v[1] == null) return null;
                    Json j = (Json) Values.coerce(v[0], Type.JSONB, null);
                    if (fname.equals("jsonb_exists")) return j.hasKey((String) v[1]);
                    boolean any = fname.equals("jsonb_exists_any");
                    for (Object k : (List<?>) v[1]) {
                        boolean has = k != null && j.hasKey((String) k);
                        if (any && has) return true;
                        if (!any && !has) return false;
                    }
                    return !any;
                }), Type.BOOL);
            case "array_upper": case "array_lower":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null || v[1] == null) return null;
                    long n = arrayLengthOf(v[0], ((Number) v[1]).longValue());
                    if (n < 0) return null;
                    return fname.equals("array_lower") ? 1 : (int) n;
                }), Type.INT4);
            case "array_ndims":
                if (!is.test(1)) noFn.run();
                return new X(call.apply(v -> {
                    if (!(v[0] instanceof List<?> l) || l.isEmpty()) return null;
                    int n = 0;
                    Object x = v[0];
                    while (x instanceof List<?> xl) { n++; x = xl.isEmpty() ? null : xl.get(0); }
                    return n;
                }), Type.INT4);
            case "array_replace":
                if (!is.test(3)) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null) return null;
                    Object k = Values.indexKey(v[1]);
                    List<Object> out = new ArrayList<>();
                    for (Object x : (List<?>) v[0]) out.add(Objects.equals(Values.indexKey(x), k) ? v[2] : x);
                    return out;
                }), t0);
            case "array_positions":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null) return null;
                    Object k = Values.indexKey(v[1]);
                    List<Object> out = new ArrayList<>();
                    List<?> a = (List<?>) v[0];
                    for (int i = 0; i < a.size(); i++) if (Objects.equals(Values.indexKey(a.get(i)), k)) out.add(i + 1);
                    return out;
                }), Type.arrayOf(Type.INT4));
            case "trim_array":
                if (!is.test(2)) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null || v[1] == null) return null;
                    List<?> a = (List<?>) v[0];
                    long n = ((Number) v[1]).longValue();
                    if (n < 0 || n > a.size()) throw SqlErr.of("2202E", "number of elements to trim must be between 0 and %d", a.size());
                    return new ArrayList<>(a.subList(0, (int) (a.size() - n)));
                }), t0);
            case "to_jsonb":
                if (!is.test(1)) noFn.run();
                return new X(call.apply(v -> v[0] == null ? null : Json.fromData(Ops.jsonScalar(v[0]))), Type.JSONB);
            case "jsonb_typeof":
                if (!is.test(1)) noFn.run();
                return new X(call.apply(v -> v[0] == null ? null : ((Json) Values.coerce(v[0], Type.JSONB, null)).typeOf()), Type.TEXT);
            case "jsonb_array_length":
                if (!is.test(1)) noFn.run();
                return new X(call.apply(v -> {
                    if (v[0] == null) return null;
                    Object data = ((Json) Values.coerce(v[0], Type.JSONB, null)).data;
                    if (data instanceof List<?> l) return l.size();
                    throw SqlErr.of("22023", "cannot get array length of a non-array");
                }), Type.INT4);
            default:
                throw Functions.noFunction(fname, xs);
        }
    }

    // select items

    /** a cast of an unlabeled expression, possibly through other casts, which postgres labels by its type */
    static boolean typedCast(Node x) {
        return x.is("cast") && (labelFor(x.node(0)).equals("?column?") || typedCast(x.node(0)));
    }

    static String labelFor(Node e) {
        switch (e.op) {
            case "col": return e.str(1);
            case "ref": return ((Entry) e.get(0)).name;
            case "fn": return e.str(0).matches("^[a-z_].*") ? e.str(0) : "?column?";
            case "window": return ((M) e.get(0)).s("fn");
            case "case": return "case";
            case "exists": return "exists";
            case "array": return "array";
            case "subscript": case "slice": return labelFor(e.node(0));
            case "subquery": {
                List<M> items = ((M) e.get(0)).l("items");
                if (!items.isEmpty() && "expr".equals(items.get(0).s("kind")))
                    return items.get(0).has("alias") ? items.get(0).s("alias") : labelFor(items.get(0).n("expr"));
                return "?column?";
            }
            case "cast": {
                String inner = labelFor(e.node(0));
                if (!inner.equals("?column?") && !typedCast(e.node(0))) return inner;
                Type t = ((Parser.TypeSpec) e.get(1)).type();
                Type b = t.isArray() ? t.elem : t;
                return b == Type.UNKNOWN || b == Type.DYNAMIC ? "text" : b.udtName;
            }
            default: return "?column?";
        }
    }

    static final class Item {
        String label;
        Node expr;

        Item(String label, Node expr) { this.label = label; this.expr = expr; }
    }

    /** select items with * expanded to column references */
    static List<Item> expandItems(List<Entry> scope, List<Entry> star, List<M> items) {
        List<Item> out = new ArrayList<>();
        for (M it : items) {
            if ("all".equals(it.s("kind"))) {
                String table = it.s("table");
                List<Entry> cols;
                if (table != null) {
                    cols = new ArrayList<>();
                    for (Entry e : scope) if (table.equals(e.source) && !e.merged) cols.add(e);
                    if (cols.isEmpty()) throw SqlErr.of("42P01", "missing FROM-clause entry for table \"%s\"", table);
                } else cols = star;
                if (scope.isEmpty()) throw SqlErr.of("42601", "SELECT * with no tables specified is not valid");
                for (Entry e : cols) out.add(new Item(e.name, Node.of("ref", e)));
            } else {
                Node expr = it.n("expr");
                out.add(new Item(it.has("alias") ? it.s("alias") : labelFor(expr), expr));
            }
        }
        return out;
    }

    List<Out> compileOutputs(List<Entry> scope, List<Item> expanded) {
        List<Out> outs = new ArrayList<>();
        for (Item it : expanded) {
            X x = compile(scope, it.expr);
            outs.add(new Out(it.label, x.column == null ? null : x.column.table, x.type, x.f));
        }
        return outs;
    }

    List<Out> outputColumns(List<Entry> scope, List<M> items) {
        return compileOutputs(scope, expandItems(scope, scope, items));
    }

    // aggregates

    static boolean isAggregate(Object ast) {
        return ast instanceof Node n && n.is("fn") && AGGREGATES.contains(n.str(0));
    }

    /** applies f to every expression inside a window call */
    static M windowExprs(M w, Function<Node, Node> f) {
        M out = new M(w);
        if (w.get("args") instanceof List<?> args) {
            List<Node> as = new ArrayList<>();
            for (Object a : args) as.add(f.apply((Node) a));
            out.put("args", as);
        }
        if (w.has("filter")) out.put("filter", f.apply(w.n("filter")));
        M spec = new M(w.m("spec"));
        List<Node> part = new ArrayList<>();
        for (Object p : spec.l("partition")) part.add(f.apply((Node) p));
        spec.put("partition", part);
        List<M> order = new ArrayList<>();
        for (Object o : spec.l("order")) order.add(((M) o).with("expr", f.apply(((M) o).n("expr"))));
        spec.put("order", order);
        out.put("spec", spec);
        return out;
    }

    static boolean containsAggregate(Object ast) {
        if (isAggregate(ast)) return true;
        if (ast instanceof Node n && n.is("window")) {
            boolean[] found = {false};
            windowExprs((M) n.get(0), x -> { if (containsAggregate(x)) found[0] = true; return x; });
            if (found[0]) return true;
        }
        if (ast instanceof Node n) { for (Object a : n.a) if (containsAggregate(a)) return true; }
        else if (ast instanceof List<?> l) { for (Object a : l) if (containsAggregate(a)) return true; }
        return false;
    }

    static boolean containsWindow(Object ast) {
        if (ast instanceof Node n) {
            if (n.is("window")) return true;
            for (Object a : n.a) if (containsWindow(a)) return true;
        } else if (ast instanceof List<?> l) { for (Object a : l) if (containsWindow(a)) return true; }
        return false;
    }

    static Object mapAst(Object x, Function<Node, Node> f) {
        if (x instanceof Node n) return f.apply(n);
        if (x instanceof List<?> l) {
            List<Object> out = new ArrayList<>(l.size());
            for (Object a : l) out.add(mapAst(a, f));
            return out;
        }
        return x;
    }

    static Node mapArgs(Node n, Function<Node, Node> f) {
        Object[] a = new Object[n.a.length];
        for (int i = 0; i < a.length; i++) a[i] = mapAst(n.a[i], f);
        return new Node(n.op, a);
    }

    /** replaces window calls with [:win i], collecting the calls */
    static Node extractWindows(Node ast, List<M> wins) {
        if (ast == null) return null;
        if (ast.is("window")) {
            M w = (M) ast.get(0);
            windowExprs(w, x -> { if (containsWindow(x)) throw SqlErr.of("42P20", "window function calls cannot be nested"); return x; });
            int i = wins.indexOf(w);
            if (i < 0) { wins.add(w); i = wins.size() - 1; }
            return Node.of("win", i);
        }
        return mapArgs(ast, x -> extractWindows(x, wins));
    }

    /** replaces aggregate calls with [:agg i], collecting the calls */
    static Node extractAggregates(Node ast, List<Node> aggs) {
        if (ast == null) return null;
        if (ast.is("window")) return Node.of("window", windowExprs((M) ast.get(0), x -> extractAggregates(x, aggs)));
        if (isAggregate(ast)) {
            if (containsAggregate(ast.get(1))) throw SqlErr.of("42803", "aggregate function calls cannot be nested");
            int i = aggs.indexOf(ast);
            if (i < 0) { aggs.add(ast); i = aggs.size() - 1; }
            return Node.of("agg", i);
        }
        return mapArgs(ast, x -> extractAggregates(x, aggs));
    }

    static <T> List<T> distinctBy(Function<T, Object> k, List<T> items) {
        Set<Object> seen = new HashSet<>();
        List<T> out = new ArrayList<>();
        for (T item : items) if (seen.add(k.apply(item))) out.add(item);
        return out;
    }

    static BigDecimal toNumeric(Object v) { return (BigDecimal) Values.coerce(v, Type.NUMERIC, null); }

    OrderKey compileOrderKey(List<Entry> scope, M o) {
        X x = compile(scope, o.n("expr"));
        boolean asc = o.b("asc");
        String nulls = o.s("nulls");
        return new OrderKey(x.f, Ops.comparatorFor(x.type, db), asc, nulls != null ? nulls.equals("first") : !asc, x.type);
    }

    /** one aggregate over a group's rows */
    Agg compileAggregate(List<Entry> scope, Node call) {
        String fname = call.str(0);
        Object args = call.get(1);
        boolean distinct = "distinct".equals(call.get(2));
        List<M> orderBy = (List<M>) call.get(3);
        Node filter = (Node) call.get(4);
        // postgres sorts to find distinct values, so they come out in order
        if ((orderBy == null || orderBy.isEmpty()) && distinct && args instanceof List<?> l && !l.isEmpty())
            orderBy = List.of(M.of("expr", l.get(0), "asc", true));
        Agg agg = compileAggregate2(scope, fname, args, distinct);
        if (orderBy != null && !orderBy.isEmpty()) {
            // ORDER BY inside the call sorts the group's rows first
            OrderKey[] ks = new OrderKey[orderBy.size()];
            for (int i = 0; i < ks.length; i++) ks[i] = compileOrderKey(scope, orderBy.get(i));
            Agg.F f = agg.f;
            Agg sorted = new Agg((rows, c) -> f.ap(Query.sortRows(ks, c, rows), c), agg.type);
            agg = sorted;
        }
        if (filter != null) {
            X p = compile(scope, filter);
            if (!(p.type == Type.BOOL || Ops.unknown(p.type)))
                throw SqlErr.of("42804", "argument of FILTER must be type boolean, not type %s", p.type.pgName);
            if (containsAggregate(filter)) throw SqlErr.of("42803", "aggregate functions are not allowed in FILTER");
            Ex pred = p.f;
            Agg.F f = agg.f;
            Agg out = agg.copy();
            out.f = (rows, c) -> {
                List<Object[]> kept = new ArrayList<>();
                for (Object[] r : rows) if (Boolean.TRUE.equals(pred.ev(r, c))) kept.add(r);
                return f.ap(kept, c);
            };
            if (agg.running()) {
                Agg.Step step = agg.step;
                out.step = (s, row, c) -> Boolean.TRUE.equals(pred.ev(row, c)) ? step.ap(s, row, c) : s;
            }
            agg = out;
        }
        return agg;
    }

    interface Seed { Object ap(Object v); }
    interface Combine { Object ap(Object state, Object v); }

    private Agg compileAggregate2(List<Entry> scope, String fname, Object args, boolean distinct) {
        List<X> xs = new ArrayList<>();
        if (args instanceof List<?> l) for (Object a : l) xs.add(compile(scope, (Node) a));
        X x = xs.isEmpty() ? null : xs.get(0);
        X sep = xs.size() > 1 ? xs.get(1) : null;
        Type t = x == null ? null : x.type;
        java.util.function.BiFunction<List<Object[]>, Ctx, List<Object>> values = (rows, c) -> {
            List<Object> vs = new ArrayList<>();
            for (Object[] r : rows) { Object v = x.f.ev(r, c); if (v != null) vs.add(v); }
            return distinct ? distinctBy(Values::indexKey, vs) : vs;
        };
        Runnable noFn = () -> { throw Functions.noFunction(fname, xs); };
        java.util.function.IntConsumer arity = n -> { if (xs.size() != n) noFn.run(); };
        Function<Function<List<Object>, Object>, Agg.F> over = f -> (rows, c) -> {
            List<Object> vs = values.apply(rows, c);
            return vs.isEmpty() ? null : f.apply(vs);
        };
        // running form for window frames that only grow: state starts null, the first non-null value seeds it
        java.util.function.BiFunction<Agg, Object[], Agg> running = (agg, fns) -> {
            if (distinct) return agg;
            Seed seed = (Seed) fns[0];
            Combine combine = (Combine) fns[1];
            Agg.Done finish = (Agg.Done) fns[2];
            Ex xf = x.f;
            agg.init = null;
            agg.step = (state, row, c) -> {
                Object v = xf.ev(row, c);
                if (v == null) return state;
                return state == null ? seed.ap(v) : combine.ap(state, v);
            };
            agg.done = s -> s == null ? null : finish.ap(s);
            return agg;
        };
        switch (fname) {
            case "count": {
                if ("star".equals(args)) {
                    Agg a = new Agg((rows, c) -> (long) rows.size(), Type.INT8);
                    a.init = 0L;
                    a.step = (n, row, c) -> (Long) n + 1;
                    a.done = n -> n;
                    return a;
                }
                arity.accept(1);
                Agg a = new Agg((rows, c) -> (long) values.apply(rows, c).size(), Type.INT8);
                if (!distinct) {
                    Ex xf = x.f;
                    a.init = 0L;
                    a.step = (n, row, c) -> xf.ev(row, c) == null ? n : (Long) n + 1;
                    a.done = n -> n;
                }
                return a;
            }
            case "sum": {
                arity.accept(1);
                if (t == Type.INT2 || t == Type.INT4)
                    return running.apply(new Agg(over.apply(vs -> { long s = 0; for (Object v : vs) s = Math.addExact(s, ((Number) v).longValue()); return s; }), Type.INT8),
                        new Object[]{(Seed) v -> ((Number) v).longValue(), (Combine) (s, v) -> Math.addExact((Long) s, ((Number) v).longValue()), (Agg.Done) s -> s});
                if (t == Type.INT8 || t == Type.NUMERIC)
                    return running.apply(new Agg(over.apply(vs -> { BigDecimal s = BigDecimal.ZERO; for (Object v : vs) s = s.add(toNumeric(v)); return s; }), Type.NUMERIC),
                        new Object[]{(Seed) Planner::toNumeric, (Combine) (s, v) -> ((BigDecimal) s).add(toNumeric(v)), (Agg.Done) s -> s});
                if (t == Type.FLOAT4)
                    return running.apply(new Agg(over.apply(vs -> { double s = 0; for (Object v : vs) s += ((Number) v).doubleValue(); return (float) s; }), Type.FLOAT4),
                        new Object[]{(Seed) v -> ((Number) v).doubleValue(), (Combine) (s, v) -> (Double) s + ((Number) v).doubleValue(), (Agg.Done) s -> (float) (double) (Double) s});
                if (t == Type.FLOAT8)
                    return running.apply(new Agg(over.apply(vs -> { double s = 0; for (Object v : vs) s += ((Number) v).doubleValue(); return s; }), Type.FLOAT8),
                        new Object[]{(Seed) v -> ((Number) v).doubleValue(), (Combine) (s, v) -> (Double) s + ((Number) v).doubleValue(), (Agg.Done) s -> s});
                noFn.run();
                return null;
            }
            case "avg": {
                arity.accept(1);
                if (t != null && t.isNumeric() && t != Type.FLOAT4 && t != Type.FLOAT8)
                    return running.apply(new Agg(over.apply(vs -> {
                            BigDecimal s = BigDecimal.ZERO;
                            for (Object v : vs) s = s.add(toNumeric(v));
                            return Ops.numericArith("/", s, BigDecimal.valueOf(vs.size()));
                        }), Type.NUMERIC),
                        new Object[]{(Seed) v -> new Object[]{toNumeric(v), 1L},
                            (Combine) (s, v) -> new Object[]{((BigDecimal) ((Object[]) s)[0]).add(toNumeric(v)), (Long) ((Object[]) s)[1] + 1},
                            (Agg.Done) s -> Ops.numericArith("/", (BigDecimal) ((Object[]) s)[0], BigDecimal.valueOf((Long) ((Object[]) s)[1]))});
                if (t == Type.FLOAT4 || t == Type.FLOAT8)
                    return running.apply(new Agg(over.apply(vs -> {
                            double s = 0;
                            for (Object v : vs) s += ((Number) v).doubleValue();
                            return s / vs.size();
                        }), Type.FLOAT8),
                        new Object[]{(Seed) v -> new double[]{((Number) v).doubleValue(), 1},
                            (Combine) (s, v) -> new double[]{((double[]) s)[0] + ((Number) v).doubleValue(), ((double[]) s)[1] + 1},
                            (Agg.Done) s -> ((double[]) s)[0] / ((double[]) s)[1]});
                noFn.run();
                return null;
            }
            case "min": case "max": {
                arity.accept(1);
                boolean min = fname.equals("min");
                Comparator<Object> cmp = Ops.comparatorFor(t, db);
                Combine pick = (a, b) -> { int k = cmp.compare(a, b); return (min ? k > 0 : k < 0) ? b : a; };
                return running.apply(new Agg(over.apply(vs -> { Object best = vs.get(0); for (int i = 1; i < vs.size(); i++) best = pick.ap(best, vs.get(i)); return best; }),
                    t == Type.UNKNOWN ? Type.TEXT : t), new Object[]{(Seed) v -> v, pick, (Agg.Done) s -> s});
            }
            case "bool_and": case "every":
                arity.accept(1);
                if (t != Type.BOOL) noFn.run();
                return new Agg(over.apply(vs -> { for (Object v : vs) if (!Boolean.TRUE.equals(v)) return false; return true; }), Type.BOOL);
            case "bool_or":
                arity.accept(1);
                if (t != Type.BOOL) noFn.run();
                return new Agg(over.apply(vs -> { for (Object v : vs) if (Boolean.TRUE.equals(v)) return true; return false; }), Type.BOOL);
            case "string_agg": {
                arity.accept(2);
                if (!(t == Type.UNKNOWN || t.isString())) noFn.run();
                Ex xf = x.f, sf = sep.f;
                return new Agg((rows, c) -> {
                    List<Object[]> pairs = new ArrayList<>();
                    for (Object[] r : rows) {
                        Object v = xf.ev(r, c);
                        if (v != null) pairs.add(new Object[]{Ops.textOf(v, t), sf.ev(r, c)});
                    }
                    if (distinct) pairs = distinctBy(p -> p[0], pairs);
                    if (pairs.isEmpty()) return null;
                    StringBuilder sb = new StringBuilder((String) pairs.get(0)[0]);
                    for (int i = 1; i < pairs.size(); i++) {
                        Object d = pairs.get(i)[1];
                        if (d != null) sb.append(d);
                        sb.append(pairs.get(i)[0]);
                    }
                    return sb.toString();
                }, Type.TEXT);
            }
            // array_agg and jsonb_agg keep nulls
            case "array_agg": {
                arity.accept(1);
                Ex xf = x.f;
                Type to = t == Type.UNKNOWN ? Type.TEXT : t;
                Type rt = t.isArray() ? t : Ops.unknown(t) ? Type.arrayOf(Type.TEXT) : Type.arrayOf(t);
                return new Agg((rows, c) -> {
                    if (rows.isEmpty()) return null;
                    List<Object> out = new ArrayList<>();
                    for (Object[] r : rows) out.add(Ops.conform(xf.ev(r, c), t, to));
                    return distinct ? distinctBy(Values::indexKey, out) : out;
                }, rt);
            }
            case "jsonb_agg": {
                arity.accept(1);
                Ex xf = x.f;
                return new Agg((rows, c) -> {
                    if (rows.isEmpty()) return null;
                    List<Object> out = new ArrayList<>();
                    for (Object[] r : rows) out.add(Ops.jsonScalar(xf.ev(r, c)));
                    return Json.fromData(distinct ? distinctBy(Json::normalize, out) : out);
                }, Type.JSONB);
            }
            // json keeps each value's own text, joined the way postgres writes it
            case "json_agg": {
                arity.accept(1);
                Ex xf = x.f;
                return new Agg((rows, c) -> {
                    if (rows.isEmpty()) return null;
                    List<Object> vs = new ArrayList<>();
                    for (Object[] r : rows) vs.add(xf.ev(r, c));
                    if (distinct) vs = distinctBy(Values::indexKey, vs);
                    List<String> parts = new ArrayList<>();
                    for (Object v : vs) parts.add(Ops.jsonText(v));
                    return Json.jsonValue("[" + String.join(", ", parts) + "]");
                }, Type.JSON);
            }
            case "json_object_agg": {
                arity.accept(2);
                Ex xf = x.f, sf = sep.f;
                return new Agg((rows, c) -> {
                    if (rows.isEmpty()) return null;
                    List<String> parts = new ArrayList<>();
                    for (Object[] r : rows) {
                        Object k = xf.ev(r, c);
                        if (k == null) throw SqlErr.of("22004", "field name must not be null");
                        parts.add(Json.dataText(Values.textForm(k)) + " : " + Ops.jsonText(sf.ev(r, c)));
                    }
                    return Json.jsonValue("{ " + String.join(", ", parts) + " }");
                }, Type.JSON);
            }
            case "jsonb_object_agg": {
                arity.accept(2);
                Ex xf = x.f, sf = sep.f;
                return new Agg((rows, c) -> {
                    if (rows.isEmpty()) return null;
                    Map<String, Object> m = new HashMap<>();
                    for (Object[] r : rows) {
                        Object k = xf.ev(r, c);
                        if (k == null) throw SqlErr.of("22004", "field name must not be null");
                        m.put(Values.textForm(k), Ops.jsonScalar(sf.ev(r, c)));
                    }
                    return Json.fromData(m);
                }, Type.JSONB);
            }
            default:
                noFn.run();
                return null;
        }
    }

    // grouping

    static Node entryRef(Entry e) {
        return Node.of("colref", e.idx >= 0 ? (Object) e.idx : (Object) toList(e.idxs));
    }

    static List<Integer> toList(int[] a) {
        List<Integer> l = new ArrayList<>(a.length);
        for (int x : a) l.add(x);
        return l;
    }

    /** resolves column references so equivalent expressions compare equal */
    Object normalizeAst(List<Entry> scope, Object ast) {
        if (ast instanceof Node n) {
            if (n.is("col") && n.get(1) instanceof String) {
                Resolved col = resolveColumn(scope, n.str(0), n.str(1));
                return col.outer() ? Node.of("outer-ref", col.depth, entryRef(col.entry)) : entryRef(col.entry);
            }
            if (n.is("ref") && n.get(0) instanceof Entry e) return entryRef(e);
            if (subqueryNode(n)) return n;
            Object[] a = new Object[n.a.length];
            for (int i = 0; i < a.length; i++) a[i] = normalizeAst(scope, n.a[i]);
            return new Node(n.op, a);
        }
        if (ast instanceof List<?> l) {
            List<Object> out = new ArrayList<>(l.size());
            for (Object x : l) out.add(normalizeAst(scope, x));
            return out;
        }
        return ast;
    }

    static Long ordinal(Node e) {
        if (e != null && e.is("lit") && (e.get(0) instanceof Integer || e.get(0) instanceof Long) && (e.get(1) == Type.INT4 || e.get(1) == Type.INT8))
            return ((Number) e.get(0)).longValue();
        return null;
    }

    /** output column named by an unqualified reference that isn't an input column */
    static Item outputAlias(List<Entry> scope, List<Item> expanded, Node e) {
        if (e != null && e.is("col") && e.get(0) == null) {
            String b = e.str(1);
            for (Entry en : scope) if (b.equals(en.name)) return null;
            for (Item it : expanded) if (b.equals(it.label)) return it;
        }
        return null;
    }

    /** GROUP BY accepts output positions and output aliases as well as input expressions */
    static List<Node> resolveGroupBy(List<Entry> scope, List<Item> expanded, List<Node> groupBy) {
        List<Node> out = new ArrayList<>();
        for (Node g : groupBy) {
            Long n = ordinal(g);
            if (n != null) {
                if (n < 1 || n > expanded.size()) throw SqlErr.of("42P10", "GROUP BY position %d is not in select list", n);
                out.add(expanded.get((int) (n - 1)).expr);
            } else {
                Item a = outputAlias(scope, expanded, g);
                out.add(a != null ? a.expr : g);
            }
        }
        return out;
    }

    /** rejects bare columns that are neither grouped nor functionally dependent on a grouped primary key */
    Consumer<Object> groupingChecker(List<Entry> scope, List<Node> groupExprs) {
        Set<Object> grouped = new HashSet<>();
        for (Node g : groupExprs) grouped.add(normalizeAst(scope, g));
        Set<Object> groupedCols = new HashSet<>();
        for (Object g : grouped) if (g instanceof Node n && n.is("colref")) groupedCols.add(n.get(0));
        return new Consumer<>() {
            public void accept(Object ast) {
                if (ast instanceof List<?> l) { for (Object x : l) accept(x); return; }
                if (!(ast instanceof Node n)) return;
                if (grouped.contains(normalizeAst(scope, n))) return;
                if (n.is("agg")) return;
                if (n.is("col") || n.is("ref")) {
                    Entry col;
                    boolean outer = false;
                    if (n.is("ref")) col = (Entry) n.get(0);
                    else { Resolved r = resolveColumn(scope, n.str(0), n.str(1)); col = r.entry; outer = r.outer(); }
                    Object k = col.idx >= 0 ? (Object) col.idx : (Object) toList(col.idxs);
                    boolean pkGrouped = false;
                    if (col.pk != null && col.pk.length > 0) {
                        pkGrouped = true;
                        for (int p : col.pk) if (!groupedCols.contains(p)) pkGrouped = false;
                    }
                    if (!(outer || groupedCols.contains(k) || pkGrouped))
                        throw SqlErr.of("42803", "column \"%s.%s\" must appear in the GROUP BY clause or be used in an aggregate function", col.source, col.name);
                    return;
                }
                for (Object a : n.a) accept(a);
            }
        };
    }

    OrderKey orderKey(List<Entry> scope, List<Item> expanded, List<Out> outs, M o, Consumer<Object> check) {
        Node expr = o.n("expr");
        Long n = ordinal(expr);
        Item alias = outputAlias(scope, expanded, expr);
        Ex f;
        Type t;
        if (n != null) {
            if (n < 1 || n > outs.size()) throw SqlErr.of("42P10", "ORDER BY position %d is not in select list", n);
            Out out = outs.get((int) (n - 1));
            f = out.f; t = out.type;
        } else if (alias != null) {
            Out out = outs.get(expanded.indexOf(alias));
            f = out.f; t = out.type;
        } else {
            check.accept(expr);
            X x = compile(scope, expr);
            f = x.f; t = x.type;
        }
        boolean asc = o.b("asc");
        String nulls = o.s("nulls");
        // postgres treats null as larger than any value
        return new OrderKey(f, Ops.comparatorFor(t, db), asc, nulls != null ? nulls.equals("first") : !asc, t);
    }

    // statements and the tables they read

    private static final ConcurrentHashMap<Id, List<String>> TABLES_CACHE = new ConcurrentHashMap<>();

    static void eachMap(Object x, Consumer<M> f) {
        if (x instanceof M m) { f.accept(m); for (Object v : m.values()) eachMap(v, f); }
        else if (x instanceof Node n) { for (Object a : n.a) eachMap(a, f); }
        else if (x instanceof Map<?, ?> m) { for (Object v : m.values()) eachMap(v, f); }
        else if (x instanceof List<?> l) { for (Object a : l) eachMap(a, f); }
    }

    /** every base table a statement reads or writes, including those inside subqueries */
    static List<String> referencedTables(M stmt) {
        Id k = new Id(stmt);
        List<String> cached = TABLES_CACHE.get(k);
        if (cached != null) return cached;
        Set<String> names = new LinkedHashSet<>();
        String op = stmt.s("op");
        if ("insert".equals(op) || "update".equals(op) || "delete".equals(op)) names.add(stmt.s("table"));
        eachMap(stmt, m -> {
            if (m.has("dml")) names.add(m.m("dml").s("table"));
            if (m.containsKey("items")) {
                M from = m.m("from");
                if (from != null && from.has("table")) names.add(from.s("table"));
                for (Object j : m.l("joins")) { M item = ((M) j).m("item"); if (item != null && item.has("table")) names.add(item.s("table")); }
            }
        });
        List<String> out = List.copyOf(names);
        if (TABLES_CACHE.size() > 10000) TABLES_CACHE.clear();
        TABLES_CACHE.put(k, out);
        return out;
    }

    /** schema keys of the tables a statement names; a view contributes its definition and the schemas it reads */
    static Key schemas(Db db, M stmt) {
        M orig = stmt.m("orig");
        List<String> names = referencedTables(orig != null ? orig : stmt);
        Object[] ks = new Object[names.size()];
        for (int i = 0; i < ks.length; i++) {
            String k = Names.lookupRel(db, names.get(i));
            Table t = db.table(k);
            if (t != null && t.partitionOf != null) {
                Table root = Partitions.root(db, t);
                ks[i] = new Key(t.schemaKey, root.schemaKey, root.partitionsKey);
            } else if (t != null) ks[i] = t.schemaKey;
            else {
                View v = db.view(k);
                if (v != null) ks[i] = new Key("view", new Id(v.query), v.columns, schemas(db, v.query));
            }
        }
        return new Key(ks);
    }

    // FROM

    record Scoped(Source source, List<Entry> entries) {}

    static List<Entry> aliasColumns(List<Entry> entries, List<String> columns, String alias, String table) {
        if (columns == null) return entries;
        if (columns.size() > entries.size())
            throw SqlErr.of("42P10", "table \"%s\" has %d columns available but %d columns specified", alias != null ? alias : table, entries.size(), columns.size());
        List<Entry> out = new ArrayList<>();
        for (int i = 0; i < entries.size(); i++) {
            Entry e = entries.get(i);
            if (i < columns.size()) { e = e.copy(); e.name = columns.get(i); }
            out.add(e);
        }
        return out;
    }

    /** plan and scope entries (positions from 0) for one FROM item. a LATERAL item sees left */
    Scoped sourceScope(M item, List<Entry> left) {
        Scoped s = sourceScope1(item, left);
        return new Scoped(s.source, aliasColumns(s.entries, (List<String>) item.get("columns"), item.s("alias"), item.s("table")));
    }

    /** catalog relations come first for information_schema and pg_catalog names */
    Scoped sourceScope1(M item, List<Entry> left) {
        String qn = item.s("table"), alias = item.s("alias");
        String s = Names.schemaOf(qn), t = Names.bare(qn);
        boolean named = qn != null && !item.has("subquery");
        String k = named && !Catalog.catalogSchema(s) && !(s == null && ctes.containsKey(t)) ? Names.lookupRel(db, qn) : null;
        Catalog.Relation rel = null;
        if (named && k == null && (Catalog.catalogSchema(s) || (s == null && !ctes.containsKey(t))))
            rel = Catalog.relation(s, t);
        if (rel != null) {
            Source src = new Source();
            src.kind = "catalog";
            src.relation = rel;
            src.width = rel.names().size();
            List<Entry> es = new ArrayList<>();
            for (int i = 0; i < rel.names().size(); i++) es.add(Entry.of(alias != null ? alias : t, t, rel.names().get(i), rel.types().get(i), i));
            return new Scoped(src, es);
        }
        if (Catalog.catalogSchema(s)) throw SqlErr.of("42P01", "relation \"%s\" does not exist", qn);
        if (k != null) {
            M resolved = new M(item);
            resolved.put("table", k);
            resolved.put("alias", alias != null ? alias : t);
            return sourceScope2(resolved, left);
        }
        return sourceScope2(item, left);
    }

    Scoped sourceScope2(M item, List<Entry> left) {
        String t = item.s("table");
        Cte cte = t == null ? null : ctes.get(t);
        if (cte != null) {
            Source src = new Source();
            if (cte.worktable != null) { src.kind = "worktable"; src.key = cte.worktable; }
            else { src.kind = "cte"; src.cte = cte; }
            src.width = cte.columns.size();
            String source = item.has("alias") ? item.s("alias") : t;
            List<Entry> es = new ArrayList<>();
            for (int i = 0; i < cte.columns.size(); i++) es.add(Entry.of(source, cte.tables.get(i), cte.columns.get(i), cte.types.get(i), i));
            return new Scoped(src, es);
        }
        Table part = t != null && !item.has("subquery") ? db.table(t) : null;
        if (part != null && part.partitionOf != null) {
            // a partition reads like a subquery over its root, named after the partition
            M sub = new M(item);
            sub.put("subquery", Partitions.query(db, part));
            sub.put("alias", item.has("alias") ? item.s("alias") : Names.bare(t));
            sub.put("lateral", false);
            Scoped s = sourceScope1(sub, left);
            List<Entry> es = new ArrayList<>();
            for (Entry e : s.entries) { e = e.copy(); e.table = Names.bare(t); es.add(e); }
            return new Scoped(s.source, es);
        }
        View view = t != null && !item.has("subquery") && db.table(t) == null ? db.view(t) : null;
        if (view != null) {
            // a view reads like a subquery named after it
            M sub = new M(item);
            sub.put("subquery", view.query);
            sub.put("alias", item.has("alias") ? item.s("alias") : Names.bare(t));
            sub.put("lateral", false);
            Scoped s = sourceScope1(sub, left);
            List<Entry> es = new ArrayList<>();
            for (Entry e : aliasColumns(s.entries, view.columns, null, t)) { e = e.copy(); e.table = Names.bare(t); es.add(e); }
            return new Scoped(s.source, es);
        }
        M sub = item.m("subquery");
        if (sub != null) {
            boolean[] flag = {false};
            Plan plan;
            if (item.b("lateral") && left != null) {
                PList<List<Entry>> so = outerScopes;
                PList<boolean[]> sc = correlated;
                outerScopes = PList.cons(left, outerScopes);
                correlated = PList.cons(flag, correlated);
                try { plan = planQuery(sub); } finally { outerScopes = so; correlated = sc; }
            } else plan = planQuery(sub);
            // a LATERAL subquery that reads nothing to its left is an ordinary derived table
            Source src = new Source();
            src.kind = flag[0] ? "lateral" : "subquery";
            src.plan = plan;
            src.width = plan.outs.size();
            List<Entry> es = new ArrayList<>();
            for (int i = 0; i < plan.outs.size(); i++) {
                Out o = plan.outs.get(i);
                es.add(Entry.of(item.s("alias"), o.table, o.label, Ops.unknown(o.type) ? Type.TEXT : o.type, i));
            }
            return new Scoped(src, es);
        }
        Table tbl = findTable(db, t);
        int[] pk = tbl.pk();
        Source src = new Source();
        src.kind = "table";
        src.table = t;
        src.width = tbl.columns.size();
        List<Entry> es = tableScope(tbl, item.has("alias") ? item.s("alias") : t);
        for (Entry e : es) e.pk = pk;
        return new Scoped(src, es);
    }

    static List<Entry> shiftEntries(List<Entry> entries, int offset) {
        List<Entry> out = new ArrayList<>(entries.size());
        for (Entry e : entries) {
            Entry x = e.copy();
            x.idx = e.idx + offset;
            if (e.pk != null) { x.pk = new int[e.pk.length]; for (int i = 0; i < e.pk.length; i++) x.pk[i] = e.pk[i] + offset; }
            out.add(x);
        }
        return out;
    }

    /** row positions an expression reads */
    Set<Integer> astPositions(List<Entry> scope, Object ast) {
        Set<Integer> out = new HashSet<>();
        if (ast instanceof Node n) {
            if (n.is("col") && n.get(1) instanceof String) {
                Entry col = localColumn(scope, n.str(0), n.str(1));
                if (col != null) for (int p : col.positions()) out.add(p);
                return out;
            }
            if (n.is("ref") && n.get(0) instanceof Entry e) { for (int p : e.positions()) out.add(p); return out; }
            for (Object a : n.a) out.addAll(astPositions(scope, a));
        } else if (ast instanceof List<?> l) for (Object a : l) out.addAll(astPositions(scope, a));
        return out;
    }

    /** rewrites direct entry references for a scope whose positions start at offset */
    static Object localize(Object ast, int offset) {
        if (ast instanceof Node n) {
            if (n.is("ref") && n.get(0) instanceof Entry e) {
                Entry x = e.copy();
                x.idx = e.idx - offset;
                return Node.of("ref", x);
            }
            Object[] a = new Object[n.a.length];
            for (int i = 0; i < a.length; i++) a[i] = localize(n.a[i], offset);
            return new Node(n.op, a);
        }
        if (ast instanceof List<?> l) {
            List<Object> out = new ArrayList<>();
            for (Object x : l) out.add(localize(x, offset));
            return out;
        }
        return ast;
    }

    static List<Node> conjuncts(Node e) {
        List<Node> out = new ArrayList<>();
        if (e == null) return out;
        if (e.is("and")) { out.addAll(conjuncts(e.node(0))); out.addAll(conjuncts(e.node(1))); }
        else out.add(e);
        return out;
    }

    static Node andAll(List<Node> cs) {
        if (cs == null || cs.isEmpty()) return null;
        Node acc = cs.get(0);
        for (int i = 1; i < cs.size(); i++) acc = Node.of("and", acc, cs.get(i));
        return acc;
    }

    /** equality conditions between the left and right side, usable as hash join keys */
    Ex[][] hashKeys(List<Entry> scope, int leftWidth, List<Entry> rightLocal, Node on) {
        List<Ex> ls = new ArrayList<>(), rs = new ArrayList<>();
        for (Node c : conjuncts(on)) {
            if (!(c.is("cmp") && "=".equals(c.get(0)))) continue;
            Node l = c.node(1), r = c.node(2);
            if (containsSubquery(l) || containsSubquery(r)) continue;
            Set<Integer> lp = astPositions(scope, l), rp = astPositions(scope, r);
            Node la, ra;
            if (allBelow(lp, leftWidth) && allAtOrAbove(rp, leftWidth)) { la = l; ra = r; }
            else if (allAtOrAbove(lp, leftWidth) && allBelow(rp, leftWidth)) { la = r; ra = l; }
            else continue;
            X lx = compile(scope, la);
            X rx = compile(rightLocal, (Node) localize(ra, leftWidth));
            if (Ops.hashable(lx.type, rx.type)) { ls.add(lx.f); rs.add(rx.f); }
        }
        if (ls.isEmpty()) return null;
        return new Ex[][]{ls.toArray(new Ex[0]), rs.toArray(new Ex[0])};
    }

    static boolean allBelow(Set<Integer> ps, int w) {
        if (ps.isEmpty()) return false;
        for (int p : ps) if (p >= w) return false;
        return true;
    }

    static boolean allAtOrAbove(Set<Integer> ps, int w) {
        if (ps.isEmpty()) return false;
        for (int p : ps) if (p < w) return false;
        return true;
    }

    FromPlan planJoin(FromPlan acc, M j) {
        String kind = j.s("kind");
        M item = j.m("item");
        Scoped sc = sourceScope(item, acc.scope);
        Source source = sc.source.copy();
        if ("lateral".equals(source.kind) && ("right".equals(kind) || "full".equals(kind)))
            throw SqlErr.of("42P10", "invalid reference to FROM-clause entry for table \"%s\"", item.has("alias") ? item.s("alias") : "*subquery*");
        source.offset = acc.width;
        source.local = sc.entries;
        List<Entry> right = shiftEntries(sc.entries, acc.width);
        // unaliased tables conflict only when they are the same relation
        String alias = item.has("alias") ? item.s("alias") : item.s("table") == null ? null : Names.resolveRel(db, item.s("table"));
        if (alias != null && acc.aliases.contains(alias)) throw SqlErr.of("42712", "table name \"%s\" specified more than once", alias);
        List<String> using = (List<String>) j.get("using");
        if (using == null && j.b("natural")) {
            Set<String> rightNames = new HashSet<>();
            for (Entry e : right) rightNames.add(e.name);
            Set<String> names = new LinkedHashSet<>();
            for (Entry e : acc.star) if (rightNames.contains(e.name)) names.add(e.name);
            using = new ArrayList<>(names);
        }
        Node on = j.n("on");
        List<Entry> leftCols = new ArrayList<>(), rightCols = new ArrayList<>(), merged = new ArrayList<>();
        if (using != null && !using.isEmpty()) {
            List<Node> eqs = new ArrayList<>();
            for (String u : using) {
                Entry l = resolveColumn(acc.scope, null, u).entry;
                Entry r = resolveColumn(right, null, u).entry;
                leftCols.add(l);
                rightCols.add(r);
                eqs.add(cmpNode("=", Node.of("ref", l), Node.of("ref", r)));
                Ex lf = l.reader(), rf = r.reader();
                Entry m = new Entry();
                m.name = u;
                m.merged = true;
                m.type = Ops.commonType("JOIN/USING", List.of(l.type, r.type));
                int[] li = l.positions(), ri = r.positions();
                m.idxs = new int[li.length + ri.length];
                System.arraycopy(li, 0, m.idxs, 0, li.length);
                System.arraycopy(ri, 0, m.idxs, li.length, ri.length);
                m.table = "right".equals(kind) ? r.table : "full".equals(kind) ? null : l.table;
                m.pick = "right".equals(kind) ? row -> rf.ev(row, null)
                    : "full".equals(kind) ? row -> { Object v = lf.ev(row, null); return v != null ? v : rf.ev(row, null); }
                    : row -> lf.ev(row, null);
                merged.add(m);
            }
            on = andAll(eqs);
        }
        List<Entry> scope2 = new ArrayList<>(acc.scope);
        scope2.addAll(right);
        scope2.addAll(merged);
        FromPlan out = acc.copy();
        out.scope = scope2;
        if (!merged.isEmpty()) {
            List<Entry> star = new ArrayList<>(merged);
            for (Entry e : acc.star) if (!leftCols.contains(e)) star.add(e);
            for (Entry e : right) if (!rightCols.contains(e)) star.add(e);
            out.star = star;
        } else {
            List<Entry> star = new ArrayList<>(acc.star);
            if (!item.b("hidden")) star.addAll(right);
            out.star = star;
        }
        out.width = acc.width + source.width;
        out.aliases = new HashSet<>(acc.aliases);
        if (alias != null) out.aliases.add(alias);
        out.sources = new ArrayList<>(acc.sources);
        out.sources.add(source);
        Join jn = new Join();
        jn.kind = kind;
        jn.leftWidth = acc.width;
        jn.rightWidth = source.width;
        jn.on = on == null ? null : compile(scope2, on).f;
        jn.onAst = on;
        Ex[][] hk = hashKeys(scope2, acc.width, sc.entries, on);
        if (hk != null) { jn.hashLeft = hk[0]; jn.hashRight = hk[1]; }
        out.joins = new ArrayList<>(acc.joins);
        out.joins.add(jn);
        return out;
    }

    FromPlan planFrom(M from, List<M> joins) {
        FromPlan f = new FromPlan();
        if (from == null) {
            f.scope = List.of(); f.star = List.of(); f.width = 0; f.sources = List.of(); f.joins = List.of(); f.aliases = Set.of();
            return f;
        }
        Scoped sc = sourceScope(from, null);
        String alias = from.has("alias") ? from.s("alias") : from.s("table") == null ? null : Names.resolveRel(db, from.s("table"));
        Source src = sc.source.copy();
        src.offset = 0;
        src.local = sc.entries;
        f.scope = sc.entries;
        f.star = sc.entries;
        f.width = src.width;
        f.aliases = alias != null ? Set.of(alias) : Set.of();
        f.sources = List.of(src);
        f.joins = List.of();
        for (M j : joins) f = planJoin(f, j);
        return f;
    }

    /** whether an outer join can fill each source's columns with nulls */
    static boolean[] nullExtended(List<Join> joins, int sourceCount) {
        boolean[] out = new boolean[sourceCount];
        for (int k = 0; k < sourceCount; k++) {
            boolean n = k > 0 && ("left".equals(joins.get(k - 1).kind) || "full".equals(joins.get(k - 1).kind));
            for (int i = k; i < joins.size() && !n; i++) if ("right".equals(joins.get(i).kind) || "full".equals(joins.get(i).kind)) n = true;
            out[k] = n;
        }
        return out;
    }

    record Moved(FromPlan from, Node where) {}

    /** moves WHERE conjuncts that read a single source into that source's scan */
    Moved pushDown(FromPlan fp, Node where) {
        if (where == null || fp.joins.isEmpty()) return new Moved(fp, where);
        boolean[] nullable = nullExtended(fp.joins, fp.sources.size());
        Map<Integer, List<Node>> parts = new HashMap<>();
        List<Node> rest = new ArrayList<>();
        for (Node c : conjuncts(where)) {
            Set<Integer> ps = astPositions(fp.scope, c);
            Integer owner = null;
            if (!ps.isEmpty() && !containsSubquery(c)) {
                for (int k = 0; k < fp.sources.size() && owner == null; k++) {
                    Source s = fp.sources.get(k);
                    if (nullable[k]) continue;
                    boolean inside = true;
                    for (int p : ps) if (p < s.offset || p >= s.offset + s.width) inside = false;
                    if (inside) owner = k;
                }
            }
            if (owner != null) parts.computeIfAbsent(owner, x -> new ArrayList<>()).add(c);
            else rest.add(c);
        }
        List<Source> sources = new ArrayList<>();
        for (int k = 0; k < fp.sources.size(); k++) {
            Source s = fp.sources.get(k);
            List<Node> cs = parts.get(k);
            if (cs != null) { s = s.copy(); s.pred = compile(s.local, andAll(cs)).f; }
            sources.add(s);
        }
        FromPlan out = fp.copy();
        out.sources = sources;
        return new Moved(out, andAll(rest));
    }

    /** moves WHERE conditions linking the two sides of a cross or inner join into its ON clause */
    Moved absorbWhere(FromPlan fp, Node where) {
        if (where == null || fp.joins.isEmpty()) return new Moved(fp, where);
        boolean[] nullable = nullExtended(fp.joins, fp.sources.size());
        Map<Integer, List<Node>> byJoin = new LinkedHashMap<>();
        List<Node> rest = new ArrayList<>();
        for (Node c : conjuncts(where)) {
            Integer target = null;
            if (!containsSubquery(c)) {
                Set<Integer> ks = new HashSet<>();
                boolean unknownSource = false;
                for (int p : astPositions(fp.scope, c)) {
                    Integer src = null;
                    for (int k = 0; k < fp.sources.size(); k++) {
                        Source s = fp.sources.get(k);
                        if (p >= s.offset && p < s.offset + s.width) { src = k; break; }
                    }
                    if (src == null) unknownSource = true; else ks.add(src);
                }
                boolean anyNullable = false;
                for (int k : ks) if (nullable[k]) anyNullable = true;
                if (ks.size() > 1 && !unknownSource && !anyNullable) {
                    int jx = java.util.Collections.max(ks) - 1;
                    String kind = fp.joins.get(jx).kind;
                    if ("cross".equals(kind) || "inner".equals(kind)) target = jx;
                }
            }
            if (target != null) byJoin.computeIfAbsent(target, x -> new ArrayList<>()).add(c);
            else rest.add(c);
        }
        List<Join> joins = new ArrayList<>();
        for (int j = 0; j < fp.joins.size(); j++) {
            Join jn = fp.joins.get(j);
            List<Node> extra = byJoin.get(j);
            if (extra != null) {
                List<Node> all = new ArrayList<>();
                if (jn.onAst != null) all.add(jn.onAst);
                all.addAll(extra);
                Node onAst = andAll(all);
                jn = jn.copy();
                jn.kind = "inner";
                jn.onAst = onAst;
                jn.on = compile(fp.scope, onAst).f;
                Ex[][] hk = hashKeys(fp.scope, jn.leftWidth, fp.sources.get(j + 1).local, onAst);
                jn.hashLeft = hk == null ? null : hk[0];
                jn.hashRight = hk == null ? null : hk[1];
            }
            joins.add(jn);
        }
        FromPlan out = fp.copy();
        out.joins = joins;
        return new Moved(out, andAll(rest));
    }

    // correlation

    /** what an expression reads: local columns, outer columns of the enclosing query, deep columns further out, or a subquery */
    Set<String> refKinds(List<Entry> scope, Object ast) {
        Set<String> out = new HashSet<>();
        if (ast instanceof Node n) {
            if (subqueryNode(n)) { out.add("subquery"); return out; }
            if (n.is("col") && n.get(1) instanceof String) {
                Resolved col = resolveColumn(scope, n.str(0), n.str(1));
                out.add(!col.outer() ? "local" : col.depth == 0 ? "outer" : "deep");
                return out;
            }
            if (n.is("ref") && n.get(0) instanceof Entry) { out.add("local"); return out; }
            for (Object a : n.a) out.addAll(refKinds(scope, a));
        } else if (ast instanceof List<?> l) for (Object a : l) out.addAll(refKinds(scope, a));
        return out;
    }

    /** splits a correlated WHERE into equality keys against outer values, local conditions and the rest */
    Corr correlation(List<Entry> scope, Node where) {
        if (where == null) return null;
        List<Ex> inner = new ArrayList<>(), outer = new ArrayList<>();
        List<Node> local = new ArrayList<>(), corr = new ArrayList<>();
        Set<String> onlyLocal = Set.of("local"), onlyOuter = Set.of("outer");
        for (Node c : conjuncts(where)) {
            boolean keyed = false;
            if (c.is("cmp") && "=".equals(c.get(0))) {
                Node l = c.node(1), r = c.node(2);
                for (Node[] io : new Node[][]{{l, r}, {r, l}}) {
                    if (refKinds(scope, io[0]).equals(onlyLocal) && refKinds(scope, io[1]).equals(onlyOuter)) {
                        X ix = compile(scope, io[0]), ox = compile(scope, io[1]);
                        if (Ops.hashable(ix.type, ox.type)) { inner.add(ix.f); outer.add(ox.f); keyed = true; break; }
                    }
                }
            }
            if (keyed) continue;
            Set<String> ks = refKinds(scope, c);
            if (onlyLocal.containsAll(ks)) local.add(c); else corr.add(c);
        }
        if (inner.isEmpty()) return null;
        Corr k = new Corr();
        k.inner = inner.toArray(new Ex[0]);
        k.outer = outer.toArray(new Ex[0]);
        k.localWhere = andAll(local);
        Node rest = andAll(corr);
        k.pred = rest == null ? null : compile(scope, rest).f;
        return k;
    }

    // index access

    /** finds a unique index whose columns are all pinned by col = constant in the where clause */
    Access indexAccess(Table table, List<Entry> scope, Node where) {
        if (table == null || where == null) return null;
        Map<Integer, X> eqs = new HashMap<>();
        for (Node c : conjuncts(where)) {
            if (!(c.is("cmp") && "=".equals(c.get(0)))) continue;
            Node l = c.node(1), r = c.node(2);
            for (Node[] co : new Node[][]{{l, r}, {r, l}}) {
                Node col = co[0], other = co[1];
                if (!col.is("col")) continue;
                Entry e = localColumn(scope, col.str(0), col.str(1));
                if (e == null) continue;
                boolean constant = other.is("lit") || other.is("param")
                    || (other.is("col") && localColumn(scope, other.str(0), other.str(1)) == null);
                if (constant) eqs.put(e.idx, compile(scope, other));
            }
        }
        for (int i = 0; i < table.uniques.size(); i++) {
            Unique u = table.uniques.get(i);
            if (!u.fullUnique()) continue;
            boolean usable = true;
            for (int idx : u.idxs) {
                Type t = table.columns.get(idx).type;
                // padded chars and floats don't compare by equality of index keys
                if (!eqs.containsKey(idx) || t == Type.BPCHAR || t == Type.FLOAT4 || t == Type.FLOAT8) usable = false;
            }
            if (!usable) continue;
            Access a = new Access();
            a.unique = i;
            a.lookups = new X[u.idxs.length];
            a.types = new Type[u.idxs.length];
            for (int k = 0; k < u.idxs.length; k++) { a.lookups[k] = eqs.get(u.idxs[k]); a.types[k] = table.columns.get(u.idxs[k]).type; }
            return a;
        }
        return null;
    }

    // select

    SelectPlan planSelect(M q) {
        List<M> items = q.l("items");
        M from = q.m("from");
        List<M> joins = q.l("joins");
        Node where = q.n("where");
        List<Node> groupBy = q.l("group-by");
        Node having = q.n("having");
        boolean distinct = q.b("distinct");
        List<Node> distinctOn = (List<Node>) q.get("distinct-on");
        List<M> orderBy = q.l("order-by");
        M windows = q.m("windows");
        M lock = q.m("lock");

        FromPlan fp = planFrom(from, joins);
        List<Entry> scope = fp.scope;
        if (lock != null) {
            String clause = "FOR " + lock.s("mode").replace("-", " ").toUpperCase();
            if (!groupBy.isEmpty()) throw SqlErr.of("0A000", "%s is not allowed with GROUP BY clause", clause);
            if (distinct || distinctOn != null) throw SqlErr.of("0A000", "%s is not allowed with DISTINCT clause", clause);
            for (M it : items) if (containsAggregate(it.get("expr"))) throw SqlErr.of("0A000", "%s is not allowed with aggregate functions", clause);
            for (M it : items) if (containsWindow(it.get("expr"))) throw SqlErr.of("0A000", "%s is not allowed with window functions", clause);
        }
        if (containsWindow(where)) throw SqlErr.of("42P20", "window functions are not allowed in WHERE");
        if (containsWindow(groupBy)) throw SqlErr.of("42P20", "window functions are not allowed in GROUP BY");
        if (containsWindow(having)) throw SqlErr.of("42P20", "window functions are not allowed in HAVING");
        // compiling the whole clause first reports errors the way postgres would
        if (where != null) compile(scope, where);
        Corr corr = outerScopes != null ? correlation(scope, where) : null;
        if (corr != null) where = corr.localWhere;
        Moved m1 = absorbWhere(fp, where);
        Moved m2 = pushDown(m1.from(), m1.where());
        fp = m2.from();
        Node remainingWhere = m2.where();
        String singleTable = fp.sources.size() == 1 && "table".equals(fp.sources.get(0).kind) ? fp.sources.get(0).table : null;
        if (containsAggregate(where)) throw SqlErr.of("42803", "aggregate functions are not allowed in WHERE");
        List<Item> expanded = expandItems(scope, fp.star, items);
        List<Node> groupExprs = resolveGroupBy(scope, expanded, groupBy);
        if (containsAggregate(groupExprs)) throw SqlErr.of("42803", "aggregate functions are not allowed in GROUP BY");
        boolean grouped = !groupExprs.isEmpty() || having != null;
        for (Item it : expanded) if (containsAggregate(it.expr)) grouped = true;
        for (M o : orderBy) if (containsAggregate(o.get("expr"))) grouped = true;

        List<Node> aggs = new ArrayList<>();
        Function<Node, Node> lift = grouped ? x -> extractAggregates(x, aggs) : x -> x;
        for (Item it : expanded) it.expr = lift.apply(it.expr);
        having = having == null ? null : lift.apply(having);
        List<M> orders = new ArrayList<>();
        for (M o : orderBy) orders.add(o.with("expr", lift.apply(o.n("expr"))));
        List<Node> dOn = null;
        if (distinctOn != null) { dOn = new ArrayList<>(); for (Node d : distinctOn) dOn.add(lift.apply(d)); }
        List<M> wins = new ArrayList<>();
        for (Item it : expanded) it.expr = extractWindows(it.expr, wins);
        List<M> orders2 = new ArrayList<>();
        for (M o : orders) orders2.add(o.with("expr", extractWindows(o.n("expr"), wins)));
        orders = orders2;
        List<Agg> aggXs = new ArrayList<>();
        for (Node a : aggs) aggXs.add(compileAggregate(scope, a));
        Consumer<Object> check = grouped ? groupingChecker(scope, groupExprs) : x -> {};
        if (grouped) {
            for (Item it : expanded) check.accept(it.expr);
            if (having != null) check.accept(having);
        }
        if (distinct && distinctOn == null) {
            Set<Object> itemAsts = new HashSet<>();
            for (Item it : expanded) itemAsts.add(normalizeAst(scope, it.expr));
            for (M o : orders) {
                Node expr = o.n("expr");
                if (!(ordinal(expr) != null || outputAlias(scope, expanded, expr) != null || itemAsts.contains(normalizeAst(scope, expr))))
                    throw SqlErr.of("42P10", "for SELECT DISTINCT, ORDER BY expressions must appear in select list");
            }
        }
        int width = fp.width;
        Map<Integer, Slot> savedAggs = aggSlots, savedWins = winSlots;
        try {
            Map<Integer, Slot> as = new HashMap<>();
            for (int i = 0; i < aggXs.size(); i++) as.put(i, new Slot(width + i, aggXs.get(i).type));
            aggSlots = as;
            List<WindowFn> winXs = new ArrayList<>();
            for (M w : wins) winXs.add(compileWindow(scope, windows, w));
            int winBase = grouped ? width + aggXs.size() : width;
            Map<Integer, Slot> ws = new HashMap<>();
            for (int i = 0; i < winXs.size(); i++) ws.put(i, new Slot(winBase + i, winXs.get(i).type));
            winSlots = ws;
            List<Out> outs = compileOutputs(scope, expanded);
            SelectPlan p = new SelectPlan();
            p.outs = outs;
            p.windows = winXs;
            p.from = fp;
            p.singleTable = joins.isEmpty() ? singleTable : null;
            p.access = joins.isEmpty() && singleTable != null ? indexAccess(findTable(db, singleTable), scope, where) : null;
            p.pred = remainingWhere == null ? null : compile(scope, remainingWhere).f;
            p.corr = corr;
            p.grouped = grouped;
            p.groupXs = new X[groupExprs.size()];
            for (int i = 0; i < groupExprs.size(); i++) p.groupXs[i] = compile(scope, groupExprs.get(i));
            p.aggs = aggXs.toArray(new Agg[0]);
            p.width = width;
            p.having = having == null ? null : compile(scope, having).f;
            p.orderKeys = new OrderKey[orders.size()];
            for (int i = 0; i < orders.size(); i++) p.orderKeys[i] = orderKey(scope, expanded, outs, orders.get(i), check);
            p.distinct = distinct && distinctOn == null;
            if (dOn != null) {
                p.distinctOn = new Ex[dOn.size()];
                for (int i = 0; i < dOn.size(); i++) p.distinctOn[i] = orderKey(scope, expanded, outs, M.of("expr", dOn.get(i), "asc", true), check).f;
            }
            p.limit = q.has("limit") ? new Planner(db, paramTypes).compile(List.of(), q.n("limit")) : null;
            p.offset = q.has("offset") ? new Planner(db, paramTypes).compile(List.of(), q.n("offset")) : null;
            return p;
        } finally {
            aggSlots = savedAggs;
            winSlots = savedWins;
        }
    }

    // windows

    Bound bound(M b) {
        if (b == null) return null;
        return new Bound(b.s("kind"), b.has("offset") ? new Planner(db, paramTypes).compile(List.of(), b.n("offset")) : null);
    }

    /** plans one window function call against the query's scope */
    WindowFn compileWindow(List<Entry> scope, M named, M w) {
        String fname = w.s("fn");
        Object args = w.get("args");
        String windowName = w.s("window-name");
        M spec = w.m("spec");
        if (windowName != null) {
            M base = named == null ? null : named.m(windowName);
            if (base == null) throw SqlErr.of("42704", "window \"%s\" does not exist", windowName);
            M merged = new M(base);
            for (Map.Entry<String, Object> e : spec.entrySet()) {
                Object v = e.getValue();
                boolean empty = v == null || (v instanceof Collection<?> c && c.isEmpty()) || (v instanceof Map<?, ?> m && m.isEmpty());
                if (!empty || !merged.containsKey(e.getKey())) merged.put(e.getKey(), v);
            }
            spec = merged;
        }
        List<M> order = spec.l("order");
        List<Node> partition = spec.l("partition");
        OrderKey[] orderKeys = new OrderKey[order.size()];
        for (int i = 0; i < orderKeys.length; i++) orderKeys[i] = compileOrderKey(scope, order.get(i));
        OrderKey[] partitionKeys = new OrderKey[partition.size()];
        for (int i = 0; i < partitionKeys.length; i++) partitionKeys[i] = compileOrderKey(scope, M.of("expr", partition.get(i), "asc", true));
        M fr = spec.m("frame");
        Frame frame;
        if (fr != null) frame = new Frame(fr.s("mode"), bound(fr.m("start")), bound(fr.m("end")));
        else if (!order.isEmpty()) frame = new Frame("range", new Bound("unbounded-preceding", null), new Bound("current", null));
        else frame = new Frame("rows", new Bound("unbounded-preceding", null), new Bound("unbounded-following", null));
        if (frame.mode.equals("range") && order.size() != 1
            && (Set.of("preceding", "following").contains(frame.start.kind) || Set.of("preceding", "following").contains(frame.end.kind)))
            throw SqlErr.of("42P20", "RANGE with offset PRECEDING/FOLLOWING requires exactly one ORDER BY column");
        List<X> argXs = new ArrayList<>();
        if (args instanceof List<?> l) for (Object a : l) argXs.add(compile(scope, (Node) a));
        WindowFn wf = new WindowFn();
        wf.kind = fname;
        wf.partitionKeys = partitionKeys;
        wf.orderKeys = orderKeys;
        wf.frame = frame;
        wf.argFs = Functions.fns(argXs);
        if (AGGREGATES.contains(fname)) {
            if (w.b("distinct")) throw SqlErr.of("0A000", "DISTINCT is not implemented for window functions");
            if (!w.l("order-by").isEmpty()) throw SqlErr.of("0A000", "aggregate ORDER BY is not implemented for window functions");
            wf.agg = compileAggregate(scope, Node.of("fn", fname, args, null, null, w.get("filter")));
            wf.type = wf.agg.type;
            return wf;
        }
        if (WINDOW_ONLY.contains(fname)) {
            if (w.has("filter")) throw SqlErr.of("0A000", "FILTER is not implemented for non-aggregate window functions");
            int n = argXs.size();
            Runnable bad = () -> { throw SqlErr.of("42883", "function %s does not exist", fname); };
            switch (fname) {
                case "row_number": case "rank": case "dense_rank":
                    if (n > 0) bad.run();
                    wf.type = Type.INT8;
                    return wf;
                case "percent_rank": case "cume_dist":
                    if (n > 0) bad.run();
                    wf.type = Type.FLOAT8;
                    return wf;
                case "ntile":
                    if (n != 1) bad.run();
                    wf.type = Type.INT4;
                    return wf;
                case "lag": case "lead": {
                    if (n < 1 || n > 3) bad.run();
                    Type t = n == 3 ? Ops.commonType("lag", List.of(argXs.get(0).type, argXs.get(2).type)) : argXs.get(0).type;
                    wf.type = t == Type.UNKNOWN ? Type.TEXT : t;
                    if (n == 3) {
                        X a = argXs.get(0), d = argXs.get(2);
                        wf.argFs = new Ex[]{(r, c) -> Ops.conform(a.f.ev(r, c), a.type, t), argXs.get(1).f, (r, c) -> Ops.conform(d.f.ev(r, c), d.type, t)};
                    }
                    return wf;
                }
                case "first_value": case "last_value":
                    if (n != 1) bad.run();
                    wf.type = argXs.get(0).type;
                    return wf;
                default: // nth_value
                    if (n != 2) bad.run();
                    wf.type = argXs.get(0).type;
                    return wf;
            }
        }
        throw SqlErr.of("42809", "OVER specified, but %s is not a window function nor an aggregate function", fname);
    }

    // WITH

    static List<Type> queryTypes(Plan plan) {
        List<Type> ts = new ArrayList<>();
        for (Out o : plan.outs) ts.add(o.type == Type.UNKNOWN ? Type.TEXT : o.type);
        return ts;
    }

    /** whether a query reads a FROM item called n anywhere */
    static boolean referencesName(Object q, String n) {
        boolean[] found = {false};
        eachMap(q, m -> {
            if (m.containsKey("items")) {
                M from = m.m("from");
                if (from != null && n.equals(from.s("table"))) found[0] = true;
                for (Object j : m.l("joins")) { M item = ((M) j).m("item"); if (item != null && n.equals(item.s("table"))) found[0] = true; }
            }
        });
        return found[0];
    }

    Cte planCte(M item) {
        String name = item.s("name");
        List<String> columns = (List<String>) item.get("columns");
        M query = item.m("query");
        boolean[] flag = {false};
        Function<Plan, List<String>> named = plan -> {
            List<String> labels = new ArrayList<>();
            for (Out o : plan.outs) labels.add(o.label);
            int nc = columns == null ? 0 : columns.size();
            if (nc > labels.size())
                throw SqlErr.of("42P10", "WITH query \"%s\" has %d columns available but %d columns specified", name, labels.size(), nc);
            List<String> out = new ArrayList<>();
            if (columns != null) out.addAll(columns);
            out.addAll(labels.subList(nc, labels.size()));
            return out;
        };
        // a WITH query sees the same outer queries as the query it belongs to
        Function<M, Plan> planIn = q -> {
            PList<boolean[]> sc = correlated;
            correlated = PList.cons(flag, correlated == null ? null : correlated.tail);
            try { return planQuery(q); } finally { correlated = sc; }
        };
        boolean selfRef = item.b("recursive") && query.has("set-op") && referencesName(query.get("right"), name);
        Cte cte = new Cte();
        if (selfRef) {
            if (!"union".equals(query.s("set-op")))
                throw SqlErr.of("42P19", "recursive query \"%s\" does not have the form non-recursive-term UNION [ALL] recursive-term", name);
            Plan base = planIn.apply(query.m("left"));
            Object k = new Object();
            // postgres reports no source table for recursive query columns
            Cte shape = new Cte();
            shape.columns = named.apply(base);
            shape.types = queryTypes(base);
            shape.tables = new ArrayList<>(java.util.Collections.nCopies(base.outs.size(), null));
            shape.worktable = k;
            Map<String, Cte> saved = ctes;
            Map<String, Cte> with = new HashMap<>(ctes);
            with.put(name, shape);
            ctes = with;
            Plan step;
            try { step = planIn.apply(query.m("right")); } finally { ctes = saved; }
            if (base.outs.size() != step.outs.size()) throw SqlErr.of("42601", "each UNION query must have the same number of columns");
            cte.columns = shape.columns;
            cte.types = shape.types;
            cte.tables = shape.tables;
            cte.base = base;
            cte.step = step;
            cte.all = query.b("all");
            cte.recursiveKey = k;
        } else {
            Plan plan = planIn.apply(query);
            cte.plan = plan;
            cte.columns = named.apply(plan);
            cte.types = queryTypes(plan);
            List<String> tables = new ArrayList<>();
            for (Out o : plan.outs) tables.add(o.table);
            cte.tables = tables;
        }
        if (flag[0] && correlated != null) correlated.head[0] = true;
        cte.correlated = flag[0];
        return cte;
    }

    interface Build<T> { T get(); }

    /** runs f with the WITH queries of q visible by name */
    <T> T withCtes(M q, Build<T> f) {
        List<M> items = q.l("with");
        if (items.isEmpty()) return f.get();
        Map<String, Cte> saved = ctes;
        try {
            for (M item : items) {
                Map<String, Cte> m = new HashMap<>(ctes);
                m.put(item.s("name"), item.has("dml") ? Engine.dmlCte(item.s("name")) : planCte(item));
                ctes = m;
            }
            return f.get();
        } finally {
            ctes = saved;
        }
    }

    // set operations and VALUES

    /** ORDER BY of a set operation names output columns, by name or position */
    OrderKey setOrderKey(List<Out> outs, M o) {
        Node expr = o.n("expr");
        Long n = ordinal(expr);
        int idx;
        if (n != null) {
            if (n < 1 || n > outs.size()) throw SqlErr.of("42P10", "ORDER BY position %d is not in select list", n);
            idx = (int) (n - 1);
        } else if (expr.is("col") && expr.get(0) == null) {
            idx = -1;
            for (int i = 0; i < outs.size(); i++) if (expr.str(1).equals(outs.get(i).label)) { idx = i; break; }
            if (idx < 0) throw SqlErr.of("42703", "column \"%s\" does not exist", expr.str(1));
        } else if (expr.is("col")) throw SqlErr.of("42P01", "missing FROM-clause entry for table \"%s\"", expr.str(0));
        else throw SqlErr.of("0A000", "invalid UNION/INTERSECT/EXCEPT ORDER BY clause");
        int i = idx;
        boolean asc = o.b("asc");
        String nulls = o.s("nulls");
        Type t = outs.get(i).type;
        return new OrderKey((r, c) -> r[i], Ops.comparatorFor(t, db), asc, nulls != null ? nulls.equals("first") : !asc, t);
    }

    SetPlan planSet(M q) {
        Plan lp = planQuery(q.m("left")), rp = planQuery(q.m("right"));
        String what = q.s("set-op").toUpperCase();
        if (lp.outs.size() != rp.outs.size()) throw SqlErr.of("42601", "each %s query must have the same number of columns", what);
        List<Out> outs = new ArrayList<>();
        for (int i = 0; i < lp.outs.size(); i++) {
            Type t = Ops.commonType(what, List.of(lp.outs.get(i).type, rp.outs.get(i).type));
            outs.add(new Out(lp.outs.get(i).label, null, t, null));
        }
        SetPlan p = new SetPlan();
        p.setOp = q.s("set-op");
        p.all = q.b("all");
        p.left = lp;
        p.right = rp;
        p.outs = outs;
        List<M> orderBy = q.l("order-by");
        p.orderKeys = new OrderKey[orderBy.size()];
        for (int i = 0; i < orderBy.size(); i++) p.orderKeys[i] = setOrderKey(outs, orderBy.get(i));
        p.limit = q.has("limit") ? new Planner(db, paramTypes).compile(List.of(), q.n("limit")) : null;
        p.offset = q.has("offset") ? new Planner(db, paramTypes).compile(List.of(), q.n("offset")) : null;
        return p;
    }

    ValuesPlan planValues(M q) {
        List<List<Node>> values = (List<List<Node>>) q.get("values");
        int width = values.get(0).size();
        for (List<Node> r : values) if (r.size() != width) throw SqlErr.of("42601", "VALUES lists must all be the same length");
        List<List<X>> compiled = new ArrayList<>();
        for (List<Node> r : values) {
            List<X> xs = new ArrayList<>();
            for (Node n : r) xs.add(compile(List.of(), n));
            compiled.add(xs);
        }
        ValuesPlan p = new ValuesPlan();
        p.values = new Ex[compiled.size()][];
        p.rowTypes = new Type[compiled.size()][];
        for (int i = 0; i < compiled.size(); i++) {
            p.values[i] = Functions.fns(compiled.get(i));
            p.rowTypes[i] = types(compiled.get(i)).toArray(new Type[0]);
        }
        List<Out> outs = new ArrayList<>();
        for (int i = 0; i < width; i++) {
            List<Type> col = new ArrayList<>();
            for (List<X> r : compiled) col.add(r.get(i).type);
            outs.add(new Out("column" + (i + 1), null, Ops.commonType("VALUES", col), null));
        }
        p.outs = outs;
        return p;
    }

    Plan planQuery(M q) {
        return withCtes(q, () -> {
            if (q.has("srf")) return planSrf(q.m("srf"));
            if (q.has("set-op")) return planSet(q);
            if (q.has("values")) return planValues(q);
            return planSelect(liftSrfs(q));
        });
    }

    /** unnest over one or more arrays, zipped to the longest. outer columns resolve
     *  through the enclosing LATERAL scope */
    SrfPlan planSrf(M srf) {
        List<Node> args = srf.l("args");
        SrfPlan p = new SrfPlan();
        p.fs = new Ex[args.size()];
        p.ordinality = srf.b("ordinality");
        List<Out> outs = new ArrayList<>();
        for (int i = 0; i < args.size(); i++) {
            X x = compile(List.of(), args.get(i));
            if (x.type.elem == null && !x.type.isUnknown())
                throw SqlErr.of("42883", "function unnest(%s) does not exist", x.type.pgName);
            p.fs[i] = x.f;
            outs.add(new Out("unnest", null, x.type.elem != null ? x.type.elem : Type.DYNAMIC, null));
        }
        if (p.ordinality) outs.add(new Out("ordinality", null, Type.INT8, null));
        p.outs = outs;
        return p;
    }

    static boolean srfCall(Object ast) {
        return ast instanceof Node n && n.is("fn") && "unnest".equals(n.get(0));
    }

    private static Object liftSrf(Object ast, List<Node> calls) {
        if (srfCall(ast)) {
            List<?> args = (List<?>) ((Node) ast).get(1);
            if (args.size() != 1)
                throw SqlErr.of("42883", "function unnest(%s) does not exist", String.join(", ", java.util.Collections.nCopies(args.size(), "anyarray")));
            calls.add((Node) args.get(0));
            return Node.of("col", "__srf", "srf_" + (calls.size() - 1));
        }
        if (ast instanceof Node n) {
            Object[] b = null;
            for (int i = 0; i < n.a.length; i++) {
                Object x = liftSrf(n.a[i], calls);
                if (x != n.a[i]) { if (b == null) b = n.a.clone(); b[i] = x; }
            }
            return b == null ? n : new Node(n.op, b);
        }
        if (ast instanceof List<?> l) {
            List<Object> out = null;
            for (int i = 0; i < l.size(); i++) {
                Object x = liftSrf(l.get(i), calls);
                if (x != l.get(i)) { if (out == null) out = new ArrayList<>(l); out.set(i, x); }
            }
            return out == null ? l : out;
        }
        return ast;
    }

    private static String srfLabel(Object ast) {
        Object a = ast;
        while (true) {
            if (srfCall(a)) return "unnest";
            if (a instanceof Node n && n.is("cast")) { a = n.get(0); continue; }
            return null;
        }
    }

    /** a select list calling unnest reads like a LATERAL join to the zipped arrays,
     *  so each source row repeats once per element */
    static M liftSrfs(M q) {
        List<Node> calls = new ArrayList<>();
        List<M> items = new ArrayList<>();
        for (M item : q.<M>l("items")) {
            if ("expr".equals(item.s("kind"))) {
                Object expr = item.get("expr");
                Object lifted = liftSrf(expr, calls);
                if (lifted != expr) {
                    M copy = new M(item);
                    copy.put("expr", lifted);
                    if (!item.has("alias")) copy.set("alias", srfLabel(expr));
                    item = copy;
                }
            }
            items.add(item);
        }
        if (calls.isEmpty()) return q;
        boolean aggregated = q.has("having") || !q.l("group-by").isEmpty();
        for (M item : items) if (containsAggregate(item.get("expr")) || containsWindow(item.get("expr"))) aggregated = true;
        if (aggregated) throw SqlErr.unsupported("set returning functions with aggregates or window functions");
        List<String> cols = new ArrayList<>();
        for (int i = 0; i < calls.size(); i++) cols.add("srf_" + i);
        // hidden keeps the lifted columns out of *
        M srfItem = M.of("alias", "__srf", "columns", cols, "lateral", true, "hidden", true,
            "subquery", M.of("srf", M.of("args", calls, "ordinality", false)));
        M out = new M(q);
        out.put("items", items);
        if (q.has("from")) {
            List<M> joins = new ArrayList<>(q.<M>l("joins"));
            joins.add(M.of("kind", "cross", "item", srfItem));
            out.put("joins", joins);
        } else out.put("from", srfItem);
        return out;
    }

    // insert, update, delete

    /** pgjdbc appends RETURNING * (or the requested columns) when generated keys are asked for */
    static List<M> returnKeysItems(Object returnKeys) {
        if (Boolean.TRUE.equals(returnKeys)) return List.of(M.of("kind", "all"));
        if (returnKeys instanceof List<?> l && !l.isEmpty()) {
            List<M> out = new ArrayList<>();
            for (Object n : l) out.add(M.of("kind", "expr", "expr", Node.of("col", null, n)));
            return out;
        }
        return null;
    }

    static void checkDuplicates(List<String> names, String fmt) {
        Set<String> seen = new HashSet<>();
        for (String n : names) if (!seen.add(n)) throw SqlErr.of(fmt.startsWith("column") ? "42701" : "42601", fmt, n);
    }

    /** positions of the unique constraints ON CONFLICT checks */
    static int[] arbiters(Table t, M onConflict) {
        M target = onConflict.m("target");
        List<Integer> hits = new ArrayList<>();
        if (target == null) {
            for (int i = 0; i < t.uniques.size(); i++) hits.add(i);
        } else if (target.has("constraint")) {
            for (int i = 0; i < t.uniques.size(); i++) if (target.s("constraint").equals(t.uniques.get(i).name)) hits.add(i);
            if (hits.isEmpty()) throw SqlErr.of("42704", "constraint \"%s\" for table \"%s\" does not exist", target.s("constraint"), t.name);
        } else {
            List<String> cols = target.l("columns");
            for (String c : cols) if (t.col(c) == null) throw SqlErr.of("42703", "column \"%s\" does not exist", c);
            // a WHERE in the target infers partial unique indexes on the same columns
            for (int i = 0; i < t.uniques.size(); i++) {
                Unique u = t.uniques.get(i);
                if (u.idxs != null && (u.pred == null || target.has("where")) && new HashSet<>(cols).equals(new HashSet<>(u.columns))) hits.add(i);
            }
            if (hits.isEmpty()) throw SqlErr.of("42P10", "there is no unique or exclusion constraint matching the ON CONFLICT specification");
        }
        int[] out = new int[hits.size()];
        for (int i = 0; i < out.length; i++) out[i] = hits.get(i);
        return out;
    }

    ConflictPlan planConflict(Table t, String source, M onConflict) {
        if (onConflict == null) return null;
        // DO UPDATE expressions see the existing row followed by the proposed row as excluded
        List<Entry> scope = new ArrayList<>(tableScope(t, source));
        scope.addAll(shiftEntries(tableScope(t, "excluded"), t.columns.size()));
        List<List<Object>> sets = onConflict.l("sets");
        List<String> names = new ArrayList<>();
        for (List<Object> s : sets) names.add((String) s.get(0));
        checkDuplicates(names, "multiple assignments to same column \"%s\"");
        ConflictPlan p = new ConflictPlan();
        p.arbiters = arbiters(t, onConflict);
        p.action = onConflict.s("action");
        p.assignments = new ArrayList<>();
        for (List<Object> s : sets) {
            String colName = (String) s.get(0);
            Node e = (Node) s.get(1);
            Integer idx = t.col(colName);
            if (idx == null) throw SqlErr.of("42703", "column \"%s\" of relation \"%s\" does not exist", colName, t.name);
            if (e.is("default")) p.assignments.add(new Object[]{idx, DEFAULT});
            else {
                if (t.columns.get(idx).writesDefaultOnly()) throw SqlErr.of("428C9", "column \"%s\" can only be updated to DEFAULT", colName);
                p.assignments.add(new Object[]{idx, compile(scope, e)});
            }
        }
        p.pred = onConflict.has("where") ? compile(scope, onConflict.n("where")).f : null;
        return p;
    }

    X[] defaults(Table t) {
        X[] out = new X[t.columns.size()];
        for (int i = 0; i < out.length; i++) {
            Node d = t.columns.get(i).dflt;
            out[i] = d == null ? null : new Planner(db, paramTypes).compile(List.of(), d);
        }
        return out;
    }

    InsertPlan planInsert(Table t, M stmt, Object returnKeys) {
        List<String> columns = (List<String>) stmt.get("columns");
        if (columns != null) checkDuplicates(columns, "column \"%s\" specified more than once");
        List<Column> cols = t.columns;
        int[] targets;
        if (columns != null) {
            targets = new int[columns.size()];
            for (int i = 0; i < targets.length; i++) {
                Integer idx = t.col(columns.get(i));
                if (idx == null) throw SqlErr.of("42703", "column \"%s\" of relation \"%s\" does not exist", columns.get(i), stmt.s("table"));
                targets[i] = idx;
            }
        } else {
            targets = new int[cols.size()];
            for (int i = 0; i < targets.length; i++) targets[i] = i;
        }
        List<M> items = stmt.has("returning") ? stmt.l("returning") : returnKeysItems(returnKeys);
        InsertPlan p = new InsertPlan();
        p.select = stmt.has("select") ? planQuery(stmt.m("select")) : null;
        List<List<Object>> rows = new ArrayList<>();
        if (p.select != null) {
            // INSERT ... SELECT reads each output column as a typed slot of the selected row
            List<Object> slots = new ArrayList<>();
            for (int i = 0; i < p.select.outs.size(); i++) slots.add(Node.of("slot", i, p.select.outs.get(i).type));
            rows.add(slots);
        } else for (Object r : stmt.l("rows")) rows.add((List<Object>) r);
        p.rows = new ArrayList<>();
        Planner bare = new Planner(db, paramTypes);
        // VALUES expressions can read the statement's WITH queries
        bare.ctes = ctes;
        for (List<Object> exprs : rows) {
            if (exprs.size() > targets.length) throw SqlErr.of("42601", "INSERT has more expressions than target columns");
            if (columns != null && exprs.size() < targets.length) throw SqlErr.of("42601", "INSERT has more target columns than expressions");
            Map<Integer, Node> provided = new HashMap<>();
            for (int i = 0; i < exprs.size(); i++) provided.put(targets[i], (Node) exprs.get(i));
            Object[] planned = new Object[cols.size()];
            for (int idx = 0; idx < cols.size(); idx++) {
                Node e = provided.get(idx);
                Column col = cols.get(idx);
                if (e == null || e.is("default")) planned[idx] = DEFAULT;
                else {
                    if (col.writesDefaultOnly()) throw SqlErr.of("428C9", "cannot insert a non-DEFAULT value into column \"%s\"", col.name);
                    if (e.is("slot")) {
                        int i = (Integer) e.get(0);
                        planned[idx] = new X((r, c) -> r[i], (Type) e.get(1));
                    } else planned[idx] = bare.compile(List.of(), e);
                }
            }
            p.rows.add(planned);
        }
        p.defaults = defaults(t);
        String source = stmt.has("alias") ? stmt.s("alias") : Names.bare(stmt.s("table"));
        p.conflict = planConflict(t, source, stmt.m("on-conflict"));
        p.outs = items == null ? null : outputColumns(targetScope(t, stmt, source), items);
        planPartitionCheck(t, stmt, c -> p.partitionCheck = c);
        p.partitionName = stmt.s("partition-name");
        return p;
    }

    /** how UPDATE and DELETE find their rows: an index or scan of the table, or a join whose first source is the table */
    TargetPlan planTarget(Table t, M stmt) {
        String source = stmt.has("alias") ? stmt.s("alias") : Names.bare(stmt.s("table"));
        Node where = stmt.n("where");
        List<M> joins = stmt.l("joins");
        TargetPlan p = new TargetPlan();
        if (joins.isEmpty()) {
            List<Entry> scope = targetScope(t, stmt, source);
            p.scope = scope;
            p.star = scope;
            p.pred = where == null ? null : compile(scope, where).f;
            p.access = indexAccess(t, scope, where);
            return p;
        }
        int width = t.columns.size();
        int[] pk = t.pk();
        List<Entry> entries = targetScope(t, stmt, source);
        for (Entry e : entries) e.pk = pk;
        FromPlan fp = new FromPlan();
        fp.scope = entries;
        fp.star = entries;
        fp.width = width + 1;
        fp.aliases = Set.of(source);
        fp.joins = List.of();
        Source tagged = new Source();
        tagged.kind = "tagged";
        tagged.table = stmt.s("table");
        tagged.width = width + 1;
        tagged.offset = 0;
        tagged.local = entries;
        fp.sources = List.of(tagged);
        for (M j : joins) fp = planJoin(fp, j);
        List<Entry> scope = fp.scope;
        if (where != null) compile(scope, where);
        Moved m1 = absorbWhere(fp, where);
        Moved m2 = pushDown(m1.from(), m1.where());
        p.scope = scope;
        p.star = m2.from().star;
        p.from = m2.from();
        p.width = width;
        p.pred = m2.where() == null ? null : compile(scope, m2.where()).f;
        return p;
    }

    UpdatePlan planUpdate(Table t, M stmt, Object returnKeys) {
        List<List<Object>> sets = stmt.l("sets");
        List<String> names = new ArrayList<>();
        for (List<Object> s : sets) names.add((String) s.get(0));
        checkDuplicates(names, "multiple assignments to same column \"%s\"");
        UpdatePlan p = new UpdatePlan();
        p.target = planTarget(t, stmt);
        List<Entry> scope = p.target.scope;
        p.assignments = new ArrayList<>();
        for (List<Object> s : sets) {
            String colName = (String) s.get(0);
            Node e = (Node) s.get(1);
            Integer idx = t.col(colName);
            if (idx == null) throw SqlErr.of("42703", "column \"%s\" of relation \"%s\" does not exist", colName, stmt.s("table"));
            Column col = t.columns.get(idx);
            if (e.is("default")) p.assignments.add(new Object[]{idx, DEFAULT});
            else if (col.writesDefaultOnly()) throw SqlErr.of("428C9", "column \"%s\" can only be updated to DEFAULT", colName);
            else p.assignments.add(new Object[]{idx, compile(scope, e)});
        }
        p.defaults = defaults(t);
        List<M> items = stmt.has("returning") ? stmt.l("returning") : returnKeysItems(returnKeys);
        p.outs = items == null ? null : compileOutputs(scope, expandItems(scope, p.target.star, items));
        planPartitionCheck(t, stmt, c -> p.partitionCheck = c);
        p.partitionName = stmt.s("partition-name");
        return p;
    }

    /** the target table's columns. a statement written against a partition names the partition as their table */
    static List<Entry> targetScope(Table t, M stmt, String source) {
        if (!stmt.has("partition-name")) return tableScope(t, source);
        Table named = t.copy();
        named.name = stmt.s("partition-name");
        return tableScope(named, source);
    }

    /** a statement written against a partition checks each new row against the partition's bound */
    void planPartitionCheck(Table t, M stmt, java.util.function.Consumer<Ex> set) {
        if (stmt.has("partition-check")) set.accept(compile(tableScope(t, t.name), stmt.n("partition-check")).f);
    }

    DeletePlan planDelete(Table t, M stmt, Object returnKeys) {
        DeletePlan p = new DeletePlan();
        p.target = planTarget(t, stmt);
        List<M> items = stmt.has("returning") ? stmt.l("returning") : returnKeysItems(returnKeys);
        p.outs = items == null ? null : compileOutputs(p.target.scope, expandItems(p.target.scope, p.target.star, items));
        return p;
    }
}
