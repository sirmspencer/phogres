package io.github.sirmspencer.phogres;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * infers parameter types from a parsed statement the way postgres does at prepare
 * time, for ParameterMetaData. a parameter takes the type of the column or
 * expression it is assigned to or compared with; anything else is text
 */
final class Params {
    private Params() {}

    record Source(String name, Map<String, Type> columns) {}

    private static final Set<String> STATEMENTS = Set.of("select", "insert", "update", "delete");
    private static final Set<String> PEER_FNS = Set.of("coalesce", "nullif", "greatest", "least");

    private final Map<Integer, Type> found = new HashMap<>();
    private Db db;

    static List<Type> paramTypes(Db db, M stmt) {
        Params p = new Params();
        p.db = db;
        p.walk(List.of(), stmt);
        Object n = stmt.get("param-count");
        int count = n == null ? 0 : ((Number) n).intValue();
        List<Type> out = new ArrayList<>();
        for (int i = 1; i <= count; i++) out.add(p.found.getOrDefault(i, Type.TEXT));
        return out;
    }

    private Table table(String name) {
        String k = name == null ? null : Names.lookup(db, name, db::table);
        return k == null ? null : db.table(k);
    }

    private Map<String, Type> tableColumns(String name) {
        Table t = table(name);
        if (t == null) return null;
        Map<String, Type> m = new HashMap<>();
        for (Column c : t.columns) m.putIfAbsent(c.name, c.type);
        return m;
    }

    /** a scope entry for a FROM or JOIN item; subqueries and CTEs have no known columns */
    private Source source(M item) {
        String table = item.s("table");
        String alias = item.s("alias");
        return new Source(alias != null ? alias : table == null ? null : Names.bare(table), tableColumns(table));
    }

    private static Type columnType(List<Source> scope, Node col) {
        String qualifier = col.str(0), name = col.str(1);
        for (Source s : scope) {
            if (qualifier == null || qualifier.equals(s.name())) {
                Type t = s.columns() == null ? null : s.columns().get(name);
                if (t != null) return t;
            }
        }
        return null;
    }

    private static Type exprType(List<Source> scope, Object e) {
        if (!(e instanceof Node n)) return null;
        switch (n.op) {
            case "col": return columnType(scope, n);
            case "cast": return ((Parser.TypeSpec) n.get(1)).type();
            case "lit": return n.get(1) instanceof Type t ? t : null;
            case "arith": {
                Type t = exprType(scope, n.get(1));
                return t != null ? t : exprType(scope, n.get(2));
            }
            // these return the common type of their arguments
            case "fn": {
                if (!PEER_FNS.contains(n.str(0)) || !(n.get(1) instanceof List<?> l)) return null;
                for (Object a : l) { Type t = exprType(scope, a); if (t != null) return t; }
                return null;
            }
            case "case": {
                for (Object r : caseResults(n)) { Type t = exprType(scope, r); if (t != null) return t; }
                return null;
            }
            default: return null;
        }
    }

    private static List<Object> caseResults(Node n) {
        List<Object> out = new ArrayList<>();
        for (Object w : (List<?>) n.get(1)) out.add(((List<?>) w).get(1));
        if (n.get(2) != null) out.add(n.get(2));
        return out;
    }

    private static Integer paramIndex(Object e) {
        return e instanceof Node n && n.is("param") ? ((Number) n.get(0)).intValue() : null;
    }

    private void assign(Object e, Type t) {
        Integer i = paramIndex(e);
        if (i != null && t != null) found.putIfAbsent(i, t);
    }

    /** each parameter among exprs takes the type of the first expr with a known type */
    private void peers(List<Source> scope, List<?> exprs) {
        Type t = null;
        for (Object e : exprs) { t = exprType(scope, e); if (t != null) break; }
        if (t != null) for (Object e : exprs) assign(e, t);
    }

    private static List<Source> concat(List<Source> front, List<Source> back) {
        List<Source> out = new ArrayList<>(front);
        out.addAll(back);
        return out;
    }

    private List<Source> statementScope(List<Source> scope, M from, List<M> joins) {
        List<Source> front = new ArrayList<>();
        if (from != null) front.add(source(from));
        for (M j : joins) if (j.m("item") != null) front.add(source(j.m("item")));
        return concat(front, scope);
    }

    /** parameters assigned directly to columns of the target table */
    private void assignColumns(Source target, List<String> cols, List<?> exprs) {
        for (int i = 0; i < Math.min(cols.size(), exprs.size()); i++)
            assign(exprs.get(i), target.columns() == null ? null : target.columns().get(cols.get(i)));
    }

    private void assignSets(Source target, List<List<Object>> sets) {
        for (List<Object> s : sets)
            assign(s.get(1), target.columns() == null ? null : target.columns().get((String) s.get(0)));
    }

    private static M without(M stmt, String k) {
        M m = new M(stmt);
        m.remove(k);
        return m;
    }

    private void walkStatement(List<Source> scope, M stmt) {
        switch (stmt.s("op")) {
            case "select": {
                List<Source> s = statementScope(scope, stmt.m("from"), stmt.l("joins"));
                assign(stmt.get("limit"), Type.INT8);
                assign(stmt.get("offset"), Type.INT8);
                walk(s, without(stmt, "op"));
                break;
            }
            case "insert": {
                Source target = source(stmt);
                List<String> cols = stmt.l("columns");
                if (cols.isEmpty()) {
                    Table t = table(stmt.s("table"));
                    cols = new ArrayList<>();
                    if (t != null) for (Column c : t.columns) cols.add(c.name);
                }
                for (List<?> row : stmt.<List<?>>l("rows")) assignColumns(target, cols, row);
                M query = stmt.m("select");
                if (query != null) {
                    List<Object> exprs = new ArrayList<>();
                    for (M item : query.<M>l("items")) exprs.add(item.get("expr"));
                    assignColumns(target, cols, exprs);
                }
                M onConflict = stmt.m("on-conflict");
                if (onConflict != null) assignSets(target, onConflict.l("sets"));
                List<Source> s = concat(List.of(target), scope);
                walk(concat(List.of(new Source("excluded", target.columns())), s), without(stmt, "op"));
                break;
            }
            case "update":
            case "delete": {
                Source target = source(stmt);
                List<Source> s = statementScope(concat(List.of(target), scope), null, stmt.l("joins"));
                assignSets(target, stmt.l("sets"));
                walk(s, without(stmt, "op"));
                break;
            }
            default:
                walk(scope, without(stmt, "op"));
        }
    }

    private void walk(List<Source> scope, Object node) {
        if (node instanceof M m) {
            if (m.get("op") instanceof String op && STATEMENTS.contains(op)) { walkStatement(scope, m); return; }
            for (Object v : m.values()) walk(scope, v);
        } else if (node instanceof Node n) {
            switch (n.op) {
                case "cast": assign(n.get(0), ((Parser.TypeSpec) n.get(1)).type()); break;
                case "cmp":
                case "arith": peers(scope, Arrays.asList(n.get(1), n.get(2))); break;
                case "contains":
                case "distinct-from": peers(scope, Arrays.asList(n.get(0), n.get(1))); break;
                case "case": {
                    peers(scope, caseResults(n));
                    if (n.get(0) != null) {
                        List<Object> tests = new ArrayList<>();
                        tests.add(n.get(0));
                        for (Object w : (List<?>) n.get(1)) tests.add(((List<?>) w).get(0));
                        peers(scope, tests);
                    }
                    break;
                }
                case "in": {
                    List<Object> exprs = new ArrayList<>();
                    exprs.add(n.get(0));
                    if (n.get(1) instanceof List<?> l) exprs.addAll(l);
                    peers(scope, exprs);
                    break;
                }
                case "like": assign(n.get(1), Type.TEXT); break;
                case "quantified-array": {
                    Object e = n.get(1), arr = n.get(2);
                    Type et = exprType(scope, e);
                    if (et != null) assign(arr, Type.arrayOf(et));
                    Type at = exprType(scope, arr);
                    if (at != null && at.elem != null) assign(e, at.elem);
                    break;
                }
                case "fn":
                    if (PEER_FNS.contains(n.str(0)) && n.get(1) instanceof List<?> l) peers(scope, l);
                    break;
                default: break;
            }
            for (Object child : n.a) walk(scope, child);
        } else if (node instanceof List<?> l) {
            for (Object child : l) walk(scope, child);
        }
    }
}
