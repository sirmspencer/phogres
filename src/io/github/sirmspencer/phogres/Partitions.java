package io.github.sirmspencer.phogres;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Set;
import java.util.regex.Pattern;

/** declarative partitioning. a tree of partitions keeps all its rows in its root table;
 *  a partition reads and writes the root's rows that its bound, and its ancestors' bounds, accept */
final class Partitions {
    private Partitions() {}

    static Table root(Db db, Table t) {
        while (t.partitionOf != null) t = db.table(t.partitionOf);
        return t;
    }

    static List<Table> children(Db db, String parent) {
        List<Table> out = new ArrayList<>();
        for (Table t : db.tableList()) if (parent.equals(t.partitionOf)) out.add(t);
        return out;
    }

    static List<Table> descendants(Db db, String parent) {
        List<Table> out = new ArrayList<>();
        for (Table c : children(db, parent)) { out.add(c); out.addAll(descendants(db, c.name)); }
        return out;
    }

    private static String quote(String ident) { return "\"" + ident.replace("\"", "\"\"") + "\""; }

    static String quoteName(String key) {
        String schema = Names.schemaOf(key);
        return schema == null ? quote(key) : quote(schema) + "." + quote(Names.bare(key));
    }

    private static final Pattern IDENT = Pattern.compile("[A-Za-z_][\\w$]*|\"[^\"]+\"");

    /** a key part as written, qualified by q when it is a plain column */
    private static String keyPart(String k, String q) {
        if (!IDENT.matcher(k).matches()) return "(" + k + ")";
        String col = k.startsWith("\"") ? k : quote(k.toLowerCase());
        return q == null ? col : quote(q) + "." + col;
    }

    private static boolean isWord(String v, String w) { return v.equalsIgnoreCase(w); }

    private static String compare(String op, List<String> keys, List<String> values, int n) {
        if (n == 1) return keys.get(0) + " " + op + " (" + values.get(0) + ")";
        return "(" + String.join(", ", keys.subList(0, n)) + ") " + op + " (" + String.join(", ", values.subList(0, n)) + ")";
    }

    /** rows at or above a range's lower bound. MINVALUE or MAXVALUE ends the comparison at that column */
    private static String lower(List<String> keys, List<String> from) {
        for (int i = 0; i < from.size(); i++) {
            if (isWord(from.get(i), "minvalue")) return i == 0 ? "TRUE" : compare(">=", keys, from, i);
            if (isWord(from.get(i), "maxvalue")) return i == 0 ? "FALSE" : compare(">", keys, from, i);
        }
        return compare(">=", keys, from, from.size());
    }

    private static String upper(List<String> keys, List<String> to) {
        for (int i = 0; i < to.size(); i++) {
            if (isWord(to.get(i), "maxvalue")) return i == 0 ? "TRUE" : compare("<=", keys, to, i);
            if (isWord(to.get(i), "minvalue")) return i == 0 ? "FALSE" : compare("<", keys, to, i);
        }
        return compare("<", keys, to, to.size());
    }

    /** sql that is true for the rows part's own bound accepts, never null. q qualifies the key's columns */
    private static String boundSql(Db db, Table parent, Table part, String q) {
        List<String> keys = new ArrayList<>();
        for (String k : parent.partitionBy.<String>l("key")) keys.add(keyPart(k, q));
        M b = part.bound;
        String s;
        switch (b.s("kind")) {
            case "in" -> {
                List<String> values = new ArrayList<>(), parts = new ArrayList<>();
                boolean nulls = false;
                for (String v : b.<String>l("values")) { if (isWord(v, "null")) nulls = true; else values.add(v); }
                if (!values.isEmpty()) parts.add(keys.get(0) + " IN (" + String.join(", ", values) + ")");
                if (nulls) parts.add(keys.get(0) + " IS NULL");
                s = parts.isEmpty() ? "FALSE" : String.join(" OR ", parts);
            }
            case "range" -> {
                // a null key column belongs only in a default partition
                List<String> parts = new ArrayList<>();
                for (String k : keys) parts.add(k + " IS NOT NULL");
                parts.add(lower(keys, b.l("from")));
                parts.add(upper(keys, b.l("to")));
                s = String.join(" AND ", parts);
            }
            default -> {
                List<String> others = new ArrayList<>();
                for (Table sib : children(db, parent.name))
                    if (!sib.name.equals(part.name) && !"default".equals(sib.bound.s("kind"))) others.add(boundSql(db, parent, sib, q));
                s = others.isEmpty() ? "TRUE" : "NOT (" + String.join(" OR ", others) + ")";
            }
        }
        return "COALESCE((" + s + "), FALSE)";
    }

    /** sql true for the root rows that belong to partition part */
    static String predicateSql(Db db, Table part, String q) {
        Table parent = db.table(part.partitionOf);
        String own = boundSql(db, parent, part, q);
        return parent.partitionOf == null ? own : predicateSql(db, parent, q) + " AND " + own;
    }

    static Node predicate(Db db, Table part, String q) { return Parser.expression(predicateSql(db, part, q)); }

    /** what reading partition part means: its rows of the root */
    static M query(Db db, Table part) {
        return Parser.subQuery("SELECT * FROM " + quoteName(root(db, part).name) + " WHERE " + predicateSql(db, part, null));
    }

    private static Ex compile(Db db, Table root, Node e) {
        return new Planner(db, null).compile(Planner.tableScope(root, root.name), e).f;
    }

    /** whether a row of root belongs to one of its leaf partitions */
    static Ex routing(Db db, Table root) {
        List<String> leaves = new ArrayList<>();
        for (Table t : descendants(db, root.name)) if (t.partitionBy == null) leaves.add("(" + predicateSql(db, t, null) + ")");
        return compile(db, root, Parser.expression(leaves.isEmpty() ? "FALSE" : String.join(" OR ", leaves)));
    }

    /** a statement on partition target, as one on the root limited to the partition's rows */
    static void rewriteDml(Db db, M m, Table target) {
        Table root = root(db, target);
        m.put("table", root.name);
        m.put("partition-check", predicate(db, target, null));
        m.put("partition-name", target.name);
        String alias = m.has("alias") ? m.s("alias") : Names.bare(target.name);
        m.put("alias", alias);
        if (m.s("op").equals("insert")) return;
        Node own = predicate(db, target, alias);
        m.put("where", m.get("where") == null ? own : Node.of("and", m.get("where"), own));
    }

    private static Db touch(Db db, Table root) {
        Table r = db.table(root.name).copy();
        r.partitionsKey = new Object();
        return db.putTable(r.name, r);
    }

    /** ALTER TABLE parent ATTACH PARTITION child: the child's rows, unique constraints, checks
     *  and foreign keys move to the root, each limited to the child's rows */
    static Db attach(Db db, Table parent, String childName, M bound) {
        if (parent.partitionBy == null) throw SqlErr.of("42P17", "table \"%s\" is not partitioned", Names.bare(parent.name));
        Table child = Planner.findTable(db, childName);
        if (child.partitionOf != null) throw SqlErr.of("42P17", "\"%s\" is already a partition", Names.bare(child.name));
        if (child.name.equals(root(db, parent).name)) throw SqlErr.of("42P17", "cannot attach a table as a partition of itself");
        String overlapped = overlap(db, parent, bound);
        if (overlapped != null)
            throw SqlErr.of("42P17", "partition \"%s\" would overlap partition \"%s\"", Names.bare(child.name), Names.bare(overlapped));
        for (Column c : child.columns) {
            Column p = parent.col(c.name) == null ? null : parent.columns.get(parent.col(c.name));
            if (p == null) throw SqlErr.of("42804", "table \"%s\" contains column \"%s\" not found in parent \"%s\"", Names.bare(child.name), c.name, Names.bare(parent.name));
            if (p.type != c.type) throw SqlErr.of("42804", "child table \"%s\" has different type for column \"%s\"", Names.bare(child.name), c.name);
        }
        for (Column p : parent.columns)
            if (child.col(p.name) == null) throw SqlErr.of("42804", "child table is missing column \"%s\"", p.name);
        if ("default".equals(bound.s("kind")))
            for (Table sib : children(db, parent.name))
                if ("default".equals(sib.bound.s("kind")))
                    throw SqlErr.of("42P17", "partition \"%s\" conflicts with existing default partition \"%s\"", Names.bare(child.name), Names.bare(sib.name));
        for (Table t : db.tableList()) for (Fk fk : t.fks)
            if (fk.refTable.equals(child.name) && !t.name.equals(child.name)) throw SqlErr.unsupported("attaching a partition that a foreign key references");
        // rows already in the default partition may not belong to the new one
        Table dflt = null;
        for (Table sib : children(db, parent.name)) if ("default".equals(sib.bound.s("kind"))) dflt = sib;
        Table root0 = root(db, parent);
        Ex inDefault = dflt != null && !"default".equals(bound.s("kind")) ? compile(db, root0, predicate(db, dflt, null)) : null;

        Table nc = child.copy();
        nc.partitionOf = parent.name;
        nc.bound = bound;
        nc.rows = PVec.EMPTY;
        nc.uniques = List.of();
        nc.checks = List.of();
        nc.fks = List.of();
        nc.routing = null;
        db = db.putTable(child.name, nc);

        Table root = root(db, nc);
        Node pred = predicate(db, nc, null);
        Ex accepts = compile(db, root, pred);
        int n = root.columns.size();
        int[] from = new int[n];
        for (int i = 0; i < n; i++) from[i] = child.col(root.columns.get(i).name);
        if (inDefault != null)
            for (Object o : root.rows) {
                Object[] r = (Object[]) o;
                if (r != null && Boolean.TRUE.equals(inDefault.ev(r, Ctx.EMPTY)) && Boolean.TRUE.equals(accepts.ev(r, Ctx.EMPTY)))
                    throw SqlErr.of("23514", "updated partition constraint for default partition \"%s\" would be violated by some row", Names.bare(dflt.name));
            }
        List<Object[]> moved = new ArrayList<>();
        int count = child.rows.count();
        for (int i = 0; i < count; i++) {
            Object[] row = (Object[]) child.rows.nth(i);
            if (row == null) continue;
            Object[] r = new Object[n];
            for (int j = 0; j < n; j++) r[j] = row[from[j]];
            if (!Boolean.TRUE.equals(accepts.ev(r, Ctx.EMPTY)))
                throw SqlErr.of("23514", "partition constraint of relation \"%s\" is violated by some row", Names.bare(child.name));
            moved.add(r);
        }

        Table nr = root.copy();
        nr.rows = Table.replace(root.rows, new int[0], moved);
        nr.uniques = Engine.indexRows(root.uniques, moved, root.rows.count());
        // a default the root lacks comes from the partition
        List<Column> cols = new ArrayList<>(root.columns);
        for (int i = 0; i < n; i++) {
            Column rc = cols.get(i), cc = child.columns.get(child.col(rc.name));
            if (rc.dflt == null && rc.sequence == null && (cc.dflt != null || cc.sequence != null))
                cols.set(i, rc.withDefault(cc.dflt).withSequence(cc.sequence));
        }
        nr.columns = cols;
        Set<String> checkNames = new HashSet<>();
        for (Check k : root.checks) checkNames.add(k.name);
        List<Check> checks = new ArrayList<>(root.checks);
        for (Check k : child.checks)
            if (checkNames.add(k.name)) checks.add(new Check(k.name, guarded(db, nc, k.expr), null));
        nr.checks = checks;
        Set<String> fkNames = new HashSet<>();
        for (Fk fk : root.fks) fkNames.add(fk.name);
        List<Fk> fks = new ArrayList<>(root.fks);
        for (Fk fk : child.fks) if (fkNames.add(fk.name)) fks.add(fk.copy());
        nr.fks = fks;
        db = Engine.rebuildTable(db.putTable(root.name, nr), nr);

        for (Unique u : child.uniques) {
            M def = u.indexOnly ? db.index(u.name) : null;
            if (def != null) db = db.withIndexes(db.indexes.without(u.name));
            List<M> elements = new ArrayList<>();
            if (def != null) elements = def.l("elements");
            else for (String c : u.columns) elements.add(M.of("column", c));
            db = uniqueIndex(db, nc, def != null ? def.s("name") : Engine.sibling(child.name, u.name), elements,
                def != null ? (Node) def.get("where") : null, u.nullsNotDistinct);
        }
        return touch(db, root(db, nc));
    }

    /** the sibling partition of parent that bound would overlap, or null. bounds are compared at their
     *  values and lower ends, which covers lists and ranges whose ends are plain values */
    private static String overlap(Db db, Table parent, M bound) {
        if ("default".equals(bound.s("kind"))) return null;
        Table root = root(db, parent);
        List<Integer> keyCols = new ArrayList<>();
        for (String k : parent.partitionBy.<String>l("key")) {
            if (!IDENT.matcher(k).matches()) return null;
            Integer i = root.col(k.startsWith("\"") ? k.substring(1, k.length() - 1) : k.toLowerCase());
            if (i == null) return null;
            keyCols.add(i);
        }
        Table fresh = new Table();
        fresh.name = "";
        fresh.bound = bound;
        for (Table sib : children(db, parent.name)) {
            if ("default".equals(sib.bound.s("kind"))) continue;
            if (bound.s("kind").equals("in")) {
                for (String v : bound.<String>l("values")) if (accepts(db, root, parent, sib, keyCols, List.of(v))) return sib.name;
                continue;
            }
            List<String> from = bound.l("from"), to = bound.l("to"), sibFrom = sib.bound.l("from"), sibTo = sib.bound.l("to");
            if (isWord(from.get(0), "minvalue") && isWord(sibFrom.get(0), "minvalue")) return sib.name;
            if (isWord(to.get(0), "maxvalue") && isWord(sibTo.get(0), "maxvalue")) return sib.name;
            if (accepts(db, root, parent, sib, keyCols, from) || accepts(db, root, parent, fresh, keyCols, sibFrom)) return sib.name;
        }
        return null;
    }

    /** whether part's own bound accepts the key values, written in sql. false when a value is MINVALUE or MAXVALUE */
    private static boolean accepts(Db db, Table root, Table parent, Table part, List<Integer> keyCols, List<String> values) {
        Object[] row = new Object[root.columns.size()];
        Planner p = new Planner(db, null);
        for (int i = 0; i < values.size() && i < keyCols.size(); i++) {
            String v = values.get(i);
            if (isWord(v, "minvalue") || isWord(v, "maxvalue")) return false;
            Column col = root.columns.get(keyCols.get(i));
            Object x = p.compile(List.of(), Parser.expression(v)).f.ev(Ctx.NO_ROW, Ctx.EMPTY);
            row[keyCols.get(i)] = x == null ? null : Values.coerce(x, col.type, col.args);
        }
        return Boolean.TRUE.equals(compile(db, root, Parser.expression(boundSql(db, parent, part, null))).ev(row, Ctx.EMPTY));
    }

    /** expr applied only to partition part's rows */
    static Node guarded(Db db, Table part, Node expr) {
        return Node.of("or", Node.of("not", predicate(db, part, null)), expr);
    }

    /** a unique index on partition part: a partial unique index on the root */
    static Db uniqueIndex(Db db, Table part, String name, List<M> elements, Node where, boolean nullsNotDistinct) {
        Node pred = predicate(db, part, null);
        M stmt = M.of("table", root(db, part).name, "name", name, "unique", true, "elements", elements,
            "where", where == null ? pred : Node.of("and", where, pred), "nulls-not-distinct", nullsNotDistinct);
        return Engine.createIndex(db, stmt).db;
    }

    /** CREATE TABLE t PARTITION OF parent: a table with the parent's columns, attached */
    static Outcome create(Db db, M stmt) {
        String name = stmt.s("table");
        if (db.table(name) != null || db.view(name) != null) {
            if (stmt.b("if-not-exists")) return Outcome.ddl(db);
            throw SqlErr.of("42P07", "relation \"%s\" already exists", name);
        }
        Table parent = Planner.findTable(db, stmt.s("parent"));
        List<M> cols = new ArrayList<>();
        for (Column c : parent.columns) cols.add(M.of("name", c.name, "type", c.type, "args", c.args, "not-null", c.notNull));
        db = Engine.createTable(db, M.of("table", name, "columns", cols, "constraints", stmt.l("constraints"),
            "partition-by", stmt.get("partition-by"))).db;
        return Outcome.ddl(attach(db, db.table(parent.name), name, stmt.m("bound")));
    }

    /** the tables named, with every partition below them */
    static List<String> withDescendants(Db db, List<String> names) {
        Set<String> out = new LinkedHashSet<>(names);
        for (String n : names) if (db.table(n) != null) for (Table d : descendants(db, n)) out.add(d.name);
        return new ArrayList<>(out);
    }

    /** removes the rows of partitions from their root */
    static Db removeRows(Db db, List<String> partitions) {
        for (String n : partitions) {
            Table part = db.table(n);
            if (part == null || part.partitionOf == null) continue;
            Table root = root(db, part);
            Ex in = compile(db, root, predicate(db, part, null));
            List<Integer> positions = new ArrayList<>();
            List<Object[]> old = new ArrayList<>();
            int count = root.rows.count();
            for (int i = 0; i < count; i++) {
                Object[] r = (Object[]) root.rows.nth(i);
                if (r != null && Boolean.TRUE.equals(in.ev(r, Ctx.EMPTY))) { positions.add(i); old.add(r); }
            }
            Table nr = root.copy();
            nr.rows = Table.replace(root.rows, positions.stream().mapToInt(Integer::intValue).toArray(), List.of());
            nr.uniques = Engine.unindexRows(root.uniques, old);
            db = db.putTable(root.name, nr);
        }
        return db;
    }

    /** after partitions are dropped: each surviving root routes rows to the partitions left */
    static Db afterDrop(Db before, Db after, Set<String> dropped) {
        Set<String> roots = new HashSet<>();
        for (String n : dropped) {
            Table t = before.table(n);
            if (t != null && t.partitionOf != null) roots.add(root(before, t).name);
        }
        for (String r : roots) {
            Table root = after.table(r);
            if (root == null) continue;
            after = touch(Engine.rebuildTable(after, root), root);
        }
        return after;
    }
}
