package pgtester;

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;

/** schema qualified names, mirroring pg-tester.names. objects are keyed by "schema.name";
 *  names written without a schema resolve against the session's search_path */
final class Names {
    private Names() {}

    static final List<String> DEFAULT_PATH = List.of("$user", "public");

    /** the search_path of the statement being executed */
    static final ThreadLocal<List<String>> PATH = ThreadLocal.withInitial(() -> DEFAULT_PATH);

    static List<String> path() { return PATH.get(); }

    static boolean qualified(String n) { return n != null && n.indexOf('.') >= 0; }

    static String qualify(String schema, String n) { return schema + "." + n; }

    static String schemaOf(String k) {
        if (k == null) return null;
        int i = k.indexOf('.');
        return i < 0 ? null : k.substring(0, i);
    }

    static String bare(String k) {
        if (k == null) return null;
        int i = k.indexOf('.');
        return i < 0 ? k : k.substring(i + 1);
    }

    private static String role(String s) { return "$user".equals(s) ? "postgres" : s; }

    /** the schemas on the search path that exist, in order. $user names the postgres role */
    static List<String> pathSchemas(Db db) {
        List<String> out = new ArrayList<>(2);
        for (String s : path()) {
            String r = role(s);
            if (db.schemas.contains(r) && !out.contains(r)) out.add(r);
        }
        return out;
    }

    /** the key of the first object named n that found accepts, searching the path when n has no schema */
    static String lookup(Db db, String n, Function<String, Object> found) {
        if (n == null) return null;
        if (qualified(n)) return found.apply(n) != null ? n : null;
        for (String s : path()) {
            String r = role(s);
            if (!db.schemas.contains(r)) continue;
            String k = r + "." + n;
            if (found.apply(k) != null) return k;
        }
        return null;
    }

    static String lookupRel(Db db, String n) {
        return lookup(db, n, k -> { Object t = db.table(k); return t != null ? t : db.view(k); });
    }

    static String resolveRel(Db db, String n) { String k = lookupRel(db, n); return k != null ? k : n; }
    static String resolveTable(Db db, String n) { String k = lookup(db, n, db::table); return k != null ? k : n; }
    static String resolveSequence(Db db, String n) { String k = lookup(db, n, db::sequence); return k != null ? k : n; }
    static String resolveType(Db db, String n) { String k = lookup(db, n, db::enumDef); return k != null ? k : n; }
    static String resolveIndex(Db db, String n) { String k = lookup(db, n, db::index); return k != null ? k : n; }

    static String checkSchema(Db db, String s) {
        if (!db.schemas.contains(s)) throw SqlErr.of("3F000", "schema \"%s\" does not exist", s);
        return s;
    }

    /** the key a new object named n gets: its own schema, or the first one on the path */
    static String creationName(Db db, String n) {
        if (qualified(n)) { checkSchema(db, schemaOf(n)); return n; }
        List<String> ps = pathSchemas(db);
        if (ps.isEmpty()) throw SqlErr.of("3F000", "no schema has been selected to create in");
        return qualify(ps.get(0), n);
    }

    /** a key as postgres prints it: bare when its schema is on the search path */
    static String display(String k) {
        if (!qualified(k)) return k;
        String s = schemaOf(k);
        for (String p : path()) if (role(p).equals(s)) return bare(k);
        return k;
    }

    static String quoteIdent(String s) {
        if (s.matches("[a-z_][a-z0-9_$]*")) return s;
        return "\"" + s.replace("\"", "\"\"") + "\"";
    }

    static String pathText(List<String> path) {
        List<String> parts = new ArrayList<>();
        for (String s : path) parts.add(quoteIdent(s));
        return String.join(", ", parts);
    }
}
