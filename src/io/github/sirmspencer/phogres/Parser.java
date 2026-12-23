package io.github.sirmspencer.phogres;

import net.sf.jsqlparser.JSQLParserException;
import net.sf.jsqlparser.expression.*;
import net.sf.jsqlparser.expression.operators.arithmetic.*;
import net.sf.jsqlparser.expression.operators.conditional.AndExpression;
import net.sf.jsqlparser.expression.operators.conditional.OrExpression;
import net.sf.jsqlparser.expression.operators.relational.*;
import net.sf.jsqlparser.parser.CCJSqlParserUtil;
import net.sf.jsqlparser.schema.Column;
import net.sf.jsqlparser.schema.Table;
import net.sf.jsqlparser.statement.Statement;
import net.sf.jsqlparser.statement.create.table.CheckConstraint;
import net.sf.jsqlparser.statement.create.table.ColumnDefinition;
import net.sf.jsqlparser.statement.create.table.CreateTable;
import net.sf.jsqlparser.statement.create.table.ForeignKeyIndex;
import net.sf.jsqlparser.statement.create.table.Index;
import net.sf.jsqlparser.statement.delete.Delete;
import net.sf.jsqlparser.statement.drop.Drop;
import net.sf.jsqlparser.statement.insert.Insert;
import net.sf.jsqlparser.statement.insert.InsertConflictAction;
import net.sf.jsqlparser.statement.insert.InsertConflictTarget;
import net.sf.jsqlparser.statement.select.*;
import net.sf.jsqlparser.statement.select.Join;
import net.sf.jsqlparser.statement.update.Update;
import net.sf.jsqlparser.statement.update.UpdateSet;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.*;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Function;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/** sql text -> statement maps and expression nodes */
public final class Parser {
    private Parser() {}

    // identifiers

    public static String ident(String s) {
        if (s == null) return null;
        if (s.length() > 1 && s.startsWith("\"") && s.endsWith("\"")) return s.substring(1, s.length() - 1).replace("\"\"", "\"");
        return s.toLowerCase();
    }

    /** a possibly schema qualified identifier as schema.name, or name without a schema */
    public static String qualifiedIdent(String s) {
        String[] parts = s.trim().split("\\.(?=(?:[^\"]*\"[^\"]*\")*[^\"]*$)");
        String n = ident(parts[parts.length - 1]);
        return parts.length > 1 ? ident(parts[parts.length - 2]) + "." + n : n;
    }

    /** a function's name; built-ins live in pg_catalog, so that schema is implied */
    static String functionName(String n) {
        n = n.toLowerCase();
        return n.startsWith("pg_catalog.") ? n.substring(11) : n;
    }

    /** a JSqlParser table's name, schema.name when written with a schema */
    static String tableName(Table t) {
        String n = ident(t.getName());
        return t.getSchemaName() != null ? ident(t.getSchemaName()) + "." + n : n;
    }

    private static SqlErr syntaxError(Exception e) {
        String msg = e.getCause() != null && e.getCause().getMessage() != null ? e.getCause().getMessage() : e.getMessage();
        return SqlErr.of("42601", "syntax error: %s", msg);
    }

    private static Expression parseExpression(String s) {
        try { return CCJSqlParserUtil.parseExpression(s); } catch (JSQLParserException e) { throw syntaxError(e); }
    }

    // types

    public record TypeSpec(Type type, boolean serial, int[] args) {
        @Override public boolean equals(Object o) {
            return o instanceof TypeSpec t && t.type == type && t.serial == serial && Arrays.equals(t.args, args);
        }
        @Override public int hashCode() { return type.hashCode() * 31 + Arrays.hashCode(args); }
    }

    private static final Pattern ARRAY_SUFFIX = Pattern.compile("(\\s*\\[\\d*\\])+$|\\s+array$");
    private static final Pattern TYPE_ARGS = Pattern.compile("(.*?) ?(?:\\((.*)\\))?");
    private static final Pattern ENUM_NAME = Pattern.compile("(?:(?:[a-z_][a-z0-9_$]*|\"(?:[^\"]|\"\")+\")\\.)?(?:[a-z_][a-z0-9_$]*|\"(?:[^\"]|\"\")+\")");

    public static TypeSpec parseType(String s0) {
        String spaced = s0.trim().replaceAll("\\s+", " ");
        String s = spaced.toLowerCase();
        boolean array = ARRAY_SUFFIX.matcher(s).find();
        s = ARRAY_SUFFIX.matcher(s).replaceAll("").replaceAll("^(timestamptz|timestamp) ?\\(\\d+\\)", "$1");
        Matcher m = TYPE_ARGS.matcher(s);
        m.matches();
        String base = m.group(1), args = m.group(2);
        Type t = Type.NAMES.get(base);
        if (t == null) {
            Matcher en = ENUM_NAME.matcher(base);
            // quoted parts keep their case, so the name comes from the original text
            if (en.matches()) t = Type.enumType(qualifiedIdent(spaced.toLowerCase().startsWith(base) ? spaced.substring(0, base.length()) : base));
            else throw SqlErr.of("42704", "type \"%s\" does not exist", base);
        }
        int[] a = null;
        if (args != null) {
            String[] ps = args.split(",");
            a = new int[ps.length];
            for (int i = 0; i < ps.length; i++) a[i] = Integer.parseInt(ps[i].trim());
        }
        return new TypeSpec(array ? Type.arrayOf(t) : t, Type.SERIALS.contains(base), a);
    }

    static Node numberLiteral(String s) {
        if (s.matches("[+-]?\\d+")) {
            BigInteger n = new BigInteger(s);
            if (n.bitLength() < 32) return Node.lit(n.intValue(), Type.INT4);
            if (n.bitLength() < 64) return Node.lit(n.longValue(), Type.INT8);
            return Node.lit(new BigDecimal(s), Type.NUMERIC);
        }
        BigDecimal d = new BigDecimal(s);
        return Node.lit(d.scale() < 0 ? d.setScale(0) : d, Type.NUMERIC);
    }

    private static boolean present(Object v) {
        if (v instanceof Collection<?> c) return !c.isEmpty();
        return v != null;
    }

    private static <T, R> List<R> map(Collection<T> xs, Function<T, R> f) {
        List<R> out = new ArrayList<>();
        if (xs != null) for (T x : xs) out.add(f.apply(x));
        return out;
    }

    // queries

    /** WITH queries. a data-modifying one carries its statement as dml, which sees the WITH queries before it */
    private static List<M> withItems(List<WithItem<?>> items) {
        if (items == null || items.isEmpty()) return null;
        List<M> parsed = map(items, w -> {
            Object st = w.getStatement();
            M item = M.of("name", ident(w.getAlias().getName()),
                "columns", present(w.getWithItemList()) ? map(w.getWithItemList(), x -> ident(x.toString())) : null,
                "recursive", w.isRecursive());
            if (st instanceof ParenthesedSelect) item.put("query", query(w.getSelect()));
            else if (st instanceof net.sf.jsqlparser.statement.insert.ParenthesedInsert pi) item.put("dml", insert(pi.getInsert()));
            else if (st instanceof net.sf.jsqlparser.statement.update.ParenthesedUpdate pu) item.put("dml", updateStatement(pu.getUpdate()));
            else if (st instanceof net.sf.jsqlparser.statement.delete.ParenthesedDelete pd) item.put("dml", deleteStatement(pd.getDelete()));
            else throw SqlErr.unsupported("WITH query: %s", st);
            return item;
        });
        for (int i = 0; i < parsed.size(); i++) {
            M dml = parsed.get(i).m("dml");
            if (dml == null) continue;
            List<Object> visible = new ArrayList<>(parsed.subList(0, i));
            visible.addAll(dml.l("with"));
            dml.set("with", visible.isEmpty() ? null : visible);
        }
        return parsed;
    }

    private static M queryTail(Select sel) {
        M m = new M();
        if (present(sel.getOrderByElements())) m.put("order-by", orderItems(sel.getOrderByElements()));
        if (sel.getLimit() != null && sel.getLimit().getRowCount() != null) m.put("limit", expr(sel.getLimit().getRowCount()));
        if (sel.getOffset() != null) m.put("offset", expr(sel.getOffset().getOffset()));
        if (present(sel.getWithItemsList())) m.put("with", withItems(sel.getWithItemsList()));
        return m;
    }

    private static M setQuery(SetOperationList sl) {
        List<M> qs = map(sl.getSelects(), Parser::query);
        List<M> ops = map(sl.getOperations(), op -> M.of(
            "set-op", op instanceof UnionOp ? "union" : op instanceof IntersectOp ? "intersect" : "except",
            "all", op instanceof UnionOp u ? u.isAll() : op instanceof IntersectOp i ? i.isAll() : op instanceof ExceptOp e ? e.isAll() : op instanceof MinusOp mi && mi.isAll()));
        // intersect binds tighter than union and except, which group left to right
        List<Object[]> terms = new ArrayList<>();
        terms.add(new Object[]{null, qs.get(0)});
        for (int i = 0; i < ops.size(); i++) {
            M op = ops.get(i), q = qs.get(i + 1);
            if ("intersect".equals(op.s("set-op"))) {
                Object[] last = terms.get(terms.size() - 1);
                last[1] = combine((M) last[1], op, q);
            } else terms.add(new Object[]{op, q});
        }
        M acc = (M) terms.get(0)[1];
        for (int i = 1; i < terms.size(); i++) acc = combine(acc, (M) terms.get(i)[0], (M) terms.get(i)[1]);
        acc = new M(acc);
        acc.putAll(queryTail(sl));
        return acc;
    }

    private static M combine(M l, M op, M r) {
        M m = M.of("op", "select", "left", l, "right", r);
        m.putAll(op);
        return m;
    }

    private static List<List<Node>> valuesRows(net.sf.jsqlparser.statement.select.Values v) {
        ExpressionList<?> exprs = v.getExpressions();
        List<Object> rows = exprs instanceof ParenthesedExpressionList ? List.of(exprs) : new ArrayList<>(exprs);
        List<List<Node>> out = new ArrayList<>();
        for (Object r : rows) {
            if (r instanceof ExpressionList<?> el) out.add(map(el, Parser::expr));
            else out.add(List.of(expr((Expression) r)));
        }
        return out;
    }

    static M query(Object sel) {
        if (sel instanceof PlainSelect ps) return plainSelect(ps);
        if (sel instanceof net.sf.jsqlparser.statement.select.Values v) return M.of("op", "select", "values", valuesRows(v));
        if (sel instanceof SetOperationList sl) return setQuery(sl);
        if (sel instanceof ParenthesedSelect p) {
            M inner = query(p.getSelect());
            M tail = queryTail(p);
            if (tail.isEmpty()) return inner;
            M m = M.of("op", "select", "items", List.of(M.of("kind", "all")), "joins", List.of(), "order-by", List.of(),
                "from", M.of("subquery", inner, "alias", "*subquery*"));
            m.putAll(tail);
            return m;
        }
        throw SqlErr.unsupported("query: %s", sel);
    }

    // expressions

    private static Node cmp(String op, BinaryExpression e) {
        Expression r = e.getRightExpression();
        if (r instanceof AnyComparisonExpression any)
            return Node.of("quantified", op, expr(e.getLeftExpression()), query(any.getSelect()),
                "ALL".equals(String.valueOf(any.getAnyType())) ? "all" : "any");
        if (r instanceof net.sf.jsqlparser.expression.Function f
            && Set.of("any", "some", "all").contains(f.getName().toLowerCase())
            && f.getParameters() != null && f.getParameters().size() == 1)
            return Node.of("quantified-array", op, expr(e.getLeftExpression()), expr(f.getParameters().get(0)),
                f.getName().equalsIgnoreCase("all") ? "all" : "any");
        Node l = expr(e.getLeftExpression()), rx = expr(r);
        // a row compared with a subquery's single row: (a, b) = (select x, y ...). postgres
        // rejects the subquery on the left
        if (isRow(l) && rx.is("subquery")) return Node.of("row-subquery", op, l, rx.get(0));
        return isRow(l) && isRow(rx) ? rowCmp(op, l, rx) : Node.of("cmp", op, l, rx);
    }

    private static boolean isRow(Node n) { return n != null && n.is("row"); }

    @SuppressWarnings("unchecked")
    private static List<Node> fields(Node row) { return (List<Node>) row.get(0); }

    private static void checkRowSizes(Node l, Node r) {
        if (fields(l).size() != fields(r).size()) throw SqlErr.of("42601", "unequal number of entries in row expressions");
    }

    /** a comparison of two row constructors as comparisons of their fields. = and <> combine every field; the others compare left to right, as postgres does */
    static Node rowCmp(String op, Node l, Node r) {
        checkRowSizes(l, r);
        List<Node> ls = fields(l), rs = fields(r);
        int n = ls.size();
        if (op.equals("=") || op.equals("<>")) {
            Node acc = null;
            for (int i = 0; i < n; i++) {
                Node c = Node.of("cmp", op, ls.get(i), rs.get(i));
                acc = acc == null ? c : Node.of(op.equals("=") ? "and" : "or", acc, c);
            }
            return acc;
        }
        String strict = op.equals("<=") ? "<" : op.equals(">=") ? ">" : op;
        Node acc = Node.of("cmp", op, ls.get(n - 1), rs.get(n - 1));
        for (int i = n - 2; i >= 0; i--)
            acc = Node.of("or", Node.of("cmp", strict, ls.get(i), rs.get(i)), Node.of("and", Node.of("cmp", "=", ls.get(i), rs.get(i)), acc));
        return acc;
    }

    private static Node binary(String op, BinaryExpression e) {
        return Node.of(op, expr(e.getLeftExpression()), expr(e.getRightExpression()));
    }

    private static Node arith(String op, BinaryExpression e) {
        return Node.of("arith", op, expr(e.getLeftExpression()), expr(e.getRightExpression()));
    }

    private static Node bit(String op, BinaryExpression e) {
        return Node.of("bit", op, expr(e.getLeftExpression()), expr(e.getRightExpression()));
    }

    private static Node subscript(Node x, Expression e) {
        if (e instanceof JsonExpression je && je.getOperators().size() == 1 && ":".equals(String.valueOf(je.getOperators().get(0)))) {
            Object stop = je.getIdentList().get(0).getKey();
            return Node.of("slice", x, expr(je.getExpression()), expr((Expression) stop));
        }
        if (e instanceof NumericBind nb) return Node.of("slice", x, null, Node.lit(nb.getBindId(), Type.INT4));
        return Node.of("subscript", x, expr(e));
    }

    private static final Set<String> KEYWORD_COLUMNS = Set.of("localtimestamp", "current_user", "session_user", "user", "current_schema", "current_catalog");

    private static Node columnExpr(Column c) {
        String n = c.getColumnName();
        String qualifier = c.getTable() != null && c.getTable().getName() != null ? ident(c.getTable().getName()) : null;
        // JSqlParser reads RETURNING new.x and old.x as row versions without a table; here they name aliases
        String full = c.getFullyQualifiedName();
        if (qualifier == null && full != null && full.endsWith("." + n)) qualifier = ident(full.substring(0, full.length() - n.length() - 1));
        if (qualifier == null && n.equalsIgnoreCase("default")) return Node.of("default");
        if (qualifier == null && KEYWORD_COLUMNS.contains(n.toLowerCase())) return Node.of("fn", n.toLowerCase(), List.of());
        Node base = Node.of("col", qualifier, ident(n));
        if (c.getArrayConstructor() != null) {
            Node acc = base;
            for (Expression e : c.getArrayConstructor().getExpressions()) acc = subscript(acc, e);
            return acc;
        }
        return base;
    }

    @SuppressWarnings({"rawtypes", "unchecked"})
    private static Node jsonChain(Node base, JsonExpression e) {
        Node acc = base;
        for (Object o : e.getIdentList()) {
            Map.Entry entry = (Map.Entry) o;
            Object k = entry.getKey();
            String op = String.valueOf(entry.getValue());
            if (k instanceof JsonExpression kj) acc = jsonChain(Node.of("json-op", op, acc, expr(kj.getExpression())), kj);
            else acc = Node.of("json-op", op, acc, expr((Expression) k));
        }
        return acc;
    }

    private static Node jsonOperator(JsonOperator e) {
        Node l = expr(e.getLeftExpression()), r = expr(e.getRightExpression());
        return switch (e.getStringExpression()) {
            case "@>" -> Node.of("contains", l, r);
            case "<@" -> Node.of("contains", r, l);
            case "?" -> Node.of("json-exists", l, r, "one");
            case "?|" -> Node.of("json-exists", l, r, "any");
            case "?&" -> Node.of("json-exists", l, r, "all");
            case "||" -> Node.of("concat", l, r);
            case "-" -> Node.of("arith", "-", l, r);
            default -> throw SqlErr.unsupported("operator %s", e.getStringExpression());
        };
    }

    private static String stripQuotes(Object o) {
        String s = String.valueOf(o);
        if (s.startsWith("'") && s.endsWith("'") && s.length() > 1) return s.substring(1, s.length() - 1).replace("''", "'");
        return s;
    }

    private static Node intervalExpr(IntervalExpression e) {
        String unit = e.getIntervalType() != null ? e.getIntervalType().toLowerCase() : null;
        Node x = e.getParameter() != null
            ? Node.lit(stripQuotes(e.getParameter()) + (unit != null ? " " + unit : ""), Type.UNKNOWN)
            : expr(e.getExpression());
        return Node.of("cast", x, new TypeSpec(Type.INTERVAL, false, null));
    }

    private static Node signedExpr(SignedExpression e) {
        Expression inner = e.getExpression();
        if (e.getSign() == '+') return expr(inner);
        if (e.getSign() == '~') return Node.of("bit", "not", expr(inner));
        if (inner instanceof LongValue lv) return numberLiteral("-" + lv.getStringValue());
        if (inner instanceof DoubleValue) return numberLiteral("-" + inner);
        return Node.of("neg", expr(inner));
    }

    private static M windowBound(WindowOffset o) {
        if (o == null) return null;
        Expression e = o.getExpression();
        return switch (String.valueOf(o.getType())) {
            case "CURRENT" -> M.of("kind", "current");
            case "PRECEDING" -> e != null ? M.of("kind", "preceding", "offset", expr(e)) : M.of("kind", "unbounded-preceding");
            case "FOLLOWING" -> e != null ? M.of("kind", "following", "offset", expr(e)) : M.of("kind", "unbounded-following");
            default -> throw SqlErr.unsupported("window frame bound: %s", o);
        };
    }

    private static M windowFrame(WindowElement w) {
        if (w == null) return null;
        if (w.getExclusion() != null) throw SqlErr.unsupported("window frame EXCLUDE");
        String mode = String.valueOf(w.getType()).toLowerCase();
        if (w.getRange() != null) return M.of("mode", mode, "start", windowBound(w.getRange().getStart()), "end", windowBound(w.getRange().getEnd()));
        return M.of("mode", mode, "start", windowBound(w.getOffset()), "end", M.of("kind", "current"));
    }

    static M windowSpec(List<?> partition, List<OrderByElement> order, WindowElement frame) {
        M m = M.of("partition", partition == null ? List.of() : rowElements(map(partition, x -> expr((Expression) x))),
            "order", order == null ? List.of() : orderItems(order));
        m.set("frame", windowFrame(frame));
        return m;
    }

    private static Node analyticExpr(AnalyticExpression e) {
        String fname = functionName(e.getName());
        Expression x = e.getExpression();
        Object args;
        if (e.isAllColumns() || x instanceof AllColumns) args = "star";
        else {
            List<Node> as = new ArrayList<>();
            for (Expression a : new Expression[]{x, e.getOffset(), e.getDefaultValue()}) if (a != null) as.add(expr(a));
            args = as;
        }
        Node filter = e.getFilterExpression() != null ? expr(e.getFilterExpression()) : null;
        List<M> orderBy = present(e.getFuncOrderBy()) ? orderItems(e.getFuncOrderBy()) : null;
        String flag = e.isDistinct() ? "distinct" : null;
        switch (String.valueOf(e.getType())) {
            case "FILTER_ONLY": return Node.of("fn", fname, args, flag, orderBy, filter);
            case "OVER":
                return Node.of("window", M.of("fn", fname, "args", args, "distinct", e.isDistinct(), "filter", filter, "order-by", orderBy,
                    "window-name", e.getWindowName() != null ? ident(e.getWindowName()) : null,
                    "spec", windowSpec(e.getPartitionExpressionList(), e.getOrderByElements(), e.getWindowElement())));
            default: throw SqlErr.unsupported("%s", e);
        }
    }

    private static Node keywordArgs(String fname, net.sf.jsqlparser.expression.Function f) {
        NamedExpressionList<?> np = f.getNamedParameters();
        Map<String, Node> args = new HashMap<>();
        for (int i = 0; i < np.getNames().size(); i++) args.put(String.valueOf(np.getNames().get(i)).toLowerCase(), expr((Expression) np.get(i)));
        Node base = args.get("");
        switch (fname) {
            case "substring":
                if (args.containsKey("from") && args.containsKey("for")) return Node.of("fn", "substring", List.of(base, args.get("from"), args.get("for")));
                if (args.containsKey("from")) return Node.of("fn", "substring", List.of(base, args.get("from")));
                if (args.containsKey("for")) return Node.of("fn", "substring", List.of(base, Node.lit(1, Type.INT4), args.get("for")));
                throw SqlErr.unsupported("substring form: %s", f);
            case "position": return Node.of("fn", "position", List.of(base, args.get("in")));
            case "overlay": {
                List<Node> as = new ArrayList<>(List.of(base, args.get("placing"), args.get("from")));
                if (args.containsKey("for")) as.add(args.get("for"));
                return Node.of("fn", "overlay", as);
            }
            default: throw SqlErr.unsupported("function syntax: %s", f);
        }
    }

    private static Node functionExpr(net.sf.jsqlparser.expression.Function f) {
        ExpressionList<?> params = f.getParameters();
        List<M> orderBy = present(f.getOrderByElements()) ? orderItems(f.getOrderByElements()) : null;
        if ((params == null || params.isEmpty()) && f.getNamedParameters() != null) return keywordArgs(functionName(f.getName()), f);
        Object args;
        if (f.isAllColumns() || (params != null && !params.isEmpty() && params.get(0) instanceof AllColumns)) args = "star";
        else args = params == null ? List.of() : map(params, x -> expr((Expression) x));
        String name = functionName(f.getName());
        if (f.isDistinct() || orderBy != null) return Node.of("fn", name, args, f.isDistinct() ? "distinct" : null, orderBy);
        return Node.of("fn", name, args);
    }

    private static Node likeExpr(LikeExpression e) {
        String kw = String.valueOf(e.getLikeKeyWord()).toUpperCase();
        if (!Set.of("LIKE", "ILIKE", "SIMILAR_TO").contains(kw)) throw SqlErr.unsupported("%s", kw);
        return Node.of("like", expr(e.getLeftExpression()), expr(e.getRightExpression()),
            M.of("case-insensitive", kw.equals("ILIKE"), "similar", kw.equals("SIMILAR_TO"), "negated", e.isNot(),
                "escape", e.getEscape() != null ? stripQuotes(e.getEscape()) : "\\"));
    }

    private static Node inExpr(InExpression e) {
        Expression right = e.getRightExpression();
        if (right instanceof ParenthesedSelect ps) {
            Node test = Node.of("quantified", "=", expr(e.getLeftExpression()), query(ps), "any");
            return e.isNot() ? Node.of("not", test) : test;
        }
        if (right instanceof ParenthesedExpressionList<?> pl) {
            Node x = expr(e.getLeftExpression());
            if (!isRow(x)) return Node.of("in", x, map(pl, i -> expr((Expression) i)), e.isNot());
            // (a, b) IN ((1, 2)) reads its one row as the list itself
            List<Node> items = pl.size() == 1 && !(pl.get(0) instanceof ParenthesedExpressionList<?>)
                ? List.of(expr(right)) : map(pl, i -> expr((Expression) i));
            Node test = null;
            for (Node item : items) {
                Node c = rowCmp("=", x, item);
                test = test == null ? c : Node.of("or", test, c);
            }
            return e.isNot() ? Node.of("not", test) : test;
        }
        throw SqlErr.unsupported("IN %s", right);
    }

    private static Node betweenExpr(Between e) {
        if (e.isUsingSymmetric()) throw SqlErr.unsupported("BETWEEN SYMMETRIC");
        Node x = expr(e.getLeftExpression());
        Node test = Node.of("and", Node.of("cmp", ">=", x, expr(e.getBetweenExpressionStart())),
            Node.of("cmp", "<=", x, expr(e.getBetweenExpressionEnd())));
        return e.isNot() ? Node.of("not", test) : test;
    }

    private static Node caseExpr(CaseExpression e) {
        List<List<Node>> whens = map(e.getWhenClauses(), w -> List.of(expr(w.getWhenExpression()), expr(w.getThenExpression())));
        return Node.of("case", e.getSwitchExpression() != null ? expr(e.getSwitchExpression()) : null, whens,
            e.getElseExpression() != null ? expr(e.getElseExpression()) : null);
    }

    public static Node expr(Expression e) {
        if (e instanceof NullValue) return Node.lit(null, Type.UNKNOWN);
        if (e instanceof LongValue lv) return numberLiteral(lv.getStringValue());
        if (e instanceof DoubleValue) return numberLiteral(e.toString());
        if (e instanceof StringValue sv) return Node.lit(sv.getValue().replace("''", "'"), Type.UNKNOWN);
        if (e instanceof BooleanValue bv) return Node.lit(bv.getValue(), Type.BOOL);
        if (e instanceof JdbcParameter p) return Node.of("param", p.getIndex());
        if (e instanceof Column c) return columnExpr(c);
        if (e instanceof ParenthesedSelect ps) return Node.of("subquery", query(ps));
        if (e instanceof ParenthesedExpressionList<?> pl) {
            if (pl.size() == 1) return expr((Expression) pl.get(0));
            return Node.of("row", map(pl, x -> expr((Expression) x)));
        }
        if (e instanceof NotExpression n) return Node.of("not", expr(n.getExpression()));
        if (e instanceof AndExpression a) return binary("and", a);
        if (e instanceof OrExpression o) return binary("or", o);
        if (e instanceof EqualsTo x) return cmp("=", x);
        if (e instanceof NotEqualsTo x) return cmp("<>", x);
        if (e instanceof GreaterThan x) return cmp(">", x);
        if (e instanceof GreaterThanEquals x) return cmp(">=", x);
        if (e instanceof MinorThan x) return cmp("<", x);
        if (e instanceof MinorThanEquals x) return cmp("<=", x);
        if (e instanceof ExistsExpression x) {
            Node test = Node.of("exists", query(x.getRightExpression()));
            return x.isNot() ? Node.of("not", test) : test;
        }
        if (e instanceof Addition x) return arith("+", x);
        if (e instanceof Subtraction x) return arith("-", x);
        if (e instanceof Multiplication x) return arith("*", x);
        if (e instanceof Division x) return arith("/", x);
        if (e instanceof Modulo x) return arith("%", x);
        if (e instanceof Concat x) return Node.of("concat", expr(x.getLeftExpression()), expr(x.getRightExpression()));
        if (e instanceof LikeExpression x) return likeExpr(x);
        if (e instanceof InExpression x) return inExpr(x);
        if (e instanceof Between x) return betweenExpr(x);
        if (e instanceof CaseExpression x) return caseExpr(x);
        if (e instanceof DateTimeLiteralExpression x)
            return Node.of("cast", Node.lit(stripQuotes(x.getValue()), Type.UNKNOWN), parseType(String.valueOf(x.getType())));
        if (e instanceof IsNullExpression x) return Node.of("is-null", expr(x.getLeftExpression()), x.isNot());
        if (e instanceof CastExpression x) return Node.of("cast", expr(x.getLeftExpression()), parseType(String.valueOf(x.getColDataType())));
        if (e instanceof SignedExpression x) return signedExpr(x);
        if (e instanceof TimeKeyExpression x) {
            String k = x.getStringValue().toLowerCase();
            if (k.equals("current_timestamp") || k.equals("current_date")) return Node.of("fn", k, List.of());
            throw SqlErr.unsupported("%s", k);
        }
        if (e instanceof net.sf.jsqlparser.expression.Function f) return functionExpr(f);
        if (e instanceof AnalyticExpression x) return analyticExpr(x);
        if (e instanceof ExtractExpression x)
            return Node.of("fn", "extract", List.of(Node.lit(x.getName().toLowerCase(), Type.UNKNOWN), expr(x.getExpression())));
        if (e instanceof TrimFunction x) {
            String spec = x.getTrimSpecification() != null ? String.valueOf(x.getTrimSpecification()).toUpperCase() : "";
            Expression chars = x.getFromExpression() != null ? x.getExpression() : null;
            Expression s = x.getFromExpression() != null ? x.getFromExpression() : x.getExpression();
            List<Node> as = new ArrayList<>(List.of(expr(s)));
            if (chars != null) as.add(expr(chars));
            return Node.of("fn", spec.equals("LEADING") ? "ltrim" : spec.equals("TRAILING") ? "rtrim" : "btrim", as);
        }
        if (e instanceof RegExpMatchOperator x) {
            String op = String.valueOf(x.getOperatorType());
            return Node.of("regex", expr(x.getLeftExpression()), expr(x.getRightExpression()),
                M.of("case-insensitive", op.contains("CASEINSENSITIVE"), "negated", op.startsWith("NOT")));
        }
        if (e instanceof IsDistinctExpression x) {
            Node l = expr(x.getLeftExpression()), r = expr(x.getRightExpression());
            if (!(isRow(l) && isRow(r))) return Node.of("distinct-from", l, r, x.isNot());
            checkRowSizes(l, r);
            // rows are distinct when any field is
            Node acc = null;
            for (int i = 0; i < fields(l).size(); i++) {
                Node d = Node.of("distinct-from", fields(l).get(i), fields(r).get(i), false);
                acc = acc == null ? d : Node.of("or", acc, d);
            }
            return x.isNot() ? Node.of("not", acc) : acc;
        }
        if (e instanceof IsBooleanExpression x) return Node.of("is-bool", expr(x.getLeftExpression()), x.isTrue(), x.isNot());
        if (e instanceof IsUnknownExpression x) return Node.of("is-null", expr(x.getLeftExpression()), x.isNot());
        if (e instanceof BitwiseAnd x) return bit("and", x);
        if (e instanceof BitwiseOr x) return bit("or", x);
        if (e instanceof Intersects x) {
            Expression r = x.getRightExpression();
            Node xor = bit("xor", x);
            if (r instanceof SignedExpression se && se.getSign() == '-')
                return Node.of("hash-minus", expr(x.getLeftExpression()), expr(se.getExpression()), xor);
            return xor;
        }
        if (e instanceof BitwiseLeftShift x) return bit("shl", x);
        if (e instanceof BitwiseRightShift x) return bit("shr", x);
        if (e instanceof BitwiseXor x) return Node.of("fn", "^", List.of(expr(x.getLeftExpression()), expr(x.getRightExpression())));
        if (e instanceof CollateExpression x) return expr(x.getLeftExpression());
        if (e instanceof TimezoneExpression x) {
            Node acc = expr(x.getLeftExpression());
            for (Expression z : x.getTimezoneExpressions()) acc = Node.of("fn", "timezone", List.of(expr(z), acc));
            return acc;
        }
        if (e instanceof ArrayConstructor x) return Node.of("array", map(x.getExpressions(), y -> expr((Expression) y)));
        if (e instanceof ArrayExpression x) {
            if (x.getStartIndexExpression() != null || x.getStopIndexExpression() != null) throw SqlErr.unsupported("array slices");
            return subscript(expr(x.getObjExpression()), x.getIndexExpression());
        }
        if (e instanceof JsonExpression x) return jsonChain(expr(x.getExpression()), x);
        if (e instanceof JsonOperator x) return jsonOperator(x);
        if (e instanceof Matches x) return Node.of("fn", "@@", List.of(expr(x.getLeftExpression()), expr(x.getRightExpression())));
        if (e instanceof DoubleAnd x) return Node.of("overlap", expr(x.getLeftExpression()), expr(x.getRightExpression()));
        if (e instanceof IntervalExpression x) return intervalExpr(x);
        if (e instanceof LambdaExpression l) {
            List<String> ids = l.getIdentifiers();
            if (ids.size() != 1) throw SqlErr.unsupported("expression: %s", e);
            Node base = Node.of("col", null, ident(ids.get(0)));
            Expression body = l.getExpression();
            if (body instanceof JsonExpression bj) return jsonChain(Node.of("json-op", "->", base, expr(bj.getExpression())), bj);
            return Node.of("json-op", "->", base, expr(body));
        }
        throw SqlErr.unsupported("expression: %s", e);
    }

    // column definitions

    private static boolean specStart(String tok) {
        String u = tok.toUpperCase();
        return Set.of("NOT", "NULL", "PRIMARY", "UNIQUE", "DEFAULT", "CHECK", "CONSTRAINT").contains(u)
            || u.startsWith("GENERATED") || u.startsWith("REFERENCES");
    }

    private static String referenceAction(String s) {
        if (s == null) return "no-action";
        switch (s.toUpperCase().replaceAll("\\s+", " ")) {
            case "NO ACTION": return "no-action";
            case "RESTRICT": return "restrict";
            case "CASCADE": return "cascade";
            case "SET NULL": return "set-null";
            case "SET DEFAULT": return "set-default";
            default: throw SqlErr.unsupported("referential action %s", s);
        }
    }

    private static final Pattern REFERENCES = Pattern.compile("(?is)REFERENCES\\s+((?:\"[^\"]+\"|[\\w$]+)(?:\\.(?:\"[^\"]+\"|[\\w$]+))?)\\s*(?:\\(([^)]*)\\))?((?:\\s+ON\\s+(?:DELETE|UPDATE)\\s+(?:CASCADE|RESTRICT|NO\\s+ACTION|SET\\s+NULL|SET\\s+DEFAULT))*)\\s*");

    private static M columnReference(String tok) {
        Matcher m = REFERENCES.matcher(tok);
        if (!m.matches()) throw SqlErr.unsupported("column constraint: %s", tok);
        String actions = m.group(3);
        Function<String, String> action = kind -> {
            Matcher a = Pattern.compile("(?i)ON\\s+" + kind + "\\s+(CASCADE|RESTRICT|NO\\s+ACTION|SET\\s+NULL|SET\\s+DEFAULT)").matcher(actions);
            return a.find() ? a.group(1) : null;
        };
        return M.of("ref-table", qualifiedIdent(m.group(1)),
            "ref-columns", m.group(2) != null ? map(Arrays.asList(m.group(2).split(",")), c -> ident(c.trim())) : null,
            "on-delete", referenceAction(action.apply("DELETE")),
            "on-update", referenceAction(action.apply("UPDATE")));
    }

    @SuppressWarnings("unchecked")
    private static M columnDef(ColumnDefinition cd) {
        TypeSpec ts = parseType(String.valueOf(cd.getColDataType()));
        M col = M.of("name", ident(cd.getColumnName()), "type", ts.type(), "args", ts.args(), "serial", ts.serial(), "not-null", ts.serial());
        List<String> toks = cd.getColumnSpecs() == null ? List.of() : cd.getColumnSpecs();
        String pending = null;
        int i = 0;
        while (i < toks.size()) {
            String tok = toks.get(i), u = tok.toUpperCase();
            String next = i + 1 < toks.size() ? toks.get(i + 1) : null;
            String name = pending;
            pending = null;
            if (u.equals("CONSTRAINT")) { pending = ident(next); i += 2; continue; }
            if (u.equals("CHECK")) {
                List<M> checks = new ArrayList<>(col.l("checks"));
                checks.add(M.of("expr", expr(parseExpression(next)), "name", name));
                col.put("checks", checks);
                i += 2; continue;
            }
            if (u.startsWith("REFERENCES")) {
                List<M> refs = new ArrayList<>(col.l("references"));
                M r = columnReference(tok);
                if (name != null) r.put("name", name);
                refs.add(r);
                col.put("references", refs);
                i++; continue;
            }
            if (u.equals("NOT")) { col.put("not-null", true); i += "NULL".equalsIgnoreCase(next) ? 2 : 1; continue; }
            if (u.equals("NOT NULL")) { col.put("not-null", true); i++; continue; }
            if (u.equals("NULL")) { i++; continue; }
            if (u.equals("PRIMARY") || u.equals("PRIMARY KEY")) {
                col.put("primary-key", true);
                if (name != null) col.put("pk-name", name);
                i += u.equals("PRIMARY") && "KEY".equalsIgnoreCase(next) ? 2 : 1; continue;
            }
            if (u.equals("UNIQUE")) {
                col.put("unique", true);
                if (name != null) col.put("unique-name", name);
                i++; continue;
            }
            if (u.equals("DEFAULT")) {
                int j = i + 1;
                List<String> dflt = new ArrayList<>();
                while (j < toks.size() && !specStart(toks.get(j))) dflt.add(toks.get(j++));
                col.put("default", expr(parseExpression(String.join(" ", dflt))));
                i = j; continue;
            }
            if (u.equals("GENERATED") && i + 4 < toks.size() && "ALWAYS".equalsIgnoreCase(next) && "AS".equalsIgnoreCase(toks.get(i + 2))
                    && toks.get(i + 3).startsWith("(") && "STORED".equalsIgnoreCase(toks.get(i + 4))) {
                col.put("generated", expr(parseExpression(toks.get(i + 3))));
                i += 5; continue;
            }
            if (u.startsWith("GENERATED ALWAYS AS IDENTITY")) { col.put("identity", "always"); col.put("not-null", true); i++; continue; }
            if (u.startsWith("GENERATED BY DEFAULT AS IDENTITY")) { col.put("identity", "by-default"); col.put("not-null", true); i++; continue; }
            throw SqlErr.unsupported("column constraint: %s", String.join(" ", toks.subList(i, toks.size())));
        }
        return col;
    }

    private static M tableConstraint(Index ix) {
        List<String> cols = map(ix.getColumnsNames(), Parser::ident);
        String name = ix.getName() != null ? ident(ix.getName()) : null;
        String type = ix.getType() != null ? ix.getType().toUpperCase() : null;
        if ("PRIMARY KEY".equals(type)) return M.of("type", "primary-key", "columns", cols, "name", name);
        if ("UNIQUE".equals(type)) return M.of("type", "unique", "columns", cols, "name", name,
            "nulls-not-distinct", ix.toString().toUpperCase().contains("NULLS NOT DISTINCT"));
        if (ix instanceof ForeignKeyIndex fk)
            return M.of("type", "foreign-key", "columns", cols, "name", name, "ref-table", tableName(fk.getTable()),
                "ref-columns", present(fk.getReferencedColumnNames()) ? map(fk.getReferencedColumnNames(), Parser::ident) : null,
                "on-delete", referenceAction(fk.getOnDeleteReferenceOption() != null ? fk.getOnDeleteReferenceOption().toString() : null),
                "on-update", referenceAction(fk.getOnUpdateReferenceOption() != null ? fk.getOnUpdateReferenceOption().toString() : null));
        if (ix instanceof CheckConstraint cc) return M.of("type", "check", "name", name, "expr", expr(cc.getExpression()));
        throw SqlErr.unsupported("table constraint: %s", ix);
    }

    private static M createTable(CreateTable ct) {
        if (ct.getSelect() != null) throw SqlErr.unsupported("CREATE TABLE AS");
        return M.of("op", "create-table", "table", tableName(ct.getTable()), "if-not-exists", ct.isIfNotExists(),
            "columns", map(ct.getColumnDefinitions(), Parser::columnDef),
            "constraints", map(ct.getIndexes(), Parser::tableConstraint));
    }

    private static M dropStatement(Drop d) {
        String type = d.getType().toUpperCase();
        if (!type.equals("TABLE") && !type.equals("VIEW")) throw SqlErr.unsupported("DROP %s", d.getType());
        List<Table> names = present(d.getNames()) ? d.getNames() : List.of(d.getName());
        boolean cascade = d.getParameters() != null && d.getParameters().stream().anyMatch(p -> p.equalsIgnoreCase("cascade"));
        return M.of("op", type.equals("VIEW") ? "drop-view" : "drop-table", "tables", map(names, Parser::tableName),
            "if-exists", d.isIfExists(), "cascade", cascade);
    }

    private static M selectItem(SelectItem<?> si) {
        Expression e = si.getExpression();
        if (e instanceof AllTableColumns atc) {
            // JSqlParser reads RETURNING new.* and old.* as row versions without a table; here they name aliases
            String t = atc.getTable() != null ? atc.getTable().getName() : atc.toString().replaceAll("\\s*\\.\\s*\\*$", "");
            return M.of("kind", "all", "table", ident(t));
        }
        if (e instanceof AllColumns) return M.of("kind", "all");
        return M.of("kind", "expr", "expr", expr(e), "alias", si.getAlias() != null ? ident(si.getAlias().getName()) : null);
    }

    private static List<List<Object>> updateSets(List<UpdateSet> sets) {
        List<List<Object>> out = new ArrayList<>();
        for (UpdateSet us : sets) {
            if (us.getColumns().size() != us.getValues().size()) throw SqlErr.of("42601", "number of columns does not match number of values");
            for (int i = 0; i < us.getColumns().size(); i++)
                out.add(List.of(ident(us.getColumns().get(i).getColumnName()), expr((Expression) us.getValues().get(i))));
        }
        return out;
    }

    private static M onConflict(Insert ins) {
        InsertConflictAction action = ins.getConflictAction();
        if (action == null) return null;
        InsertConflictTarget target = ins.getConflictTarget();
        boolean update = "DO_UPDATE".equals(String.valueOf(action.getConflictActionType()));
        if (update && target == null) throw SqlErr.of("42601", "ON CONFLICT DO UPDATE requires inference specification or constraint name");
        if (target != null && target.getIndexExpression() != null) throw SqlErr.unsupported("ON CONFLICT on an expression");
        M t = null;
        if (target != null) {
            if (target.getConstraintName() != null) t = M.of("constraint", ident(target.getConstraintName()));
            else t = M.of("columns", map(target.getIndexColumnNames(), Parser::ident),
                "where", target.getWhereExpression() != null ? expr(target.getWhereExpression()) : null);
        }
        return M.of("target", t, "action", update ? "update" : "nothing",
            "sets", update ? updateSets(action.getUpdateSets()) : null,
            "where", action.getWhereExpression() != null ? expr(action.getWhereExpression()) : null);
    }

    private static M insert(Insert ins) {
        Select source = ins.getSelect();
        Object src = source instanceof ParenthesedSelect ps ? ps.getSelect() : source;
        M m = M.of("op", "insert", "table", tableName(ins.getTable()),
            "alias", ins.getTable().getAlias() != null ? ident(ins.getTable().getAlias().getName()) : null,
            "on-conflict", onConflict(ins),
            "columns", ins.getColumns() != null ? map(ins.getColumns(), c -> ident(c.getColumnName())) : null,
            "returning", ins.getReturningClause() != null ? map(ins.getReturningClause(), Parser::selectItem) : null);
        if (src instanceof net.sf.jsqlparser.statement.select.Values v) {
            ExpressionList<?> exprs = v.getExpressions();
            List<Object> rows = exprs instanceof ParenthesedExpressionList ? List.of(exprs) : new ArrayList<>(exprs);
            m.put("rows", map(rows, r -> r instanceof ExpressionList<?> el ? map(el, x -> expr((Expression) x)) : List.of(expr((Expression) r))));
        } else m.put("select", query(src));
        m.set("with", withItems(ins.getWithItemsList()));
        return m;
    }

    private static M tableRef(Table t) {
        return M.of("table", tableName(t), "alias", t.getAlias() != null ? ident(t.getAlias().getName()) : null);
    }

    private static M updateStatement(Update u) {
        if (present(u.getStartJoins())) throw SqlErr.unsupported("UPDATE ... JOIN");
        M m = tableRef(u.getTable());
        m.set("with", withItems(u.getWithItemsList()));
        if (u.getFromItem() != null) {
            List<M> joins = new ArrayList<>();
            crossItem(u.getFromItem(), joins);
            if (u.getJoins() != null) for (Join j : u.getJoins()) addJoin(j, joins);
            m.put("joins", joins);
        }
        m.put("op", "update");
        m.put("sets", updateSets(u.getUpdateSets()));
        m.set("where", u.getWhere() != null ? expr(u.getWhere()) : null);
        m.set("returning", u.getReturningClause() != null ? map(u.getReturningClause(), Parser::selectItem) : null);
        return m;
    }

    private static M deleteStatement(Delete d) {
        if (present(d.getTables())) throw SqlErr.unsupported("multi-table DELETE");
        M m = tableRef(d.getTable());
        m.set("with", withItems(d.getWithItemsList()));
        if (present(d.getUsingFromItemList()) || present(d.getJoins())) {
            List<M> joins = new ArrayList<>();
            if (d.getUsingFromItemList() != null) for (FromItem fi : d.getUsingFromItemList()) crossItem(fi, joins);
            if (d.getJoins() != null) for (Join j : d.getJoins()) addJoin(j, joins);
            m.put("joins", joins);
        }
        m.put("op", "delete");
        m.set("where", d.getWhere() != null ? expr(d.getWhere()) : null);
        m.set("returning", d.getReturningClause() != null ? map(d.getReturningClause(), Parser::selectItem) : null);
        return m;
    }

    private static final Pattern TRUNCATE = Pattern.compile("(?is)\\s*truncate\\s+(?:table\\s+)?(?:only\\s+)?(.+?)(?:\\s+(restart|continue)\\s+identity)?(?:\\s+(cascade|restrict))?\\s*;?\\s*");

    private static M truncateStatement(String sql) {
        Matcher m = TRUNCATE.matcher(sql);
        if (!m.matches()) return null;
        return M.of("op", "truncate", "tables", map(Arrays.asList(m.group(1).split(",")), Parser::qualifiedIdent),
            "restart-identity", "restart".equalsIgnoreCase(m.group(2)), "cascade", "cascade".equalsIgnoreCase(m.group(3)));
    }

    /** unnest in FROM reads like a LATERAL subquery over the set returning function;
     *  a single column takes the table alias as its name */
    private static M tableFunction(TableFunction tf, M named) {
        Node f = expr(tf.getFunction());
        if (!f.is("fn") || !"unnest".equals(f.str(0))) throw SqlErr.unsupported("FROM item: %s", tf);
        List<Object> args = (List<Object>) f.get(1);
        String alias = named.s("alias");
        boolean ordinality = tf.getWithClause() != null && "ordinality".equalsIgnoreCase(tf.getWithClause());
        if (!named.has("columns") && alias != null && args.size() == 1) named.put("columns", List.of(alias));
        named.put("alias", alias != null ? alias : "unnest");
        named.put("lateral", true);
        named.put("subquery", M.of("srf", M.of("args", args, "ordinality", ordinality)));
        return named;
    }

    private static M fromItem(FromItem fi) {
        if (fi == null) return null;
        Alias alias = fi.getAlias();
        M named = M.of("alias", alias != null ? ident(alias.getName()) : null);
        if (alias != null && present(alias.getAliasColumns()))
            named.put("columns", map(alias.getAliasColumns(), c -> ident(c.name)));
        if (fi instanceof Table t) {
            named.put("table", tableName(t));
            return named;
        }
        if (fi instanceof LateralSubSelect ls) { named.put("subquery", query(ls.getSelect())); named.put("lateral", true); return named; }
        if (fi instanceof TableFunction tf) return tableFunction(tf, named);
        if (fi instanceof ParenthesedSelect ps) { named.put("subquery", query(ps.getSelect())); return named; }
        if (fi instanceof ParenthesedFromItem pf && !present(pf.getJoins()) && pf.getFromItem() instanceof Select s) {
            named.put("subquery", query(s));
            return named;
        }
        throw SqlErr.unsupported("FROM item: %s", fi);
    }

    private static boolean isJoinGroup(FromItem fi) {
        return fi instanceof ParenthesedFromItem pf && present(pf.getJoins()) && pf.getAlias() == null;
    }

    /** FROM item fi, adding the joins it is made of to joins. joins associate left to right,
     *  so a leading parenthesized join, (a JOIN b ON x) JOIN c, reads as a JOIN b ON x JOIN c */
    private static M leadingItem(FromItem fi, List<M> joins) {
        if (!isJoinGroup(fi)) return fromItem(fi);
        ParenthesedFromItem pf = (ParenthesedFromItem) fi;
        M first = leadingItem(pf.getFromItem(), joins);
        for (Join j : pf.getJoins()) addJoin(j, joins);
        return first;
    }

    private static void crossItem(FromItem fi, List<M> joins) {
        List<M> group = new ArrayList<>();
        joins.add(M.of("kind", "cross", "item", leadingItem(fi, group)));
        joins.addAll(group);
    }

    private static boolean plainInner(M join) {
        return Set.of("inner", "cross").contains(join.s("kind")) && !join.b("natural") && join.get("using") == null;
    }

    /** adds join j to joins. inner joins associate either way, so a JOIN (b JOIN c ON x) ON y,
     *  of inner joins only, reads as a CROSS JOIN b JOIN c ON x AND y. with an outer join the
     *  grouping changes the result, which pg-tester does not support */
    private static void addJoin(Join j, List<M> joins) {
        if (!isJoinGroup(j.getRightItem())) { joins.add(joinItem(j, fromItem(j.getRightItem()))); return; }
        List<M> group = new ArrayList<>();
        M first = leadingItem(j.getRightItem(), group);
        M outer = joinItem(j, first);
        if (!plainInner(outer) || !group.stream().allMatch(Parser::plainInner))
            throw SqlErr.unsupported("FROM item: %s", j.getRightItem());
        joins.add(M.of("kind", "cross", "item", first));
        joins.addAll(group);
        M last = group.get(group.size() - 1);
        Node on = (Node) outer.get("on");
        if (on != null) {
            last.put("on", last.get("on") == null ? on : Node.of("and", last.get("on"), on));
            last.put("kind", "inner");
        }
    }

    private static M joinItem(Join j, M item) {
        String kind = j.isCross() || j.isSimple() ? "cross" : j.isFull() ? "full" : j.isLeft() ? "left" : j.isRight() ? "right" : "inner";
        Node on = null;
        if (present(j.getOnExpressions())) for (Expression e : j.getOnExpressions()) on = on == null ? expr(e) : Node.of("and", on, expr(e));
        return M.of("kind", kind, "natural", j.isNatural(), "item", item, "on", on,
            "using", present(j.getUsingColumns()) ? map(j.getUsingColumns(), c -> ident(c.getColumnName())) : null);
    }

    /** a row (a, b) sorts element by element, so it orders like its elements listed in
     *  turn. NULLS FIRST/LAST would apply to the row as a whole, which is never null, and
     *  null elements sort last ascending and first descending, as each element does by default */
    static List<M> orderItems(List<OrderByElement> os) {
        List<M> out = new ArrayList<>();
        if (os == null) return out;
        for (OrderByElement o : os) {
            M item = orderItem(o);
            Node e = (Node) item.get("expr");
            if (isRow(e)) for (Object x : (List<?>) e.get(0)) out.add(M.of("expr", x, "asc", o.isAsc(), "nulls", null));
            else out.add(item);
        }
        return out;
    }

    /** a row (a, b) groups like its elements listed in turn */
    static List<Node> rowElements(List<Node> es) {
        List<Node> out = new ArrayList<>();
        for (Node e : es) if (isRow(e)) for (Object x : (List<?>) e.get(0)) out.add((Node) x); else out.add(e);
        return out;
    }

    static M orderItem(OrderByElement o) {
        String nulls = o.getNullOrdering() == OrderByElement.NullOrdering.NULLS_FIRST ? "first"
            : o.getNullOrdering() == OrderByElement.NullOrdering.NULLS_LAST ? "last" : null;
        return M.of("expr", expr(o.getExpression()), "asc", o.isAsc(), "nulls", nulls);
    }

    private static M plainSelect(PlainSelect ps) {
        if (ps.getGroupBy() != null && present(ps.getGroupBy().getGroupingSets())) throw SqlErr.unsupported("GROUPING SETS");
        M m = M.of("op", "select", "with", withItems(ps.getWithItemsList()));
        if (ps.getForMode() != null)
            m.put("lock", M.of("mode", String.valueOf(ps.getForMode()).toLowerCase().replace('_', '-'), "skip-locked", ps.isSkipLocked(), "nowait", ps.isNoWait()));
        m.put("distinct", ps.getDistinct() != null);
        if (ps.getDistinct() != null && ps.getDistinct().getOnSelectItems() != null)
            m.put("distinct-on", rowElements(map(ps.getDistinct().getOnSelectItems(), si -> expr(si.getExpression()))));
        if (ps.getGroupBy() != null && ps.getGroupBy().getGroupByExpressionList() != null)
            m.put("group-by", map(ps.getGroupBy().getGroupByExpressionList(), x -> expr((Expression) x)));
        m.set("having", ps.getHaving() != null ? expr(ps.getHaving()) : null);
        m.put("items", map(ps.getSelectItems(), Parser::selectItem));
        List<M> joins = new ArrayList<>();
        m.set("from", ps.getFromItem() != null ? leadingItem(ps.getFromItem(), joins) : null);
        if (ps.getJoins() != null) for (Join j : ps.getJoins()) addJoin(j, joins);
        m.put("joins", joins);
        m.set("where", ps.getWhere() != null ? expr(ps.getWhere()) : null);
        m.put("order-by", orderItems(ps.getOrderByElements()));
        M windows = new M();
        if (ps.getWindowDefinitions() != null)
            for (WindowDefinition d : ps.getWindowDefinitions())
                windows.put(ident(d.getWindowName()), windowSpec(d.getPartitionExpressionList(), d.getOrderByElements(), d.getWindowElement()));
        m.put("windows", windows);
        m.set("limit", ps.getLimit() != null && ps.getLimit().getRowCount() != null ? expr(ps.getLimit().getRowCount()) : null);
        m.set("offset", ps.getOffset() != null ? expr(ps.getOffset().getOffset()) : null);
        return m;
    }

    private static M statementData(Statement st) {
        if (st instanceof CreateTable ct) return createTable(ct);
        if (st instanceof Drop d) return dropStatement(d);
        if (st instanceof Insert i) return insert(i);
        if (st instanceof Select s) return query(s);
        if (st instanceof Update u) return updateStatement(u);
        if (st instanceof Delete d) return deleteStatement(d);
        throw SqlErr.unsupported("statement: %s", st.getClass().getSimpleName());
    }

    static M subQuery(String sql) {
        Statement st;
        try { st = CCJSqlParserUtil.parse(sql); } catch (JSQLParserException e) { throw syntaxError(e); }
        if (!(st instanceof Select)) throw SqlErr.of("42601", "syntax error at or near \"%s\"", sql.trim().split("\\s+")[0]);
        return statementData(st);
    }

    // parameters

    private static int paramCount(Object data) {
        int[] n = {0};
        walk(data, x -> { if (x instanceof Node nd && nd.is("param")) n[0] = Math.max(n[0], (Integer) nd.a[0]); });
        return n[0];
    }

    @SuppressWarnings("unchecked")
    static void walk(Object x, java.util.function.Consumer<Object> f) {
        f.accept(x);
        if (x instanceof Node n) for (Object a : n.a) walk(a, f);
        else if (x instanceof Map<?, ?> m) for (Object v : m.values()) walk(v, f);
        else if (x instanceof List<?> l) for (Object v : l) walk(v, f);
    }

    @SuppressWarnings("unchecked")
    static Object transform(Object x, Function<Object, Object> f) {
        Object y;
        if (x instanceof Node n) {
            Object[] a = new Object[n.a.length];
            for (int i = 0; i < a.length; i++) a[i] = transform(n.a[i], f);
            y = new Node(n.op, a);
        } else if (x instanceof M m) {
            M out = new M();
            for (Map.Entry<String, Object> e : m.entrySet()) out.put(e.getKey(), transform(e.getValue(), f));
            y = out;
        } else if (x instanceof List<?> l) {
            List<Object> out = new ArrayList<>(l.size());
            for (Object v : l) out.add(transform(v, f));
            y = out;
        } else y = x;
        return f.apply(y);
    }

    // statement splitting

    public static List<String> splitStatements(String sql) { return splitStatements(sql, null); }

    /** sql's statements. starts, when given, receives the offset in sql where each begins */
    static List<String> splitStatements(String sql, List<Integer> starts) {
        int n = sql.length();
        List<String> out = new ArrayList<>();
        StringBuilder sb = new StringBuilder();
        int[] start = {-1};
        Runnable flush = () -> {
            String stmt = sb.toString().trim();
            if (!stmt.isBlank()) { out.add(stmt); if (starts != null) starts.add(start[0]); }
            sb.setLength(0);
            start[0] = -1;
        };
        int i = 0;
        while (i < n) {
            char c = sql.charAt(i);
            if (c == ';') { flush.run(); i++; continue; }
            boolean comment = i + 1 < n && ((c == '-' && sql.charAt(i + 1) == '-') || (c == '/' && sql.charAt(i + 1) == '*'));
            if (start[0] < 0 && !comment && !Character.isWhitespace(c)) start[0] = i;
            if (c == '?' && i + 1 < n && sql.charAt(i + 1) == '?') { sb.append('?'); i += 2; continue; }
            if (c == '\'' || c == '"') {
                boolean escapes = c == '\'' && i > 0 && (sql.charAt(i - 1) == 'e' || sql.charAt(i - 1) == 'E')
                    && !(i >= 2 && Character.isLetterOrDigit(sql.charAt(i - 2)));
                int j = i + 1;
                int end;
                while (true) {
                    if (j >= n) { end = n; break; }
                    char d = sql.charAt(j);
                    if (escapes && d == '\\') { j += 2; continue; }
                    if (d == c && j + 1 < n && sql.charAt(j + 1) == c) { j += 2; continue; }
                    if (d == c) { end = j + 1; break; }
                    j++;
                }
                sb.append(sql, i, Math.min(end, n));
                i = end;
                continue;
            }
            if (c == '-' && i + 1 < n && sql.charAt(i + 1) == '-') {
                int e = sql.indexOf('\n', i);
                i = e < 0 ? n : e;
                continue;
            }
            if (c == '/' && i + 1 < n && sql.charAt(i + 1) == '*') {
                int e = sql.indexOf("*/", i + 2);
                i = e < 0 ? n : e + 2;
                continue;
            }
            if (c == '$') {
                Matcher m = Pattern.compile("^\\$[A-Za-z_]*\\$").matcher(sql.substring(i));
                if (m.find()) {
                    String tag = m.group();
                    int close = sql.indexOf(tag, i + tag.length());
                    int end = close < 0 ? n : close + tag.length();
                    sb.append(sql, i, end);
                    i = end;
                    continue;
                }
            }
            // jsqlparser reads blank lines as a statement separator, so runs of
            // whitespace outside quotes collapse to their first character
            if (Character.isWhitespace(c) && sb.length() > 0 && Character.isWhitespace(sb.charAt(sb.length() - 1))) { i++; continue; }
            sb.append(c);
            i++;
        }
        flush.run();
        return out;
    }

    // hand parsed statements

    private static final List<Map.Entry<Pattern, Function<Matcher, M>>> CONTROL = List.of(
        Map.entry(Pattern.compile("(?is)(begin|start\\s+transaction)(\\s+(work|transaction))?(\\s+.*)?"), m -> M.of("op", "begin")),
        Map.entry(Pattern.compile("(?is)(commit|end)(\\s+(work|transaction))?(\\s+and\\s+no\\s+chain)?"), m -> M.of("op", "commit")),
        Map.entry(Pattern.compile("(?is)(rollback|abort)(\\s+(work|transaction))?(\\s+and\\s+no\\s+chain)?"), m -> M.of("op", "rollback")),
        Map.entry(Pattern.compile("(?is)rollback(\\s+(work|transaction))?\\s+to(\\s+savepoint)?\\s+(\\S+)"), m -> M.of("op", "rollback-to", "name", ident(m.group(4)))),
        Map.entry(Pattern.compile("(?is)savepoint\\s+(\\S+)"), m -> M.of("op", "savepoint", "name", ident(m.group(1)))),
        Map.entry(Pattern.compile("(?is)release(\\s+savepoint)?\\s+(\\S+)"), m -> M.of("op", "release", "name", ident(m.group(2)))),
        Map.entry(Pattern.compile("(?is)set\\s+(?:(session|local)\\s+)?search_path\\s*(?:to|=)\\s*(.+)"),
            m -> M.of("op", "set-path", "local", "local".equalsIgnoreCase(m.group(1)), "path", pathList(m.group(2)))),
        Map.entry(Pattern.compile("(?is)set\\s+(?:(session|local)\\s+)?schema\\s+(.+)"),
            m -> M.of("op", "set-path", "local", "local".equalsIgnoreCase(m.group(1)), "path", pathList(m.group(2)))),
        Map.entry(Pattern.compile("(?is)(?:reset\\s+(?:search_path|all)|discard\\s+all)"), m -> M.of("op", "set-path", "local", false)),
        Map.entry(Pattern.compile("(?is)(set|reset|discard)\\s+.*"), m -> M.of("op", "set")));

    /** the schemas of a search_path value, null for DEFAULT. quoted strings are names as written */
    private static List<String> pathList(String v) {
        List<String> items = new ArrayList<>();
        Matcher m = Pattern.compile("'(?:[^']|'')*'|\"(?:[^\"]|\"\")*\"|[^,\\s]+").matcher(v.trim());
        while (m.find()) items.add(m.group());
        if (items.size() == 1 && items.get(0).equalsIgnoreCase("default")) return null;
        List<String> out = new ArrayList<>();
        for (String i : items) out.add(i.startsWith("'") ? i.substring(1, i.length() - 1).replace("''", "'") : ident(i));
        return out;
    }

    private static String trimSemicolon(String sql) { return sql.replaceAll(";\\s*$", "").trim(); }

    private static M matchFirst(List<Map.Entry<Pattern, Function<Matcher, M>>> patterns, String sql) {
        for (Map.Entry<Pattern, Function<Matcher, M>> p : patterns) {
            Matcher m = p.getKey().matcher(sql);
            if (m.matches()) return p.getValue().apply(m);
        }
        return null;
    }

    // a name never ends inside an identifier, so "daas (" cannot be read as "da" then "as ("
    private static final String NAME_RE = "((?:\"[^\"]+\"|[\\w$]+)(?:\\.(?:\"[^\"]+\"|[\\w$]+))?)(?![\\w$])";

    private static M sequenceOptions(String s) {
        M opts = new M();
        List<String> toks = new ArrayList<>();
        Matcher tm = Pattern.compile("-?\\d+|\"[^\"]+\"|[\\w.]+").matcher(s == null ? "" : s);
        while (tm.find()) toks.add(tm.group().toLowerCase());
        int i = 0;
        while (i < toks.size()) {
            String t = toks.get(i);
            String n1 = i + 1 < toks.size() ? toks.get(i + 1) : null;
            switch (t) {
                case "as" -> { opts.put("type", n1); i += 2; }
                case "increment" -> {
                    if ("by".equals(n1)) i++;
                    opts.put("increment", Long.parseLong(toks.get(i + 1))); i += 2;
                }
                case "minvalue" -> { opts.put("min", Long.parseLong(n1)); i += 2; }
                case "maxvalue" -> { opts.put("max", Long.parseLong(n1)); i += 2; }
                case "start" -> {
                    if ("with".equals(n1)) i++;
                    opts.put("start", Long.parseLong(toks.get(i + 1))); i += 2;
                }
                case "restart" -> {
                    if ("with".equals(n1)) i++;
                    String v = i + 1 < toks.size() ? toks.get(i + 1) : null;
                    if (v != null && v.matches("-?\\d+")) { opts.put("restart", Long.parseLong(v)); i += 2; }
                    else { opts.put("restart", "start"); i += 1; }
                }
                case "cache" -> i += 2;
                case "cycle" -> { opts.put("cycle", true); i++; }
                case "owned" -> i += 3;
                case "no" -> {
                    if ("minvalue".equals(n1)) opts.put("min", Sentinel.NONE);
                    else if ("maxvalue".equals(n1)) opts.put("max", Sentinel.NONE);
                    else if ("cycle".equals(n1)) opts.put("cycle", false);
                    else throw SqlErr.of("42601", "syntax error at or near \"%s\"", t);
                    i += 2;
                }
                default -> throw SqlErr.of("42601", "syntax error at or near \"%s\"", t);
            }
        }
        return opts;
    }

    /** an explicit NO MINVALUE / NO MAXVALUE */
    public enum Sentinel { NONE }

    private static List<String> enumLabels(String s) {
        List<String> labels = new ArrayList<>();
        Matcher m = Pattern.compile("'((?:[^']|'')*)'\\s*(?:,|$)").matcher(s);
        int end = 0;
        while (m.find()) {
            if (!s.substring(end, m.start()).trim().isEmpty())
                throw SqlErr.of("42601", "syntax error in enum label list");
            labels.add(m.group(1).replace("''", "'"));
            end = m.end();
        }
        if (end != s.length() || !labels.isEmpty() && s.stripTrailing().endsWith(","))
            throw SqlErr.of("42601", "syntax error in enum label list");
        return labels;
    }

    private static List<String> namesList(String names) {
        return map(Arrays.asList(names.split(",")), Parser::qualifiedIdent);
    }

    private static List<String> columnsList(String cols) {
        if (cols == null || cols.trim().isEmpty()) return null;
        return map(Arrays.asList(cols.trim().split("\\s*,\\s*")), Parser::ident);
    }

    private static final List<Map.Entry<Pattern, Function<Matcher, M>>> DDL = List.of(
        Map.entry(Pattern.compile("(?is)create\\s+materialized\\s+view\\s+(if\\s+not\\s+exists\\s+)?" + NAME_RE
                + "\\s*(?:\\(([^()]*)\\)\\s*)?(?:using\\s+\\w+\\s+)?(?:with\\s*\\([^)]*\\)\\s*)?(?:tablespace\\s+\\S+\\s+)?"
                + "as\\s+(.+?)(?:\\s+with\\s+(no\\s+)?data)?"),
            m -> M.of("op", "create-table-as", "table", qualifiedIdent(m.group(2)), "if-not-exists", m.group(1) != null,
                "columns", columnsList(m.group(3)), "query", subQuery(m.group(4)), "with-data", m.group(5) == null, "matview", true)),
        Map.entry(Pattern.compile("(?is)refresh\\s+materialized\\s+view\\s+(?:concurrently\\s+)?" + NAME_RE + "(?:\\s+with\\s+(no\\s+)?data)?"),
            m -> M.of("op", "refresh-matview", "table", qualifiedIdent(m.group(1)), "with-data", m.group(2) == null)),
        Map.entry(Pattern.compile("(?is)drop\\s+materialized\\s+view\\s+(if\\s+exists\\s+)?(.+?)(?:\\s+(cascade|restrict))?"),
            m -> M.of("op", "drop-table", "tables", namesList(m.group(2)), "if-exists", m.group(1) != null, "cascade", "cascade".equalsIgnoreCase(m.group(3)))),
        Map.entry(Pattern.compile("(?is)show\\s+search_path"), m -> M.of("op", "show", "name", "search_path")),
        Map.entry(Pattern.compile("(?is)alter\\s+(table|sequence|view|type)\\s+(if\\s+exists\\s+)?" + NAME_RE + "\\s+set\\s+schema\\s+" + NAME_RE),
            m -> M.of("op", "set-schema", "kind", m.group(1).toLowerCase(), "name", qualifiedIdent(m.group(3)), "if-exists", m.group(2) != null,
                "schema", ident(m.group(4)))),
        Map.entry(Pattern.compile("(?is)drop\\s+schema\\s+(if\\s+exists\\s+)?(.+?)(?:\\s+(cascade|restrict))?"),
            m -> M.of("op", "drop-schema", "names", map(Arrays.asList(m.group(2).split(",")), n -> ident(n.trim())),
                "if-exists", m.group(1) != null, "cascade", "cascade".equalsIgnoreCase(m.group(3)))),
        Map.entry(Pattern.compile("(?is)alter\\s+schema\\s+" + NAME_RE + "\\s+rename\\s+to\\s+" + NAME_RE),
            m -> M.of("op", "rename-schema", "name", ident(m.group(1)), "to", ident(m.group(2)))),
        Map.entry(Pattern.compile("(?is)create\\s+(?:temp(?:orary)?\\s+|unlogged\\s+)?sequence\\s+(if\\s+not\\s+exists\\s+)?" + NAME_RE + "(.*)"),
            m -> M.of("op", "create-sequence", "name", qualifiedIdent(m.group(2)), "if-not-exists", m.group(1) != null, "options", sequenceOptions(m.group(3)))),
        Map.entry(Pattern.compile("(?is)alter\\s+sequence\\s+(if\\s+exists\\s+)?" + NAME_RE + "(.*)"),
            m -> M.of("op", "alter-sequence", "name", qualifiedIdent(m.group(2)), "if-exists", m.group(1) != null, "options", sequenceOptions(m.group(3)))),
        Map.entry(Pattern.compile("(?is)create\\s+type\\s+" + NAME_RE + "\\s+as\\s+enum\\s*\\((.*)\\)"),
            m -> M.of("op", "create-type", "name", qualifiedIdent(m.group(1)), "labels", enumLabels(m.group(2)))),
        Map.entry(Pattern.compile("(?is)alter\\s+type\\s+" + NAME_RE + "\\s+add\\s+value\\s+(if\\s+not\\s+exists\\s+)?'((?:[^']|'')*)'(?:\\s+(before|after)\\s+'((?:[^']|'')*)')?"),
            m -> M.of("op", "alter-type", "name", qualifiedIdent(m.group(1)), "if-not-exists", m.group(2) != null, "label", m.group(3).replace("''", "'"),
                "position", m.group(4) != null ? m.group(4).toLowerCase() : null, "neighbor", m.group(5) != null ? m.group(5).replace("''", "'") : null)),
        Map.entry(Pattern.compile("(?is)alter\\s+type\\s+" + NAME_RE + "\\s+rename\\s+value\\s+'((?:[^']|'')*)'\\s+to\\s+'((?:[^']|'')*)'"),
            m -> M.of("op", "rename-enum-value", "name", qualifiedIdent(m.group(1)), "from", m.group(2).replace("''", "'"), "to", m.group(3).replace("''", "'"))),
        Map.entry(Pattern.compile("(?is)create\\s+(?:(?:temp|temporary|unlogged)\\s+)?table\\s+(if\\s+not\\s+exists\\s+)?" + NAME_RE
                + "\\s*(?:\\(([^()]*)\\)\\s*)?as\\s+((?:select|with|values|table)\\b.*?|\\(.*?)(?:\\s+with\\s+(no\\s+)?data)?"),
            m -> M.of("op", "create-table-as", "table", qualifiedIdent(m.group(2)), "if-not-exists", m.group(1) != null,
                "columns", columnsList(m.group(3)), "query", subQuery(m.group(4)), "with-data", m.group(5) == null)),
        Map.entry(Pattern.compile("(?is)create\\s+(or\\s+replace\\s+)?(?:(?:temp|temporary)\\s+)?view\\s+" + NAME_RE
                + "\\s*(?:\\(([^()]*)\\)\\s*)?as\\s+(.+?)(?:\\s+with\\s+(?:(?:local|cascaded)\\s+)?check\\s+option)?"),
            m -> M.of("op", "create-view", "name", qualifiedIdent(m.group(2)), "replace", m.group(1) != null,
                "columns", columnsList(m.group(3)), "query", subQuery(m.group(4)))),
        Map.entry(Pattern.compile("(?is)drop\\s+type\\s+(if\\s+exists\\s+)?(.+?)(?:\\s+(cascade|restrict))?"),
            m -> M.of("op", "drop-type", "names", namesList(m.group(2)), "if-exists", m.group(1) != null, "cascade", "cascade".equalsIgnoreCase(m.group(3)))),
        Map.entry(Pattern.compile("(?is)drop\\s+index\\s+(?:concurrently\\s+)?(if\\s+exists\\s+)?(.+?)(?:\\s+(cascade|restrict))?"),
            m -> M.of("op", "drop-index", "names", namesList(m.group(2)), "if-exists", m.group(1) != null, "cascade", "cascade".equalsIgnoreCase(m.group(3)))),
        Map.entry(Pattern.compile("(?is)drop\\s+sequence\\s+(if\\s+exists\\s+)?(.+?)(?:\\s+(cascade|restrict))?"),
            m -> M.of("op", "drop-sequence", "names", namesList(m.group(2)), "if-exists", m.group(1) != null, "cascade", "cascade".equalsIgnoreCase(m.group(3)))));

    static List<String> topLevelSplit(String s) {
        List<String> out = new ArrayList<>();
        int depth = 0, start = 0;
        char quote = 0;
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            if (quote != 0) { if (c == quote) quote = 0; continue; }
            if (c == '\'' || c == '"') quote = c;
            else if (c == '(') depth++;
            else if (c == ')') depth--;
            else if (c == ',' && depth == 0) { out.add(s.substring(start, i)); start = i + 1; }
        }
        out.add(s.substring(start));
        return out;
    }

    private static int closingParen(String s, int open) {
        int depth = 1;
        char quote = 0;
        for (int i = open + 1; i < s.length(); i++) {
            char c = s.charAt(i);
            if (quote != 0) { if (c == quote) quote = 0; continue; }
            if (c == '\'' || c == '"') quote = c;
            else if (c == '(') depth++;
            else if (c == ')') { if (depth == 1) return i; depth--; }
        }
        return -1;
    }

    private static M indexElement(String s0) {
        String s = s0.trim().replaceAll("(?i)\\s+nulls\\s+(first|last)$", "").replaceAll("(?i)\\s+(asc|desc)$", "")
            .replaceAll("(?i)\\s+collate\\s+\\S+$", "").replaceAll("(?i)\\s+[a-z_]+_ops$", "");
        if (s.matches("(?i)\"[^\"]+\"|[a-z_][\\w$]*")) return M.of("column", ident(s));
        return M.of("expr", expr(parseExpression(s)));
    }

    private static final Pattern CREATE_INDEX = Pattern.compile("(?is)create\\s+(unique\\s+)?index\\s+(?:concurrently\\s+)?(if\\s+not\\s+exists\\s+)?"
        + "(?:" + NAME_RE + "\\s+)?on\\s+(?:only\\s+)?" + NAME_RE + "\\s*(?:using\\s+\\w+\\s*)?(\\(.*)");

    private static M createIndex(String sql) {
        Matcher m = CREATE_INDEX.matcher(sql);
        if (!m.matches()) return null;
        String rest = m.group(5);
        int close = closingParen(rest, 0);
        if (close < 0) throw SqlErr.of("42601", "syntax error at end of input");
        String tail = rest.substring(close + 1).trim();
        tail = tail.replaceAll("(?is)^include\\s*\\([^)]*\\)\\s*", "");
        Matcher nd = Pattern.compile("(?is)^nulls\\s+(not\\s+)?distinct\\s*").matcher(tail);
        boolean nullsNotDistinct = false;
        if (nd.lookingAt()) { nullsNotDistinct = nd.group(1) != null; tail = tail.substring(nd.end()); }
        tail = tail.replaceAll("(?is)^with\\s*\\([^)]*\\)\\s*", "");
        Matcher w = Pattern.compile("(?is)where\\s+(.+)").matcher(tail);
        String where = w.matches() ? w.group(1) : null;
        if (!tail.isEmpty() && where == null) throw SqlErr.of("42601", "syntax error at or near \"%s\"", tail.split("\\s+")[0]);
        return M.of("op", "create-index", "name", m.group(3) != null ? qualifiedIdent(m.group(3)) : null, "table", qualifiedIdent(m.group(4)),
            "unique", m.group(1) != null, "if-not-exists", m.group(2) != null, "nulls-not-distinct", nullsNotDistinct,
            "elements", map(topLevelSplit(rest.substring(1, close)), Parser::indexElement),
            "where", where != null ? expr(parseExpression(where)) : null);
    }

    private static M tableFragment(String s) {
        try { return statementData(CCJSqlParserUtil.parse("create table x__ (" + s + ")")); }
        catch (JSQLParserException e) { throw syntaxError(e); }
    }

    private static M alterAction(String s0) {
        String s = s0.trim();
        Matcher m;
        if ((m = Pattern.compile("(?is)add\\s+((?:constraint\\s+|primary\\s+key|unique\\s*\\(|foreign\\s+key|check\\s*\\().*)").matcher(s)).matches())
            return M.of("action", "add-constraint", "constraint", tableFragment("x__ int, " + m.group(1)).<M>l("constraints").get(0));
        if ((m = Pattern.compile("(?is)add\\s+(?:column\\s+)?(if\\s+not\\s+exists\\s+)?(.*)").matcher(s)).matches())
            return M.of("action", "add-column", "if-not-exists", m.group(1) != null, "column", tableFragment(m.group(2)).<M>l("columns").get(0));
        if ((m = Pattern.compile("(?is)drop\\s+constraint\\s+(if\\s+exists\\s+)?(\\S+)(?:\\s+(cascade|restrict))?").matcher(s)).matches())
            return M.of("action", "drop-constraint", "name", ident(m.group(2)), "if-exists", m.group(1) != null, "cascade", "cascade".equalsIgnoreCase(m.group(3)));
        if ((m = Pattern.compile("(?is)drop\\s+(?:column\\s+)?(if\\s+exists\\s+)?(\\S+)(?:\\s+(cascade|restrict))?").matcher(s)).matches())
            return M.of("action", "drop-column", "column", ident(m.group(2)), "if-exists", m.group(1) != null, "cascade", "cascade".equalsIgnoreCase(m.group(3)));
        if ((m = Pattern.compile("(?is)rename\\s+constraint\\s+(\\S+)\\s+to\\s+(\\S+)").matcher(s)).matches())
            return M.of("action", "rename-constraint", "from", ident(m.group(1)), "to", ident(m.group(2)));
        if ((m = Pattern.compile("(?is)rename\\s+to\\s+(\\S+)").matcher(s)).matches())
            return M.of("action", "rename-table", "to", qualifiedIdent(m.group(1)));
        if ((m = Pattern.compile("(?is)rename\\s+(?:column\\s+)?(\\S+)\\s+to\\s+(\\S+)").matcher(s)).matches())
            return M.of("action", "rename-column", "from", ident(m.group(1)), "to", ident(m.group(2)));
        if ((m = Pattern.compile("(?is)alter\\s+(?:column\\s+)?(\\S+)\\s+(?:set\\s+data\\s+)?type\\s+(.+?)(?:\\s+using\\s+(.+))?").matcher(s)).matches()) {
            TypeSpec ts = parseType(m.group(2));
            return M.of("action", "alter-type", "column", ident(m.group(1)), "type", ts.type(), "args", ts.args(),
                "using", m.group(3) != null ? expr(parseExpression(m.group(3))) : null);
        }
        if ((m = Pattern.compile("(?is)alter\\s+(?:column\\s+)?(\\S+)\\s+set\\s+default\\s+(.+)").matcher(s)).matches())
            return M.of("action", "set-default", "column", ident(m.group(1)), "default", expr(parseExpression(m.group(2))));
        if ((m = Pattern.compile("(?is)alter\\s+(?:column\\s+)?(\\S+)\\s+drop\\s+default").matcher(s)).matches())
            return M.of("action", "set-default", "column", ident(m.group(1)), "drop-default", true);
        if ((m = Pattern.compile("(?is)alter\\s+(?:column\\s+)?(\\S+)\\s+(set|drop)\\s+not\\s+null").matcher(s)).matches())
            return M.of("action", "not-null", "column", ident(m.group(1)), "not-null", m.group(2).equalsIgnoreCase("set"));
        if ((m = Pattern.compile("(?is)attach\\s+partition\\s+" + NAME_RE + "\\s+(for\\s+values\\s+.+|default)").matcher(s)).matches())
            return M.of("action", "attach-partition", "child", qualifiedIdent(m.group(1)), "bound", partitionBound(m.group(2)));
        if (s.matches("(?is)replica\\s+identity\\s+(?:default|full|nothing|using\\s+index\\s+\\S+)"))
            return M.of("action", "replica-identity");
        throw SqlErr.unsupported("ALTER TABLE action: %s", s);
    }

    private static final Pattern ALTER_TABLE = Pattern.compile("(?is)alter\\s+table\\s+(if\\s+exists\\s+)?(?:only\\s+)?" + NAME_RE + "\\s+(.*)");

    private static M alterTable(String sql) {
        Matcher m = ALTER_TABLE.matcher(sql);
        if (!m.matches()) return null;
        return M.of("op", "alter-table", "table", qualifiedIdent(m.group(2)), "if-exists", m.group(1) != null,
            "actions", map(topLevelSplit(m.group(3)), Parser::alterAction));
    }

    /** splits CREATE SCHEMA's element list before each top level CREATE or GRANT */
    private static List<String> schemaElements(String s) {
        List<Integer> starts = new ArrayList<>();
        int depth = 0;
        char quote = 0;
        Pattern kw = Pattern.compile("(?i)^(create|grant)\\b");
        for (int i = 0; i < s.length(); i++) {
            char c = s.charAt(i);
            if (quote != 0) { if (c == quote) quote = 0; continue; }
            if (c == '\'' || c == '"') quote = c;
            else if (c == '(') depth++;
            else if (c == ')') depth--;
            else if (depth == 0 && (i == 0 || Character.isWhitespace(s.charAt(i - 1))) && kw.matcher(s.substring(i)).find()) starts.add(i);
        }
        starts.add(s.length());
        List<String> out = new ArrayList<>();
        for (int i = 0; i + 1 < starts.size(); i++) out.add(s.substring(starts.get(i), starts.get(i + 1)).trim());
        return out;
    }

    private static M createSchema(String sql) {
        Matcher m = Pattern.compile("(?is)create\\s+schema\\s+(if\\s+not\\s+exists\\s+)?(.*)").matcher(sql);
        if (!m.matches()) return null;
        Matcher b = Pattern.compile("(?is)(?:(?!authorization\\s)" + NAME_RE + ")?\\s*(?:authorization\\s+(\\S+))?\\s*(.*)").matcher(m.group(2));
        b.matches();
        String schema = ident(b.group(1) != null ? b.group(1) : b.group(2));
        String elements = b.group(3);
        List<M> parsed = null;
        if (!elements.isBlank()) {
            if (!Pattern.compile("(?i)^(create|grant)\\b").matcher(elements).find())
                throw SqlErr.of("42601", "syntax error at or near \"%s\"", elements.split("\\s+")[0]);
            parsed = new ArrayList<>();
            for (String e : schemaElements(elements)) {
                if (Pattern.compile("(?i)^grant\\b").matcher(e).find()) throw SqlErr.unsupported("GRANT");
                parsed.add(parseOne(e));
            }
        }
        if (schema == null) throw SqlErr.of("42601", "syntax error at end of input");
        return M.of("op", "create-schema", "name", schema, "if-not-exists", m.group(1) != null, "elements", parsed);
    }

    /** an expression written in sql */
    static Node expression(String s) { return expr(parseExpression(s)); }

    // partitions

    private static final Pattern PARTITION_BY = Pattern.compile("(?is)\\s*partition\\s+by\\s+(list|range|hash)\\s*\\((.*)\\)\\s*");
    private static final Pattern TABLE_START = Pattern.compile("(?is)\\s*create\\s+(?:unlogged\\s+)?table\\s+(?:if\\s+not\\s+exists\\s+)?" + NAME_RE + "\\s*\\(");

    /** the partitioning of PARTITION BY strategy (key, ...): the key's parts as written */
    private static M partitionBy(String strategy, String key) {
        if (strategy.equalsIgnoreCase("hash")) throw SqlErr.unsupported("PARTITION BY HASH");
        return M.of("strategy", strategy.toLowerCase(), "key", map(topLevelSplit(key), String::trim));
    }

    /** CREATE TABLE t (...) PARTITION BY ..., which JSqlParser reads without its PARTITION BY */
    private static M partitionedTable(String sql) {
        Matcher m = TABLE_START.matcher(sql);
        if (!m.lookingAt()) return null;
        int close = closingParen(sql, m.end() - 1);
        if (close < 0) return null;
        Matcher p = PARTITION_BY.matcher(sql.substring(close + 1));
        if (!p.matches()) return null;
        M t;
        try { t = statementData(CCJSqlParserUtil.parse(sql.substring(0, close + 1))); } catch (JSQLParserException e) { throw syntaxError(e); }
        t.put("partition-by", partitionBy(p.group(1), p.group(2)));
        return t;
    }

    /** a partition bound: FOR VALUES IN (...), FOR VALUES FROM (...) TO (...), or DEFAULT. values stay as written */
    static M partitionBound(String s0) {
        String s = s0.trim();
        if (s.equalsIgnoreCase("default")) return M.of("kind", "default");
        Matcher m = Pattern.compile("(?is)for\\s+values\\s+in\\s*\\((.*)\\)").matcher(s);
        if (m.matches()) return M.of("kind", "in", "values", map(topLevelSplit(m.group(1)), String::trim));
        m = Pattern.compile("(?is)for\\s+values\\s+from\\s*(\\(.*\\))\\s*to\\s*(\\(.*\\))").matcher(s);
        if (m.matches() && closingParen(m.group(1), 0) == m.group(1).length() - 1)
            return M.of("kind", "range", "from", map(topLevelSplit(m.group(1).substring(1, m.group(1).length() - 1)), String::trim),
                "to", map(topLevelSplit(m.group(2).substring(1, m.group(2).length() - 1)), String::trim));
        if (Pattern.compile("(?is)for\\s+values\\s+with\\b.*").matcher(s).matches()) throw SqlErr.unsupported("hash partitions");
        throw SqlErr.of("42601", "syntax error in partition bound: %s", s);
    }

    private static final Pattern CREATE_PARTITION = Pattern.compile("(?is)create\\s+table\\s+(if\\s+not\\s+exists\\s+)?" + NAME_RE
        + "\\s+partition\\s+of\\s+" + NAME_RE + "\\s*(?:\\((.*)\\)\\s*)?(for\\s+values\\s+.+?|default)"
        + "(?:\\s+partition\\s+by\\s+(list|range|hash)\\s*\\((.+)\\))?");

    /** CREATE TABLE t PARTITION OF parent [(constraints)] FOR VALUES ... */
    private static M createPartition(String sql) {
        Matcher m = CREATE_PARTITION.matcher(sql);
        if (!m.matches()) return null;
        List<M> constraints = m.group(4) == null || m.group(4).isBlank() ? List.of() : tableFragment(m.group(4)).l("constraints");
        if (m.group(4) != null && !m.group(4).isBlank() && !tableFragment(m.group(4)).<M>l("columns").isEmpty())
            throw SqlErr.unsupported("column options in CREATE TABLE ... PARTITION OF");
        return M.of("op", "create-partition", "table", qualifiedIdent(m.group(2)), "if-not-exists", m.group(1) != null,
            "parent", qualifiedIdent(m.group(3)), "constraints", constraints, "bound", partitionBound(m.group(5)),
            "partition-by", m.group(6) != null ? partitionBy(m.group(6), m.group(7)) : null);
    }

    private static M ddlStatement(String sql0) {
        String sql = trimSemicolon(sql0);
        M m = createPartition(sql);
        if (m != null) return m;
        m = partitionedTable(sql);
        if (m != null) return m;
        m = matchFirst(DDL, sql);
        if (m != null) return m;
        m = createSchema(sql);
        if (m != null) return m;
        m = createIndex(sql);
        if (m != null) return m;
        return alterTable(sql);
    }

    private static M parseOne(String sql) {
        M data = matchFirst(CONTROL, trimSemicolon(sql));
        if (data == null) data = ddlStatement(sql);
        if (data == null) data = truncateStatement(sql);
        if (data == null) {
            Statement st;
            try { st = CCJSqlParserUtil.parse(sql); } catch (JSQLParserException e) { throw syntaxError(e); }
            data = statementData(st);
        }
        data.put("param-count", paramCount(data));
        return data;
    }

    private static Object renumberParams(Object data, int offset) {
        if (offset == 0) return data;
        return transform(data, x -> x instanceof Node n && n.is("param") ? Node.of("param", (Integer) n.a[0] + offset) : x);
    }

    private static M parseUncached(String sql) {
        List<String> parts = splitStatements(sql);
        if (parts.size() > 1) {
            List<M> stmts = new ArrayList<>();
            int offset = 0;
            for (String part : parts) {
                M stmt = parseOne(part);
                int count = (Integer) stmt.get("param-count");
                M renum = (M) renumberParams(stmt, offset);
                renum.put("param-count", count);
                stmts.add(renum);
                offset += count;
            }
            return M.of("op", "script", "statements", stmts, "param-count", offset);
        }
        return parseOne(parts.isEmpty() ? sql : parts.get(0));
    }

    private static final Map<String, Object> CACHE = new ConcurrentHashMap<>();

    /** sql string -> statement map. cached since tests prepare the same sql repeatedly */
    public static M parse(String sql) {
        Object v = CACHE.get(sql);
        if (v == null) {
            try { v = parseUncached(sql); } catch (SqlErr e) { v = e; }
            if (CACHE.size() > 10000) CACHE.clear();
            CACHE.put(sql, v);
        }
        if (v instanceof SqlErr e) throw e;
        return (M) v;
    }
}
