package io.github.sirmspencer.phogres;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/** an expression tree node: an operator and its arguments, compared by value */
public final class Node {
    public final String op;
    public final Object[] a;
    private int hash;

    public Node(String op, Object... a) {
        this.op = op;
        this.a = a;
    }

    public static Node of(String op, Object... a) { return new Node(op, a); }

    public Object get(int i) { return i < a.length ? a[i] : null; }
    public Node node(int i) { return (Node) get(i); }
    public String str(int i) { return (String) get(i); }

    public Node with(int i, Object v) {
        Object[] b = Arrays.copyOf(a, Math.max(a.length, i + 1));
        b[i] = v;
        return new Node(op, b);
    }

    public boolean is(String o) { return op.equals(o); }

    public static Node lit(Object v, Type t) { return new Node("lit", v, t); }

    @Override public boolean equals(Object o) {
        if (this == o) return true;
        return o instanceof Node n && n.op.equals(op) && Arrays.deepEquals(n.a, a);
    }

    @Override public int hashCode() {
        int h = hash;
        if (h == 0) { h = op.hashCode() * 31 + Arrays.deepHashCode(a); hash = h; }
        return h;
    }

    @Override public String toString() {
        List<String> parts = new ArrayList<>();
        for (Object x : a) parts.add(String.valueOf(x));
        return "[" + op + (parts.isEmpty() ? "" : " " + String.join(" ", parts)) + "]";
    }
}
