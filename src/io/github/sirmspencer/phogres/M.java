package io.github.sirmspencer.phogres;

import java.util.HashMap;
import java.util.List;
import java.util.Map;

/** a statement or clause: string keys, compared by value */
public final class M extends HashMap<String, Object> {
    public M() { super(); }
    public M(Map<String, Object> m) { super(m); }

    public static M of(Object... kvs) {
        M m = new M();
        for (int i = 0; i < kvs.length; i += 2) if (kvs[i + 1] != null) m.put((String) kvs[i], kvs[i + 1]);
        return m;
    }

    public M with(String k, Object v) {
        M m = new M(this);
        if (v == null) m.remove(k); else m.put(k, v);
        return m;
    }

    public M set(String k, Object v) {
        if (v == null) remove(k); else put(k, v);
        return this;
    }

    public String s(String k) { return (String) get(k); }
    public Node n(String k) { return (Node) get(k); }
    public M m(String k) { return (M) get(k); }
    public boolean b(String k) { return Boolean.TRUE.equals(get(k)); }

    @SuppressWarnings("unchecked")
    public <T> List<T> l(String k) {
        Object v = get(k);
        return v == null ? List.of() : (List<T>) v;
    }

    public boolean has(String k) { return get(k) != null; }
}
