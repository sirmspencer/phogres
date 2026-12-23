package io.github.sirmspencer.phogres;

import java.util.AbstractMap;
import java.util.AbstractSet;
import java.util.ArrayDeque;
import java.util.Arrays;
import java.util.Iterator;
import java.util.Map;
import java.util.NoSuchElementException;
import java.util.Set;

/** an immutable hash map: a hash array mapped trie, so a write copies only the path to
 *  what changed and every version shares the rest. keys compare with equals and must
 *  not be null. a builder edits nodes it owns in place, for batches of writes. reads as
 *  a java.util.Map; the mutating Map methods throw */
public final class PMap extends AbstractMap<Object, Object> {
    /** marks the nodes a builder may edit in place; dead once the builder is done */
    static final class Edit {
        boolean live = true;
    }

    /** set when an assoc adds a key or a without removes one */
    static final class Box {
        boolean val;
    }

    abstract static class Node {
        Edit edit;

        abstract Object find(int shift, int hash, Object key, Object notFound);

        abstract Node assoc(Edit edit, int shift, int hash, Object key, Object val, Box added);

        /** null once the node is empty */
        abstract Node without(Edit edit, int shift, int hash, Object key, Box removed);

        /** the node's entries as key, value pairs, with null keys marking child nodes */
        abstract Object[] array();
    }

    public static final PMap EMPTY = new PMap(0, null);

    private final int count;
    private final Node root;
    /** cached; 0 means not computed yet, like String's */
    private int hash;

    private PMap(int count, Node root) { this.count = count; this.root = root; }

    static int hash(Object k) {
        if (k == null) throw new IllegalArgumentException("pg-tester maps do not hold null keys");
        int h = k.hashCode();
        return h ^ (h >>> 16);
    }

    public int count() { return count; }

    public Object valAt(Object k) { return valAt(k, null); }

    public Object valAt(Object k, Object notFound) {
        return root == null || k == null ? notFound : root.find(0, hash(k), k, notFound);
    }

    public PMap assoc(Object k, Object v) {
        Box added = new Box();
        Node r = (root == null ? Bitmap.EMPTY : root).assoc(null, 0, hash(k), k, v, added);
        return r == root ? this : new PMap(added.val ? count + 1 : count, r);
    }

    public PMap without(Object k) {
        if (root == null || k == null) return this;
        Box removed = new Box();
        Node r = root.without(null, 0, hash(k), k, removed);
        return removed.val ? new PMap(count - 1, r) : this;
    }

    private static final Object NOT_FOUND = new Object();

    @Override public Object get(Object k) { return valAt(k); }
    @Override public boolean containsKey(Object k) { return valAt(k, NOT_FOUND) != NOT_FOUND; }
    @Override public int size() { return count; }
    @Override public boolean isEmpty() { return count == 0; }

    @Override public int hashCode() {
        int h = hash;
        if (h == 0) { h = super.hashCode(); hash = h; }
        return h;
    }

    @Override public boolean equals(Object o) { return o == this || (o instanceof Map<?, ?> m && m.size() == count && (!(o instanceof PMap p) || p.hashCode() == hashCode()) && super.equals(o)); }

    @Override public Set<Map.Entry<Object, Object>> entrySet() {
        return new AbstractSet<>() {
            @Override public int size() { return count; }
            @Override public Iterator<Map.Entry<Object, Object>> iterator() { return new Entries(root); }
        };
    }

    /** walks the trie depth first */
    private static final class Entries implements Iterator<Map.Entry<Object, Object>> {
        private final ArrayDeque<Object[]> arrays = new ArrayDeque<>();
        private final ArrayDeque<Integer> positions = new ArrayDeque<>();
        private Map.Entry<Object, Object> next;

        Entries(Node root) {
            if (root != null) { arrays.push(root.array()); positions.push(0); }
            advance();
        }

        private void advance() {
            next = null;
            while (!arrays.isEmpty()) {
                Object[] a = arrays.peek();
                int i = positions.pop();
                if (i >= a.length) { arrays.pop(); continue; }
                positions.push(i + 2);
                Object k = a[i], v = a[i + 1];
                if (k != null) { next = new SimpleImmutableEntry<>(k, v); return; }
                if (v != null) { arrays.push(((Node) v).array()); positions.push(0); }
            }
        }

        @Override public boolean hasNext() { return next != null; }

        @Override public Map.Entry<Object, Object> next() {
            if (next == null) throw new NoSuchElementException();
            Map.Entry<Object, Object> e = next;
            advance();
            return e;
        }
    }

    /** up to 32 slots picked by 5 bits of the hash; each holds an entry or a child node */
    static final class Bitmap extends Node {
        static final Bitmap EMPTY = new Bitmap(null, 0, new Object[0]);

        int bitmap;
        Object[] array;

        Bitmap(Edit edit, int bitmap, Object[] array) { this.edit = edit; this.bitmap = bitmap; this.array = array; }

        @Override Object[] array() { return array; }

        private int index(int bit) { return Integer.bitCount(bitmap & (bit - 1)); }

        private Bitmap editable(Edit e) { return e != null && edit == e ? this : new Bitmap(e, bitmap, array.clone()); }

        private Bitmap set(Edit e, int i, Object v) {
            Bitmap n = editable(e);
            n.array[i] = v;
            return n;
        }

        @Override Object find(int shift, int hash, Object key, Object notFound) {
            int bit = 1 << ((hash >>> shift) & 31);
            if ((bitmap & bit) == 0) return notFound;
            int i = 2 * index(bit);
            Object k = array[i], v = array[i + 1];
            if (k == null) return ((Node) v).find(shift + 5, hash, key, notFound);
            return key.equals(k) ? v : notFound;
        }

        @Override Node assoc(Edit e, int shift, int hash, Object key, Object val, Box added) {
            int bit = 1 << ((hash >>> shift) & 31);
            int i = 2 * index(bit);
            if ((bitmap & bit) != 0) {
                Object k = array[i], v = array[i + 1];
                if (k == null) {
                    Node n = ((Node) v).assoc(e, shift + 5, hash, key, val, added);
                    return n == v ? this : set(e, i + 1, n);
                }
                if (key.equals(k)) return v == val ? this : set(e, i + 1, val);
                added.val = true;
                Node child = pair(e, shift + 5, k, v, hash, key, val);
                Bitmap n = editable(e);
                n.array[i] = null;
                n.array[i + 1] = child;
                return n;
            }
            added.val = true;
            Object[] a = new Object[array.length + 2];
            System.arraycopy(array, 0, a, 0, i);
            a[i] = key;
            a[i + 1] = val;
            System.arraycopy(array, i, a, i + 2, array.length - i);
            if (e != null && edit == e) { array = a; bitmap |= bit; return this; }
            return new Bitmap(e, bitmap | bit, a);
        }

        @Override Node without(Edit e, int shift, int hash, Object key, Box removed) {
            int bit = 1 << ((hash >>> shift) & 31);
            if ((bitmap & bit) == 0) return this;
            int i = 2 * index(bit);
            Object k = array[i], v = array[i + 1];
            if (k == null) {
                Node n = ((Node) v).without(e, shift + 5, hash, key, removed);
                if (n == v) return this;
                if (n != null) return set(e, i + 1, n);
            } else if (!key.equals(k)) return this;
            else removed.val = true;
            if (bitmap == bit) return null;
            Object[] a = new Object[array.length - 2];
            System.arraycopy(array, 0, a, 0, i);
            System.arraycopy(array, i + 2, a, i, array.length - i - 2);
            if (e != null && edit == e) { array = a; bitmap &= ~bit; return this; }
            return new Bitmap(e, bitmap & ~bit, a);
        }

        /** a node holding two entries whose hashes agree up to shift */
        private static Node pair(Edit e, int shift, Object k1, Object v1, int h2, Object k2, Object v2) {
            int h1 = hash(k1);
            if (h1 == h2) return new Collision(e, h1, new Object[]{k1, v1, k2, v2});
            Box b = new Box();
            return EMPTY.assoc(e, shift, h1, k1, v1, b).assoc(e, shift, h2, k2, v2, b);
        }
    }

    /** entries whose whole hashes are equal, searched in order */
    static final class Collision extends Node {
        final int hash;
        Object[] array;

        Collision(Edit edit, int hash, Object[] array) { this.edit = edit; this.hash = hash; this.array = array; }

        @Override Object[] array() { return array; }

        private int indexOf(Object key) {
            for (int i = 0; i < array.length; i += 2) if (key.equals(array[i])) return i;
            return -1;
        }

        @Override Object find(int shift, int hash, Object key, Object notFound) {
            int i = indexOf(key);
            return i < 0 ? notFound : array[i + 1];
        }

        @Override Node assoc(Edit e, int shift, int h, Object key, Object val, Box added) {
            if (h != hash)
                return new Bitmap(e, 1 << ((hash >>> shift) & 31), new Object[]{null, this}).assoc(e, shift, h, key, val, added);
            int i = indexOf(key);
            Object[] a;
            if (i >= 0) {
                if (array[i + 1] == val) return this;
                a = array.clone();
                a[i + 1] = val;
            } else {
                added.val = true;
                a = Arrays.copyOf(array, array.length + 2);
                a[array.length] = key;
                a[array.length + 1] = val;
            }
            if (e != null && edit == e) { array = a; return this; }
            return new Collision(e, hash, a);
        }

        @Override Node without(Edit e, int shift, int h, Object key, Box removed) {
            int i = indexOf(key);
            if (i < 0) return this;
            removed.val = true;
            if (array.length == 2) return null;
            Object[] a = new Object[array.length - 2];
            System.arraycopy(array, 0, a, 0, i);
            System.arraycopy(array, i + 2, a, i, array.length - i - 2);
            if (e != null && edit == e) { array = a; return this; }
            return new Collision(e, hash, a);
        }
    }

    public Builder asTransient() { return new Builder(this); }

    /** a map being built: changes nodes it created in place. persistent() ends it */
    public static final class Builder {
        private final Edit edit = new Edit();
        private int count;
        private Node root;

        private Builder(PMap m) { count = m.count; root = m.root; }

        private void ensureLive() { if (!edit.live) throw new IllegalStateException("builder used after persistent()"); }

        public Object valAt(Object k) {
            ensureLive();
            return root == null || k == null ? null : root.find(0, hash(k), k, null);
        }

        public Builder assoc(Object k, Object v) {
            ensureLive();
            Box added = new Box();
            root = (root == null ? Bitmap.EMPTY : root).assoc(edit, 0, hash(k), k, v, added);
            if (added.val) count++;
            return this;
        }

        public Builder without(Object k) {
            ensureLive();
            if (root == null || k == null) return this;
            Box removed = new Box();
            root = root.without(edit, 0, hash(k), k, removed);
            if (removed.val) count--;
            return this;
        }

        public PMap persistent() {
            ensureLive();
            edit.live = false;
            return count == 0 ? EMPTY : new PMap(count, root);
        }
    }
}
