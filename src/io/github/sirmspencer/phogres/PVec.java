package io.github.sirmspencer.phogres;

import java.util.Arrays;
import java.util.Iterator;
import java.util.NoSuchElementException;

/** an immutable vector: a 32-way trie plus a tail, so a write copies only the path to
 *  what changed and every version shares the rest. a builder edits nodes it owns in
 *  place, for batches of writes */
public final class PVec implements Iterable<Object> {
    /** marks the nodes a builder may edit in place; dead once the builder is done */
    static final class Edit {
        boolean live = true;
    }

    static final class Node {
        final Edit edit;
        final Object[] array;

        Node(Edit edit, Object[] array) { this.edit = edit; this.array = array; }
    }

    private static final Node EMPTY_NODE = new Node(null, new Object[32]);
    public static final PVec EMPTY = new PVec(0, 5, EMPTY_NODE, new Object[0]);

    private final int cnt, shift;
    private final Node root;
    private final Object[] tail;

    private PVec(int cnt, int shift, Node root, Object[] tail) {
        this.cnt = cnt; this.shift = shift; this.root = root; this.tail = tail;
    }

    public int count() { return cnt; }

    private static int tailoff(int cnt) { return cnt < 32 ? 0 : ((cnt - 1) >>> 5) << 5; }

    private Object[] arrayFor(int i) {
        if (i < 0 || i >= cnt) throw new IndexOutOfBoundsException(i);
        if (i >= tailoff(cnt)) return tail;
        Node node = root;
        for (int level = shift; level > 0; level -= 5) node = (Node) node.array[(i >>> level) & 31];
        return node.array;
    }

    public Object nth(int i) { return arrayFor(i)[i & 31]; }

    public PVec assocN(int i, Object v) {
        if (i == cnt) return conj(v);
        if (i < 0 || i > cnt) throw new IndexOutOfBoundsException(i);
        if (i >= tailoff(cnt)) {
            Object[] t = tail.clone();
            t[i & 31] = v;
            return new PVec(cnt, shift, root, t);
        }
        return new PVec(cnt, shift, doAssoc(shift, root, i, v), tail);
    }

    private static Node doAssoc(int level, Node node, int i, Object v) {
        Node ret = new Node(null, node.array.clone());
        if (level == 0) ret.array[i & 31] = v;
        else {
            int sub = (i >>> level) & 31;
            ret.array[sub] = doAssoc(level - 5, (Node) node.array[sub], i, v);
        }
        return ret;
    }

    public PVec conj(Object v) {
        if (cnt - tailoff(cnt) < 32) {
            Object[] t = Arrays.copyOf(tail, tail.length + 1);
            t[tail.length] = v;
            return new PVec(cnt + 1, shift, root, t);
        }
        Node tailNode = new Node(null, tail);
        int newShift = shift;
        Node newRoot;
        if ((cnt >>> 5) > (1 << shift)) {
            newRoot = new Node(null, new Object[32]);
            newRoot.array[0] = root;
            newRoot.array[1] = newPath(null, shift, tailNode);
            newShift += 5;
        } else newRoot = pushTail(null, cnt, shift, root, tailNode);
        return new PVec(cnt + 1, newShift, newRoot, new Object[]{v});
    }

    /** parent with tailNode added as the last leaf; nodes owned by edit change in place */
    private static Node pushTail(Edit edit, int cnt, int level, Node parent, Node tailNode) {
        Node ret = editable(edit, parent);
        int sub = ((cnt - 1) >>> level) & 31;
        Node insert;
        if (level == 5) insert = tailNode;
        else {
            Node child = (Node) parent.array[sub];
            insert = child != null ? pushTail(edit, cnt, level - 5, child, tailNode) : newPath(edit, level - 5, tailNode);
        }
        ret.array[sub] = insert;
        return ret;
    }

    private static Node newPath(Edit edit, int level, Node node) {
        if (level == 0) return node;
        Node ret = new Node(edit, new Object[32]);
        ret.array[0] = newPath(edit, level - 5, node);
        return ret;
    }

    private static Node editable(Edit edit, Node node) {
        return edit != null && node.edit == edit ? node : new Node(edit, node.array.clone());
    }

    @Override public Iterator<Object> iterator() {
        return new Iterator<>() {
            int i = 0;
            Object[] array = cnt > 0 ? arrayFor(0) : null;

            @Override public boolean hasNext() { return i < cnt; }

            @Override public Object next() {
                if (i >= cnt) throw new NoSuchElementException();
                if (i > 0 && (i & 31) == 0) array = arrayFor(i);
                return array[i++ & 31];
            }
        };
    }

    public Builder asTransient() { return new Builder(this); }

    /** a vector being built: changes nodes it created in place. persistent() ends it */
    public static final class Builder {
        private final Edit edit = new Edit();
        private int cnt, shift;
        private Node root;
        private Object[] tail;

        private Builder(PVec v) {
            cnt = v.cnt; shift = v.shift;
            root = new Node(edit, v.root.array.clone());
            tail = Arrays.copyOf(v.tail, 32);
        }

        private void ensureLive() { if (!edit.live) throw new IllegalStateException("builder used after persistent()"); }

        public int count() { ensureLive(); return cnt; }

        public Builder conj(Object v) {
            ensureLive();
            if (cnt - tailoff(cnt) < 32) {
                tail[cnt & 31] = v;
                cnt++;
                return this;
            }
            Node tailNode = new Node(edit, tail);
            tail = new Object[32];
            tail[0] = v;
            if ((cnt >>> 5) > (1 << shift)) {
                Node newRoot = new Node(edit, new Object[32]);
                newRoot.array[0] = root;
                newRoot.array[1] = newPath(edit, shift, tailNode);
                root = newRoot;
                shift += 5;
            } else root = pushTail(edit, cnt, shift, root, tailNode);
            cnt++;
            return this;
        }

        public Builder assocN(int i, Object v) {
            ensureLive();
            if (i == cnt) return conj(v);
            if (i < 0 || i > cnt) throw new IndexOutOfBoundsException(i);
            if (i >= tailoff(cnt)) tail[i & 31] = v;
            else root = doAssoc(shift, root, i, v);
            return this;
        }

        private Node doAssoc(int level, Node node, int i, Object v) {
            Node ret = editable(edit, node);
            if (level == 0) ret.array[i & 31] = v;
            else {
                int sub = (i >>> level) & 31;
                ret.array[sub] = doAssoc(level - 5, (Node) ret.array[sub], i, v);
            }
            return ret;
        }

        public PVec persistent() {
            ensureLive();
            edit.live = false;
            return new PVec(cnt, shift, root, Arrays.copyOf(tail, cnt - tailoff(cnt)));
        }
    }
}
