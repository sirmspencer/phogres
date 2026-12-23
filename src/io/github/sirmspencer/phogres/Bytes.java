package io.github.sirmspencer.phogres;

import java.util.Arrays;
import java.util.HexFormat;

/** a stored bytea value. compares by content, ordering bytes unsigned as postgres does */
public final class Bytes implements Comparable<Bytes> {
    private final byte[] data;

    private Bytes(byte[] data) { this.data = data; }

    /** a value holding a copy of the array */
    public static Bytes of(byte[] b) { return new Bytes(b.clone()); }

    /** a copy of the bytes */
    public byte[] bytes() { return data.clone(); }

    @Override public boolean equals(Object o) { return o instanceof Bytes b && Arrays.equals(data, b.data); }
    @Override public int hashCode() { return Arrays.hashCode(data); }
    @Override public int compareTo(Bytes o) { return Arrays.compareUnsigned(data, o.data); }
    /** postgres's default hex output */
    @Override public String toString() { return "\\x" + HexFormat.of().formatHex(data); }
}
