package io.github.sirmspencer.phogres;

import java.lang.reflect.Proxy;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.util.Map;

/** a pg-tester array that is also an org.postgresql.jdbc.PgArray, so code written for
 *  pgjdbc's class (next.jdbc ReadableColumn extensions, instanceof checks) sees one.
 *  every method reads the pg-tester array; pgjdbc's own decoding never runs */
final class PgjdbcArray extends org.postgresql.jdbc.PgArray {
    private final Phogres.PgArray array;

    /** PgArray's constructor only asks the connection for the array delimiter */
    private static final org.postgresql.core.BaseConnection CONNECTION = (org.postgresql.core.BaseConnection) Proxy.newProxyInstance(
        PgjdbcArray.class.getClassLoader(), new Class<?>[] {org.postgresql.core.BaseConnection.class},
        (proxy, m, args) -> switch (m.getName()) {
            case "getTypeInfo" -> Proxy.newProxyInstance(PgjdbcArray.class.getClassLoader(), new Class<?>[] {org.postgresql.core.TypeInfo.class},
                (p, tm, targs) -> switch (tm.getName()) {
                    case "getArrayDelimiter" -> ',';
                    case "toString" -> "pg-tester type info";
                    case "hashCode" -> System.identityHashCode(p);
                    case "equals" -> p == targs[0];
                    default -> throw new UnsupportedOperationException("pg-tester array type info: " + tm.getName());
                });
            case "toString" -> "pg-tester connection";
            case "hashCode" -> System.identityHashCode(proxy);
            case "equals" -> proxy == args[0];
            default -> throw new UnsupportedOperationException("pg-tester array connection: " + m.getName());
        });

    PgjdbcArray(Phogres.PgArray array) throws SQLException {
        super(CONNECTION, 0, (String) null);
        this.array = array;
    }

    @Override public Object getArray() { return array.getArray(); }
    @Override public Object getArray(long index, int n) { return array.getArray(index, n); }
    @Override public Object getArray(Map<String, Class<?>> m) { return array.getArray(m); }
    @Override public Object getArray(long index, int n, Map<String, Class<?>> m) { return array.getArray(index, n, m); }
    @Override public Object getArrayImpl(Map<String, Class<?>> m) { return array.getArray(m); }
    @Override public Object getArrayImpl(long index, int n, Map<String, Class<?>> m) { return array.getArray(index, n, m); }
    @Override public int getBaseType() { return array.getBaseType(); }
    @Override public String getBaseTypeName() { return array.getBaseTypeName(); }
    @Override public ResultSet getResultSet() throws SQLException { return array.getResultSet(); }
    @Override public ResultSet getResultSet(long index, int n) throws SQLException { return array.getResultSet(index, n); }
    @Override public ResultSet getResultSet(Map<String, Class<?>> m) throws SQLException { return array.getResultSet(m); }
    @Override public ResultSet getResultSet(long index, int n, Map<String, Class<?>> m) throws SQLException { return array.getResultSet(index, n, m); }
    @Override public ResultSet getResultSetImpl(Map<String, Class<?>> m) throws SQLException { return array.getResultSet(m); }
    @Override public ResultSet getResultSetImpl(long index, int n, Map<String, Class<?>> m) throws SQLException { return array.getResultSet(index, n, m); }
    @Override public boolean isBinary() { return false; }
    @Override public byte[] toBytes() { return null; }
    @Override public String toString() { return array.toString(); }
    @Override public void free() { array.free(); }
}
