# phogres

The name is a deliberate misspelling of "faux" combined with "postgres": a fake PostgreSQL. It is pronounced like "faux-gres".

phogres is an in-memory database for tests that behaves like PostgreSQL. It is written in Java, runs in the test JVM, and is exposed through standard JDBC (`javax.sql.DataSource` and `java.sql.Connection`), so code that talks to PostgreSQL through JDBC can run against it without a server.

For tests that need exact PostgreSQL behavior, phogres can also start a real PostgreSQL server for the test run.

## Installation

Maven:

```xml
<dependency>
  <groupId>io.github.sirmspencer</groupId>
  <artifactId>phogres</artifactId>
  <version>VERSION</version>
</dependency>
```

deps.edn:

```clojure
io.github.sirmspencer/phogres {:mvn/version "VERSION"}
```

phogres requires Java 21 or later.

## In-memory databases

```java
DataSource ds = Phogres.dataSource();

try (Connection con = ds.getConnection();
     Statement st = con.createStatement()) {
    st.execute("create table users (id serial primary key, email text not null)");
    st.execute("insert into users (email) values ('test@example.com')");
}
```

Each call to `Phogres.dataSource()` returns a fresh, empty database. A `Database` can be created explicitly and shared between data sources and connections:

```java
Phogres.Database db = Phogres.createDb();
DataSource ds = Phogres.dataSource(db);
Connection con = Phogres.connection(db);
```

Named databases are held in a registry and can be reset or dropped between tests:

```java
Phogres.Database db = Phogres.namedDb("app");
Phogres.resetDb("app");
Phogres.dropDb("app");
```

### JDBC URLs

phogres registers a JDBC driver for the `jdbc:pg-tester` prefix. `jdbc:pg-tester:<name>` connects to the named database, and `jdbc:pg-tester:` alone creates a fresh one.

### Loading a schema

A schema produced by `pg_dump` can be loaded from a string or a file. Role statements are skipped, and errors report the line of the failing statement.

```java
Phogres.restoreFile(ds, "db/schema.sql");
Phogres.restore(ds, schemaSql);
```

## Real PostgreSQL servers

`Server` starts a real PostgreSQL server for tests. The binaries come from the `io.zonky.test.postgres:embedded-postgres-binaries-*` artifact for the current platform. phogres looks for it on the classpath and in the local Maven repository, downloads it otherwise, and unpacks it once into a cache directory.

```java
try (Server.Database db = Server.database(List.of("db/schema.sql"))) {
    DataSource ds = db.dataSource();
    String url = db.jdbcUrl();
}
```

Each server runs on its own data directory and stops when the database is closed or the JVM exits. Servers left behind by a JVM that exited are cleaned up the next time a server starts.

## License

MIT. See [LICENSE](LICENSE).
