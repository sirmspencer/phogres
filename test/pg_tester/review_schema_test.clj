(ns pg-tester.review-schema-test
  "regression tests for schema changes found in code review, compared against real postgres"
  (:require [clojure.test :refer [deftest]]
            [pg-tester.harness :refer [same-steps]]))

(deftest rename-partitioned-table
  (same-steps
   [["create table m (k int) partition by list (k)"]
    ["create table m1 partition of m for values in (1)"]
    ["alter table m rename to m2"]
    ["insert into m1 values (1)"]
    ["insert into m2 values (1)"]
    ["insert into m2 values (2)"]
    ["select * from m2"]
    ["select * from m1"]
    ["create table m3 partition of m2 for values in (3) partition by list (k)"]
    ["create table m31 partition of m3 for values in (3)"]
    ["alter table m2 rename to m5"]
    ["insert into m31 values (3)"]
    ["insert into m5 values (3)"]
    ;; pgjdbc caches the table name per oid, so read the renamed table through an aggregate
    ["select count(*), sum(k) from m5"]
    ["select * from m3"]]))

(deftest rename-column-read-by-view
  (same-steps
   [["create table t (a int, c int)"]
    ["create table other (a int)"]
    ["insert into t values (1, 10)"]
    ["insert into other values (2)"]
    ["create view v as select a, t.c from t where a > 0"]
    ["create view w as select o.a from other o"]
    ["alter table t rename column a to b"]
    ["select * from v"]
    ["select * from w"]
    ["select * from t"]
    ["create view x as select b, (select max(o.a) from other o where o.a > b) as m, (select max(a) from other) as n from t"]
    ["create view y as select tt.b from t tt join other on other.a < tt.b"]
    ["alter table t rename column b to d"]
    ["alter table other rename column a to e"]
    ["select * from v"]
    ["select * from w"]
    ["select * from x"]
    ["select * from y"]]))

(deftest drop-column-read-by-view
  (same-steps
   [["create table t (a int, c int)"]
    ["create view v as select a from t"]
    ["alter table t drop column a"]
    ["alter table t drop column c"]
    ["select * from v"]
    ["select * from t"]
    ["create table s (a int, c int)"]
    ["create view sv as select * from s"]
    ["create view sw as select a from sv"]
    ["alter table s drop column c"]
    ["alter table s drop column c cascade"]
    ["select * from sv"]
    ["select * from sw"]
    ["select * from s"]]))

(deftest quoted-enum-type
  (same-steps
   [["CREATE TYPE public.\"OrderStatus\" AS ENUM ('A','B')"]
    ["CREATE TYPE Mood AS ENUM ('happy')"]
    ["CREATE TABLE t (s public.\"OrderStatus\", ss \"OrderStatus\"[], m MOOD)"]
    ["insert into t values ('A', array['A','B']::\"OrderStatus\"[], 'happy')"]
    ["select s, ss::text, m from t"]
    ["select 'A'::\"OrderStatus\", 'B'::public.\"OrderStatus\""]
    ["select 'C'::\"OrderStatus\""]
    ["select 'A'::orderstatus"]
    ["select 'happy'::mood, 'happy'::Mood"]]
   :schemas []))

(deftest huge-limit-with-offset
  (same-steps
   [["create table t (x int)"]
    ["insert into t values (1), (2), (3)"]
    ["select * from t order by x limit ? offset ?" Long/MAX_VALUE 1]
    ["select * from t order by x limit ? offset ?" Long/MAX_VALUE 0]
    ["select * from t order by x limit ? offset ?" 1 Long/MAX_VALUE]]))
