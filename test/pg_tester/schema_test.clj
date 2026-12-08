(ns pg-tester.schema-test
  "schemas and search_path, compared against real postgres. these run with
  postgres's default search_path, so each names the schemas it creates"
  (:require [clojure.test :refer [deftest]]
            [pg-tester.harness :refer [same-steps]]))

(deftest create-and-qualify
  (same-steps
   [["create schema app"]
    ["create table app.t (id int primary key, name text)"]
    ["create table public.t (id int primary key, note text)"]
    ["create table t2 (id int)"]
    ["insert into app.t values (1, 'Jane Doe')"]
    ["insert into t values (2, 'public row')"]
    ["select * from app.t"]
    ["select * from t"]
    ["select * from public.t"]
    ["select a.name, p.note from app.t a, public.t p"]
    ["select app.t.name from app.t"]
    ["select * from app.t, public.t"]
    ["select * from t, public.t"]
    ["update app.t set name = 'John Doe' where id = 1 returning *"]
    ["delete from public.t returning id"]
    ["select table_schema, table_name from information_schema.tables where table_schema in ('app', 'public') order by 1, 2"]
    ["create schema app"]
    ["create schema if not exists app"]
    ["create table nope.t (id int)"]
    ["select * from nope.t"]
    ["select * from app.missing"]
    ["create schema pg_mine"]
    ["create schema authorization postgres"]
    ["select schema_name from information_schema.schemata where schema_name in ('app', 'postgres', 'public') order by 1"]]
   :schemas ["app" "nope" "postgres"]))

(deftest search-path
  (same-steps
   [["show search_path"]
    ["select current_schema()"]
    ["select current_schemas(false)::text[], current_schemas(true)::text[]"]
    ["create schema app"]
    ["create table shared (id int)"]
    ["insert into shared values (1)"]
    ["set search_path to app, public"]
    ["show search_path"]
    ["select current_schema(), current_schemas(false)::text[]"]
    ["create table own (id int)"]
    ["select table_schema, table_name from information_schema.tables where table_name in ('own', 'shared') order by 2"]
    ["select * from shared"]
    ["create table shared (id int)"]
    ["insert into shared values (2)"]
    ["select * from shared"]
    ["select * from public.shared"]
    ["set search_path = 'app'"]
    ["select * from public.shared"]
    ["select * from shared"]
    ["set schema 'public'"]
    ["show search_path"]
    ["select * from shared"]
    ["set search_path to missing"]
    ["select current_schema()"]
    ["create table orphan (id int)"]
    ["set search_path to \"App\", public"]
    ["show search_path"]
    ["reset search_path"]
    ["show search_path"]
    ["set search_path to app, public"]
    ["set search_path to default"]
    ["show search_path"]
    ["select to_regclass('shared')::text, to_regclass('app.shared')::text, to_regclass('app.nothing')::text"]]
   :schemas ["app"]))

(deftest search-path-in-transactions
  (same-steps
   [["create schema app"]
    ["begin"]
    ["set search_path to app"]
    ["show search_path"]
    ["rollback"]
    ["show search_path"]
    ["begin"]
    ["set search_path to app"]
    ["commit"]
    ["show search_path"]
    ["reset search_path"]
    ["begin"]
    ["set local search_path to app"]
    ["show search_path"]
    ["commit"]
    ["show search_path"]
    ["set local search_path to app"]
    ["show search_path"]
    ["begin"]
    ["set search_path to app"]
    ["savepoint s"]
    ["set search_path to app, public"]
    ["show search_path"]
    ["rollback to savepoint s"]
    ["show search_path"]
    ["commit"]
    ["show search_path"]
    ["reset search_path"]
    ["begin"]
    ["select 1 / 0"]
    ["set search_path to app"]
    ["rollback"]
    ["show search_path"]]
   :schemas ["app"]))

(deftest cross-schema-objects
  (same-steps
   [["create schema app"]
    ["create type app.mood as enum ('sad', 'happy')"]
    ["create table app.parent (id serial primary key, mood app.mood)"]
    ["create table child (id int primary key, parent_id int references app.parent (id), moods app.mood[])"]
    ["insert into app.parent (mood) values ('happy') returning *"]
    ["insert into child values (1, 1, '{sad}')"]
    ["insert into child values (2, 9, null)"]
    ["select 'sad'::app.mood"]
    ["select 'sad'::mood"]
    ["select pg_get_serial_sequence('app.parent', 'id')"]
    ["select nextval('app.parent_id_seq')"]
    ["insert into app.parent (mood) values ('angry')"]
    ["create sequence app.counter"]
    ["select nextval('app.counter'), currval('app.counter')"]
    ["select nextval('counter')"]
    ["create view app.parents as select p.id, c.id as child_id from app.parent p join child c on c.parent_id = p.id"]
    ["select * from app.parents"]
    ["set search_path to app"]
    ["select * from parents"]
    ["select pg_typeof(mood)::text from parent"]
    ["reset search_path"]
    ["create index parent_mood on app.parent (mood)"]
    ["create table app.self (id int primary key, parent int references self (id))"]
    ["select schemaname, tablename, indexname from pg_indexes where schemaname = 'app' order by 3"]
    ["select table_schema, table_name, column_name, column_default, udt_schema, udt_name from information_schema.columns where table_schema = 'app' order by 2, 3"]
    ["select constraint_schema, constraint_name, table_schema, table_name, constraint_type from information_schema.table_constraints where table_name in ('parent', 'child', 'self') and constraint_type <> 'CHECK' order by 2"]
    ["select constraint_schema, constraint_name, unique_constraint_schema, unique_constraint_name from information_schema.referential_constraints where constraint_name like 'child%'"]
    ["select schemaname, tablename from pg_tables where schemaname = 'app' order by 2"]
    ["select schemaname, viewname from pg_views where schemaname = 'app'"]
    ["select schemaname, sequencename from pg_sequences where schemaname = 'app' order by 2"]
    ["select sequence_schema, sequence_name from information_schema.sequences where sequence_schema = 'app' order by 2"]
    ["with parent as (select 42 as id) select * from parent"]
    ["with t as (select 1 as x) select * from app.parent p where p.id = 1"]]
   :schemas ["app"]))

(deftest drop-schema
  (same-steps
   [["create schema app"]
    ["create schema empty"]
    ["drop schema empty"]
    ["drop schema empty"]
    ["drop schema if exists empty"]
    ["create table app.parent (id int primary key)"]
    ["create type app.mood as enum ('sad')"]
    ["create sequence app.counter"]
    ["create table child (id int, parent_id int references app.parent (id), m app.mood, n int default nextval('app.counter'))"]
    ["create view parents as select * from app.parent"]
    ["drop schema app"]
    ["drop schema app restrict"]
    ["drop schema app cascade"]
    ["select table_schema, table_name from information_schema.tables where table_schema in ('app', 'public') order by 2"]
    ["select column_name from information_schema.columns where table_name = 'child' order by 1"]
    ["insert into child values (1, 99)"]
    ["select * from app.parent"]
    ["create table app.t (id int)"]
    ["create schema a"]
    ["create schema b"]
    ["drop schema a, b"]
    ["select count(*) from information_schema.schemata where schema_name in ('a', 'b')"]]
   :schemas ["app" "empty" "a" "b"]))

(deftest rename-schema
  (same-steps
   [["create schema app"]
    ["create type app.mood as enum ('sad', 'happy')"]
    ["create table app.parent (id serial primary key, mood app.mood)"]
    ["create table child (id int primary key, parent_id int references app.parent (id))"]
    ["create view app.parents as select id from app.parent"]
    ["create index parent_mood on app.parent (mood)"]
    ["alter schema app rename to main"]
    ["select * from app.parent"]
    ["insert into main.parent (mood) values ('happy') returning *"]
    ["insert into child values (1, 1)"]
    ["insert into child values (2, 5)"]
    ["select * from main.parents"]
    ["select 'sad'::main.mood"]
    ["select pg_get_serial_sequence('main.parent', 'id')"]
    ["select schemaname, indexname from pg_indexes where schemaname = 'main' order by 2"]
    ["select table_name, column_default, udt_schema from information_schema.columns where table_schema = 'main' order by 1, 2"]
    ["create schema other"]
    ["alter schema main rename to other"]
    ["alter schema nope rename to whatever"]
    ["alter schema main rename to pg_main"]]
   :schemas ["app" "main" "other"]))

(deftest set-schema
  (same-steps
   [["create schema app"]
    ["create type mood as enum ('sad', 'happy')"]
    ["create table parent (id serial primary key, mood mood, code text unique)"]
    ["create index parent_mood on parent (mood)"]
    ["create table child (id int, parent_id int references parent (id))"]
    ["create view parents as select id, mood from parent"]
    ["insert into parent (mood, code) values ('sad', 'a')"]
    ["alter table parent set schema app"]
    ["select * from parent"]
    ["select * from app.parent"]
    ["select * from parents"]
    ["insert into app.parent (mood, code) values ('happy', 'b') returning id"]
    ["insert into app.parent (mood, code) values ('happy', 'b')"]
    ["insert into child values (1, 2)"]
    ["insert into child values (2, 7)"]
    ["select schemaname, tablename, indexname from pg_indexes where tablename = 'parent' order by 3"]
    ["select schemaname, sequencename from pg_sequences where sequencename = 'parent_id_seq'"]
    ["select column_default from information_schema.columns where table_name = 'parent' and column_name = 'id'"]
    ["alter type mood set schema app"]
    ["select udt_schema, udt_name from information_schema.columns where table_name = 'parent' and column_name = 'mood'"]
    ["select 'sad'::app.mood"]
    ["select 'sad'::mood"]
    ["alter view parents set schema app"]
    ["select * from app.parents order by id"]
    ["create sequence counter"]
    ["alter sequence counter set schema app"]
    ["select nextval('app.counter')"]
    ["alter sequence app.parent_id_seq set schema public"]
    ["alter table child set schema missing"]
    ["alter table missing set schema app"]
    ["alter table if exists missing set schema app"]
    ["create table app.child (id int)"]
    ["alter table child set schema app"]]
   :schemas ["app"]))

(deftest create-schema-with-elements
  (same-steps
   [["create schema app
       create table parent (id int primary key, name text)
       create table child (id int, parent_id int references parent (id))
       create view names as select name from parent
       create index parent_name on parent (name)"]
    ["insert into app.parent values (1, 'Jane Doe')"]
    ["insert into app.child values (1, 1)"]
    ["select * from app.names"]
    ["select table_schema, table_name from information_schema.tables where table_schema = 'app' order by 2"]
    ["select schemaname, indexname from pg_indexes where schemaname = 'app' order by 2"]
    ["show search_path"]
    ["create schema other create table public.t (id int)"]
    ["select count(*) from information_schema.schemata where schema_name = 'other'"]
    ["create schema if not exists more create table t (id int)"]]
   :schemas ["app" "other" "more"]))

(deftest with-upsert-into-schema
  (same-steps
   [["create schema app"]
    ["create table app.port (id uuid primary key, slot_id uuid, inside int, outside int)"]
    [(str "with existing as (select id from app.port where slot_id = ?::uuid limit 1) "
          "insert into app.port (id, slot_id, inside, outside) "
          "values (coalesce((select id from existing), ?::uuid), ?::uuid, ?, ?) "
          "on conflict (id) do update set inside = excluded.inside, outside = excluded.outside "
          "returning id")
     "00000000-0000-0000-0000-000000000003" "00000000-0000-0000-0000-000000000004" "00000000-0000-0000-0000-000000000003" 5 7]
    [(str "with existing as (select id from app.port where slot_id = ?::uuid limit 1) "
          "insert into app.port (id, slot_id, inside, outside) "
          "values (coalesce((select id from existing), ?::uuid), ?::uuid, ?, ?) "
          "on conflict (id) do update set inside = excluded.inside, outside = excluded.outside "
          "returning id")
     "00000000-0000-0000-0000-000000000003" "00000000-0000-0000-0000-000000000005" "00000000-0000-0000-0000-000000000003" 6 8]
    ["select * from app.port"]]
   :schemas ["app"]))

(deftest data-modifying-with
  (same-steps
   [["create schema topo"]
    ["create schema aug"]
    ["create table topo.slot (id int primary key, status text, num int)"]
    ["create table aug.port (id int primary key, slot_id int references topo.slot (id))"]
    ["create table aug.link (id int primary key, port_id int references aug.port (id))"]
    ["insert into topo.slot values (1, 'Designed', 1), (2, 'Designed', 2), (3, 'Built', 3), (4, 'Designed', 4)"]
    ["insert into aug.port values (10, 1), (20, 2), (30, 3), (40, 4)"]
    ["insert into aug.link values (100, 10), (200, 20), (300, 30)"]
    [(str "with removed as (select s.id from topo.slot s where s.status = 'Designed' and s.num not in (?, ?)), "
          "unlink as (update aug.link l set port_id = null where l.port_id in "
          "(select p.id from aug.port p where p.slot_id in (select id from removed))), "
          "del_ports as (delete from aug.port where slot_id in (select id from removed)) "
          "delete from topo.slot where id in (select id from removed) returning id")
     4 9]
    ["select * from topo.slot order by id"]
    ["select * from aug.port order by id"]
    ["select * from aug.link order by id"]
    ;; written in the other order, the foreign keys still hold once the statement ends
    [(str "with del_ports as (delete from aug.port where slot_id = 4), "
          "unlink as (update aug.link set port_id = null where port_id = 40 returning id) "
          "delete from topo.slot where id = 4 returning id")]
    ["select * from topo.slot order by id"]
    [(str "with added as (insert into topo.slot values (5, 'Designed', 5), (6, 'Built', 6) returning id, num) "
          "insert into aug.port select id * 10, id from added returning *")]
    ["with moved as (delete from aug.link where port_id is null returning id) select count(*) from moved"]
    ["select * from aug.link order by id"]
    ["with changed (slot) as (update topo.slot set status = 'Built' where id = 5 returning id) select slot from changed"]
    ["with bad as (insert into aug.port values (99, 42)) select 1"]
    ["select count(*) from aug.port where id = 99"]
    ["select * from (with x as (delete from aug.port returning id) select * from x) sub"]]
   :schemas ["topo" "aug"]))

(deftest qualified-functions
  (same-steps
   [["select pg_catalog.lower('ABC'), pg_catalog.length('abc')"]
    ["select pg_catalog.count(*) from (values (1), (2)) v (x)"]
    ["select public.lower('ABC')"]
    ["select app.lower('ABC')"]]
   :schemas []))
