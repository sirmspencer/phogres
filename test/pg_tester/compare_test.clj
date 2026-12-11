(ns pg-tester.compare-test
  "every test here runs against real postgres and pg-tester and expects identical results"
  (:require [clojure.test :refer [deftest is testing]]
            [next.jdbc :as jdbc]
            [next.jdbc.sql :as sql]
            [next.jdbc.types :as jdbc-types]
            [pg-tester.harness :refer [q same same-steps]])
  (:import [java.sql Timestamp]
           [java.time LocalDate LocalDateTime OffsetDateTime ZoneOffset]))

(def users-ddl
  ["create table users (id serial primary key, email varchar(50) not null unique, name text, active boolean default true)"])

(deftest create-insert-select
  (let [results (same-steps
                 [users-ddl
                  ["insert into users (email, name) values ('a@example.com', 'Jane Doe')"]
                  ["insert into users (email, name, active) values (?, ?, ?), (?, ?, ?)"
                   "b@example.com" "John Doe" false "c@example.com" nil true]
                  ["select * from users order by id"]
                  ["select id, name as full_name from users where active = true order by id desc"]
                  ["select u.email from users u where u.name is null"]])]
    (testing "sanity: data actually came back"
      (is (= 4 (count (nth results 3)))))))

(deftest literal-selects
  (same-steps
   [["select 1"]
    ["select 2147483648"]
    ["select 1.50"]
    ["select 'a'"]
    ["select true, null"]
    ["select 1 as one, 'x' as letter"]
    ["select ?" 42]
    ["select ?" "text"]
    ["select ?::int" "7"]
    ["select '12'::bigint, 3::text, 'yes'::boolean"]
    ["select -5, -2.5"]
    ["select coalesce(null, 'b')"]
    ["select lower('ABC'), upper('abc')"]]))

(deftest types-round-trip
  (same-steps
   [["create table t (i int, s smallint, b bigint, n numeric(10,2), nn numeric, r real, d double precision, v varchar(5), c char(3), tx text, bo boolean, u uuid, ts timestamp, tz timestamptz, dt date)"]
    ["insert into t values (1, 2, 3, 1.5, 2.25, 1.5, 2.5, 'abc', 'ab', 'text', true, 'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11', '2024-01-02 03:04:05.123456', '2024-01-02 03:04:05+00', '2024-01-02')"]
    ["insert into t (i, b, n, nn, d, bo, u, ts, tz, dt) values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
     10 20 3.14159M 1.5 2.5 false #uuid "b0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11"
     (Timestamp/valueOf "2024-05-06 07:08:09.5") (OffsetDateTime/of 2024 5 6 7 8 9 0 ZoneOffset/UTC) (LocalDate/of 2024 5 6)]
    ["insert into t (ts, tz) values (?, ?)" (LocalDateTime/of 2024 1 1 0 0) (LocalDateTime/of 2024 1 1 0 0)]
    ["select * from t"]
    ["select i from t where u = 'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11'"]
    ["select i from t where u = ?" #uuid "b0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11"]
    ["select i from t where ts > '2024-03-01'"]
    ["select i from t where n = 1.50"]]))

(deftest serial-and-generated-keys
  (same-steps
   [users-ddl
    ["insert into users (email) values ('a@example.com') returning id, email"]
    ["insert into users (email) values ('b@example.com'), ('c@example.com') returning *"]
    {:sql ["insert into users (email) values (?)" "d@example.com"] :opts {:return-keys true}}
    {:sql ["insert into users (email) values (?)" "e@example.com"] :opts {:return-keys ["id"]}}
    ["insert into users (id, email) values (100, 'f@example.com')"]
    ["insert into users (email) values ('g@example.com') returning id"]])
  (same (fn [con]
          (jdbc/execute! con users-ddl)
          [(sql/insert! con :users {:email "a@example.com" :name "Jane Doe"})
           (sql/insert! con :users {:email "b@example.com"})
           (sql/query con ["select id, email from users order by id"])])))

(deftest defaults
  (same-steps
   [["create table d (id int generated always as identity, n int default -1, s text default 'none', b boolean not null default false, ts timestamptz default now())"]
    ["insert into d (n) values (5)"]
    ["insert into d (n, s) values (default, default)"]
    ["insert into d values (default)"]
    ["select id, n, s, b, ts is not null as has_ts from d order by id"]
    ["insert into d (id) values (1)"]]))

(deftest where-and-ordering
  (same-steps
   [["create table p (id int primary key, name text, score int)"]
    ["insert into p values (1, 'a', 10), (2, 'b', null), (3, 'c', 30), (4, 'd', 20), (5, null, 10)"]
    ["select id from p where score > 10 and name <> 'c' order by id"]
    ["select id from p where score = 10 or name = 'b' order by id"]
    ["select id from p where not (score >= 20) order by id"]
    ["select id from p where score is null"]
    ["select id from p where score <= ? order by id" 20]
    ["select id, score from p order by score"]
    ["select id, score from p order by score desc"]
    ["select id, score from p order by score asc nulls first"]
    ["select id, score from p order by score desc nulls last, id desc"]
    ["select id, score as s from p order by s, id"]
    ["select id, name from p order by 2, 1"]
    ["select id from p order by id limit 2"]
    ["select id from p order by id limit 2 offset 3"]
    ["select id from p order by id offset ?" 4]]))

(deftest errors
  (same-steps
   [users-ddl
    ["select * from missing"]
    users-ddl
    ["create table if not exists users (id int)"]
    ["select nope from users"]
    ["select x.id from users u"]
    ["insert into users (email) values (null)"]
    ["insert into users (name) values ('x')"]
    ["insert into users (email) values ('a@example.com')"]
    ["insert into users (email) values ('a@example.com')"]
    ["insert into users (id, email) values (1, 'b@example.com')"]
    ["insert into users (email) values ('this-is-a-very-long-email-address-that-will-not-fit@example.com')"]
    ["insert into users (email, active) values ('c@example.com', 'maybe')"]
    ["insert into users (email, active) values ('c@example.com', 1)"]
    ["insert into users (email, nope) values ('c@example.com', 1)"]
    ["insert into users (email, email) values ('c@example.com', 'd@example.com')"]
    ["insert into users (email) values ('c@example.com', 'x')"]
    ["select 'abc'::int"]
    ["select 2147483648::int"]
    ["select * from users where name = 1"]
    ["select * from users where id = ?" "1"]
    ["select nofn()"]
    ["drop table missing"]
    ["drop table if exists missing"]
    ["drop table users"]
    ["select * from users"]]))

(deftest unique-constraints
  (same-steps
   [["create table k (a int, b int, c text, primary key (a, b), unique (c))"]
    ["insert into k values (1, 1, 'x'), (1, 2, null), (2, 1, null)"]
    ["insert into k values (1, 1, 'y')"]
    ["insert into k values (3, 3, 'x')"]
    ["insert into k values (4, 4, 'z'), (5, 5, 'z')"]
    ["insert into k values (null, 1, 'w')"]
    ["select * from k order by a, b"]]))

(deftest transactions
  (testing "commit keeps changes, rollback discards them"
    (same (fn [con]
            (jdbc/execute! con users-ddl)
            (jdbc/with-transaction [tx con]
              (jdbc/execute! tx ["insert into users (email) values ('a@example.com')"]))
            (jdbc/with-transaction [tx con {:rollback-only true}]
              (jdbc/execute! tx ["insert into users (email) values ('b@example.com')"]))
            (q con ["select email from users"]))))
  (testing "an error aborts the transaction until rollback"
    (same (fn [con]
            (jdbc/execute! con users-ddl)
            (.setAutoCommit con false)
            (let [results [(q con ["insert into users (email) values ('a@example.com')"])
                           (q con ["insert into users (email) values ('a@example.com')"])
                           (q con ["select * from users"])]]
              (.rollback con)
              (.setAutoCommit con true)
              (conj results (q con ["select * from users"]))))))
  (testing "ddl is transactional"
    (same (fn [con]
            (jdbc/with-transaction [tx con {:rollback-only true}]
              (jdbc/execute! tx users-ddl))
            (q con ["select * from users"])))))

(deftest drop-and-recreate
  (same-steps
   [["create table a (x int)"]
    ["create table b (x int)"]
    ["drop table a, b"]
    ["select * from a"]
    ["create table a (x serial)"]
    ["insert into a values (default) returning x"]]))

(deftest index-lookups
  (same-steps
   [["create table ix (id int primary key, code numeric(6,2) unique, u uuid unique, a int, b text, c char(3) unique, unique (a, b))"]
    ["insert into ix values (1, 1.5, 'a0eebc99-9c0b-4ef8-bb6d-6bb9bd380a11', 1, 'x', 'ab'), (2, 2, null, 1, 'y', null), (3, null, null, null, 'x', null)"]
    ["select id from ix where id = 1"]
    ["select id from ix where id = ?" 2]
    ["select id from ix where id = ?" (int 2)]
    ["select id from ix where id = 2.0"]
    ["select id from ix where id = 1.5"]
    ["select id from ix where id = ?" 2.0]
    ["select id from ix where id = '3'"]
    ["select id from ix where id = 'x'"]
    ["select id from ix where id = ?" "1"]
    ["select id from ix where id = null"]
    ["select id from ix where id = ?" nil]
    ["select id from ix where id = 99"]
    ["select id from ix where 1 = id"]
    ["select id from ix where id = 1 and b = 'nope'"]
    ["select id from ix where code = 1.50"]
    ["select id from ix where code = 2"]
    ["select id from ix where code = ?" 1.5M]
    ["select id from ix where u = 'A0EEBC99-9C0B-4EF8-BB6D-6BB9BD380A11'"]
    ["select id from ix where a = 1 and b = 'y'"]
    ["select id from ix where a = 1"]
    ["select id from ix where c = 'ab'"]
    ["select id from ix where c = 'ab '"]
    ["insert into ix (id, code) values (4, 1.50)"]
    ["insert into ix (id, a, b) values (5, 1, 'x')"]
    ["insert into ix (id, a, b) values (6, null, 'x')"]
    ["select id from ix order by id"]]))

(deftest update-and-delete
  (same-steps
   [users-ddl
    ["insert into users (email, name) values ('a@example.com', 'Jane Doe'), ('b@example.com', 'John Doe'), ('c@example.com', null)"]
    ["update users set name = upper(name) where id = 1"]
    ["update users set active = false, name = coalesce(name, 'unknown') where name is null returning id, name, active"]
    ["update users set name = ? where email = ?" "Janet Doe" "a@example.com"]
    ["update users set name = 'nobody' where id = 999"]
    ["select * from users order by id"]
    ["update users set email = 'b@example.com' where id = 1"]
    ["update users set email = null where id = 1"]
    ["update users set nope = 1"]
    ["update users set name = 'x', name = 'y'"]
    ["update users u set name = u.email where u.id = 2 returning u.name"]
    ["update users set active = default where id = 3 returning active"]
    ["update users set id = id + 10 returning id"]
    ["select id from users where id = 11"]
    ["delete from users where id = 12 returning email"]
    ["delete from users where name like '%Doe%'"]
    ["select * from users order by id"]
    ["insert into users (email) values ('a@example.com') returning id"]
    ["delete from users"]
    ["select * from users"]]))

(deftest update-swaps-and-generated-keys
  (same-steps
   [["create table s (id int primary key, a int, b int)"]
    ["insert into s values (1, 10, 20)"]
    ["update s set a = b, b = a"]
    ["select * from s"]
    {:sql ["update s set a = ? where id = 1" 5] :opts {:return-keys true}}
    {:sql ["delete from s where id = 1"] :opts {:return-keys true}}]))

(deftest truncate-tables
  (same-steps
   [users-ddl
    ["create table t2 (id serial primary key, v text)"]
    ["insert into users (email) values ('a@example.com'), ('b@example.com')"]
    ["insert into t2 (v) values ('x')"]
    ["truncate users"]
    ["insert into users (email) values ('a@example.com') returning id"]
    ["truncate table users, t2 restart identity cascade"]
    ["insert into users (email) values ('a@example.com') returning id"]
    ["insert into t2 (v) values ('y') returning id"]
    ["truncate missing"]]))

(deftest truncate-restart-identity-rolls-back
  (same (fn [con]
          (jdbc/execute! con users-ddl)
          (jdbc/execute! con ["insert into users (email) values ('a@example.com'), ('b@example.com')"])
          (jdbc/with-transaction [tx con {:rollback-only true}]
            (jdbc/execute! tx ["truncate users restart identity"]))
          [(q con ["select id from users order by id"])
           (q con ["insert into users (email) values ('c@example.com') returning id"])])))

(deftest operators
  (same-steps
   [["create table o (id int primary key, name text, qty int, price numeric(10,2), ratio double precision, born date, code char(3))"]
    ["insert into o values (1, 'Apple', 3, 1.25, 0.5, '2020-01-15', 'ab'), (2, 'banana', 0, 0.50, 1.5, '2021-06-01', 'cd'), (3, 'Cherry pie', null, 10.00, null, null, null), (4, '50% off', 7, 2.00, 2.0, '2019-12-31', 'x')"]
    ["select id from o where id in (1, 3, 99) order by id"]
    ["select id from o where id not in (1, 3) order by id"]
    ["select id from o where qty in (3, null) order by id"]
    ["select id from o where qty not in (3, null) order by id"]
    ["select id from o where id in (?, ?) order by id" 2 4]
    ["select id from o where name like 'C%'"]
    ["select id from o where name like '%an%' order by id"]
    ["select id from o where name like '_pple'"]
    ["select id from o where name ilike 'APPLE'"]
    ["select id from o where name not like '%e%' order by id"]
    ["select id from o where name like '50!% %' escape '!'"]
    ["select id from o where name like '50\\% %'"]
    ["select id from o where name like ?" "%pie"]
    ["select id from o where code like 'ab'"]
    ["select id from o where qty between 1 and 5 order by id"]
    ["select id from o where qty not between 1 and 5 order by id"]
    ["select id from o where born between '2020-01-01' and '2021-12-31' order by id"]
    ["select id, qty + 1, qty - 1, qty * 2, qty / 2, qty % 2 from o order by id"]
    ["select price + 1, price * 2, price / 3, price - qty, price % 1 from o order by id"]
    ["select ratio * 2, ratio + qty, ratio / 4 from o order by id"]
    ["select 1 + 2, 7 / 2, -7 / 2, 7 % 3, -7 % 3, 1.0 / 3, 10 / 4.0, 2.5 * 4, 1 + 2.5"]
    ["select 2147483647 + 1"]
    ["select 1 / 0"]
    ["select 1.0 / 0"]
    ["select 9223372036854775807 + 1"]
    ["select '2' + 3, 3 * '4'"]
    ["select 'a' + 1"]
    ["select born + 1, born - 1, born - date '2020-01-01' from o order by id"]
    ["select name || '!', name || qty, 'x' || null, code || '|' from o order by id"]
    ["select 1 || 2"]
    ["select id, case when qty > 2 then 'many' when qty > 0 then 'some' else 'none' end from o order by id"]
    ["select id, case qty when 3 then 'three' when 0 then 'zero' end as label from o order by id"]
    ["select case when true then 1 else 2.5 end"]
    ["select case when true then 1 else 'x' end"]
    ["select case when false then 1 end"]
    ["select coalesce(qty, 0) + 1, coalesce(ratio, qty, 0) from o order by id"]
    ["select id from o where qty * 2 > 5 order by id"]
    ["select id from o where (qty + 1) * 2 = 8"]
    ["select id from o order by price * -1"]]))

(def sales-steps
  [["create table sales (id serial primary key, region text, rep text, amount numeric(10,2), qty int, big bigint, ratio double precision, ok boolean)"]
   ["insert into sales (region, rep, amount, qty, big, ratio, ok) values ('east', 'ann', 10.50, 1, 100, 0.5, true), ('east', 'bob', 20.25, 2, 200, 1.5, true), ('west', 'ann', 5.00, null, 300, null, false), ('west', 'cat', 7.75, 4, null, 2.0, true), ('north', null, null, 5, 500, 1.0, null)"]])

(deftest aggregates
  (same-steps
   (into sales-steps
         [["select count(*), count(rep), count(distinct rep), count(amount) from sales"]
          ["select sum(qty), sum(amount), sum(big), sum(ratio), avg(qty), avg(amount), avg(big), avg(ratio) from sales"]
          ["select min(amount), max(amount), min(rep), max(rep), min(qty), max(ratio) from sales"]
          ["select bool_and(ok), bool_or(ok), every(ok) from sales"]
          ["select string_agg(rep, ',') from sales"]
          ["select string_agg(distinct rep, '|') from sales"]
          ["select count(*), sum(qty), avg(amount), max(rep) from sales where id > 100"]
          ["select count(*) from sales where region = 'east'"]
          ["select sum(distinct qty), avg(distinct qty) from sales"]
          ["select count(*) + 1, sum(qty) * 2 from sales"]
          ["select count(*)"]
          ["select sum(rep) from sales"]
          ["select count(*) from sales where count(*) > 1"]
          ["select sum(count(*)) from sales"]
          ["select rep, count(*) from sales"]
          ["select lower(region), count(*) from sales"]])))

(deftest group-by-having
  (same-steps
   (into sales-steps
         [["select region, count(*), sum(amount) from sales group by region order by region"]
          ["select region, rep, sum(qty) from sales group by region, rep order by region, rep"]
          ["select rep, count(*) as n from sales group by rep order by n desc, rep nulls first"]
          ["select region, count(*) from sales group by 1 order by 1"]
          ["select region as r, max(amount) from sales group by r order by r"]
          ["select lower(region), count(*) from sales group by lower(region) order by 1"]
          ["select region, count(*) from sales group by region having count(*) > 1 order by region"]
          ["select region from sales group by region having sum(amount) > 10 order by region"]
          ["select region, sum(qty) from sales where ok group by region order by sum(qty) desc"]
          ["select id, region, amount from sales group by id order by id"]
          ["select region, rep from sales group by region order by region"]
          ["select region, count(*) from sales group by region having rep = 'ann'"]
          ["select count(*) from sales group by region order by 1"]
          ["select region, count(*) from sales where id > 100 group by region"]
          ["select qty is null, count(*) from sales group by qty is null order by 1"]
          ["select region, count(*) from sales group by count(*)"]
          ["select region, count(*) from sales group by 9"]])))

(deftest distinct-queries
  (same-steps
   (into sales-steps
         [["select distinct region from sales order by region"]
          ["select distinct region, rep from sales order by region, rep"]
          ["select distinct ok from sales order by ok nulls first"]
          ["select distinct region from sales order by rep"]
          ["select distinct on (region) region, rep, amount from sales order by region, amount desc"]
          ["select distinct on (region) region, rep from sales order by region, rep nulls last"]
          ["select distinct region from sales order by 1 limit 2 offset 1"]
          ["select count(distinct region) from sales"]])))

(def shop-steps
  [["create table customers (id int primary key, name text, city text)"]
   ["create table orders (id int primary key, customer_id int, total numeric(10,2), status text)"]
   ["create table cities (city text, region text)"]
   ["insert into customers values (1, 'Jane Doe', 'Springfield'), (2, 'John Doe', 'Shelbyville'), (3, 'Alex Roe', null), (4, 'Sam Poe', 'Springfield')"]
   ["insert into orders values (10, 1, 9.99, 'paid'), (11, 1, 20.00, 'open'), (12, 2, 5.50, 'paid'), (13, 99, 1.00, 'paid'), (14, null, 2.00, 'open')"]
   ["insert into cities values ('Springfield', 'north'), ('Shelbyville', 'south'), ('Ogdenville', 'east')"]])

(deftest joins
  (same-steps
   (into shop-steps
         [["select c.name, o.total from customers c join orders o on o.customer_id = c.id order by o.id"]
          ["select c.name, o.total from customers c inner join orders o on o.customer_id = c.id and o.status = 'paid' order by o.id"]
          ["select c.id, o.id from customers c left join orders o on o.customer_id = c.id order by c.id, o.id"]
          ["select c.id, o.id from customers c right join orders o on o.customer_id = c.id order by o.id"]
          ["select c.id, o.id from customers c full join orders o on o.customer_id = c.id order by c.id nulls first, o.id"]
          ["select c.id, o.id from customers c left join orders o on o.customer_id = c.id where o.id is null order by c.id"]
          ["select c.id, ci.region from customers c cross join cities ci order by c.id, ci.region"]
          ["select c.id, ci.region from customers c, cities ci where c.city = ci.city order by c.id"]
          ["select * from customers c join orders o on o.customer_id = c.id order by o.id"]
          ["select c.*, o.status from customers c join orders o on o.customer_id = c.id order by o.id"]
          ["select c.name, ci.region, o.total from customers c join cities ci on ci.city = c.city left join orders o on o.customer_id = c.id order by c.id, o.id"]
          ["select c.name, count(o.id), sum(o.total) from customers c left join orders o on o.customer_id = c.id group by c.id order by c.id"]
          ["select c.city, count(*) from customers c join orders o on o.customer_id = c.id group by c.city order by c.city"]
          ["select id from customers c join orders o on o.customer_id = c.id"]
          ["select c.id from customers c join orders c on true"]
          ["select x.id from customers c"]
          ["select c.id, o.id from customers c join orders o on o.total > c.id order by c.id, o.id"]
          ["select c.id, o.id from customers c join orders o on o.customer_id = c.id where c.id = ? order by o.id" 1]
          ["select a.id, b.id from customers a join customers b on a.city = b.city and a.id < b.id"]])))

(deftest using-and-natural
  (same-steps
   (into shop-steps
         [["select * from customers join cities using (city) order by id"]
          ["select city, name, region from customers left join cities using (city) order by id"]
          ["select city, region from customers right join cities using (city) order by city"]
          ["select city, name, region from customers full join cities using (city) order by city nulls first, name"]
          ["select customers.city, cities.city from customers join cities using (city) order by 1"]
          ["select * from customers natural join cities order by id"]
          ["select * from customers join cities using (nope)"]])))

(deftest derived-tables
  (same-steps
   (into shop-steps
         [["select * from (select id, name from customers where id < 3) s order by id"]
          ["select s.n, s.c from (select city as c, count(*) as n from customers group by city) s order by s.c nulls first"]
          ["select c.name, t.total from customers c join (select customer_id, sum(total) as total from orders group by customer_id) t on t.customer_id = c.id order by c.id"]
          ["select max(total) from (select customer_id, sum(total) as total from orders group by customer_id) t"]
          ["select * from (select 1 as a, 'x' as b) s"]])))

(deftest insert-select
  (same-steps
   (into shop-steps
         [["create table archive (id serial primary key, customer text, total numeric(10,2), note text default 'copied')"]
          ["insert into archive (customer, total) select c.name, o.total from customers c join orders o on o.customer_id = c.id order by o.id"]
          ["insert into archive (customer, total) select name, 0 from customers where id = ? returning id, customer, note" 4]
          ["insert into archive (customer) select name, city from customers"]
          ["insert into archive (customer, total) select name from customers"]
          ["insert into archive (customer, total) select id, name from customers"]
          ["insert into archive (customer, total) select name, 1 from customers where false"]
          ["select * from archive order by id"]])))

(deftest join-filters-and-outer-joins
  (same-steps
   (into shop-steps
         [["select c.id, o.id from customers c left join orders o on o.customer_id = c.id where c.city = 'Springfield' order by c.id, o.id"]
          ["select c.id, o.id from customers c left join orders o on o.customer_id = c.id where o.status = 'paid' order by c.id"]
          ["select c.id, o.id from customers c left join orders o on o.customer_id = c.id where o.status is null order by c.id"]
          ["select c.id, o.id from customers c right join orders o on o.customer_id = c.id where c.id is null order by o.id"]
          ["select c.id, o.id from customers c right join orders o on o.customer_id = c.id where o.total > 3 order by o.id"]
          ["select c.id, o.id from customers c full join orders o on o.customer_id = c.id where c.city = 'Springfield' or o.status = 'open' order by c.id nulls first, o.id"]
          ["select c.id, o.id from customers c full join orders o on o.customer_id = c.id where c.id > 1 order by c.id, o.id"]
          ["select c.id, ci.region, o.id from customers c left join cities ci on ci.city = c.city join orders o on o.customer_id = c.id where ci.region = 'north' order by o.id"]
          ["select c.id, o.id from customers c left join orders o on o.customer_id = c.id and o.status = 'paid' order by c.id, o.id"]
          ["select c.id, o.id from customers c join orders o on o.customer_id = c.id where c.id = 1 and o.total > 10"]])))

(deftest on-conflict
  (same-steps
   [["create table kv (id int primary key, val int not null default 0, tag text unique, hits int default 0)"]
    ["insert into kv values (1, 10, 'a'), (2, 20, 'b')"]
    ["insert into kv values (1, 99, 'z') on conflict do nothing returning *"]
    ["insert into kv values (1, 99, 'z'), (3, 30, 'c') on conflict (id) do nothing returning id"]
    ["insert into kv values (4, 40, 'a') on conflict (id) do nothing"]
    ["insert into kv values (4, 40, 'a') on conflict on constraint kv_tag_key do nothing"]
    ["insert into kv values (5, 50, 'b') on conflict do nothing"]
    ["insert into kv (id, val) values (1, 5) on conflict (id) do update set val = kv.val + excluded.val, hits = kv.hits + 1 returning *"]
    ["insert into kv as t (id, val) values (2, 5) on conflict (id) do update set val = t.val * excluded.val returning id, val"]
    ["insert into kv (id, val) values (2, 5) on conflict (id) do update set val = kv.val + 1 where kv.val > 1000 returning *"]
    ["insert into kv (id, val) values (2, ?) on conflict (id) do update set val = excluded.val where excluded.val > kv.val returning *" 500]
    ["insert into kv (id, val) values (6, 1), (6, 2) on conflict (id) do update set val = excluded.val"]
    ["insert into kv (id, val, tag) values (7, 1, 'q'), (8, 2, 'q') on conflict (tag) do update set val = excluded.val"]
    ["insert into kv (id, val) values (1, 1) on conflict (id) do update set val = val + 1"]
    ["insert into kv (id, val) values (1, 1) on conflict (val) do nothing"]
    ["insert into kv (id, val) values (1, 1) on conflict (nope) do nothing"]
    ["insert into kv (id, val) values (1, 1) on conflict on constraint nope do nothing"]
    ["insert into kv (id, val) values (1, 1) on conflict (id) do update set tag = 'b'"]
    ["insert into kv (id, val) values (1, 1) on conflict (id) do update set val = null"]
    ["insert into kv (id, val) values (1, 1) on conflict (id) do update set val = default, tag = 'new' returning *"]
    ["insert into kv (id, val, tag) values (9, 1, 'a') on conflict (id) do update set val = 2"]
    ["insert into kv (id, val) select id + 100, val from kv where id < 3 on conflict (id) do nothing returning id"]
    ["insert into kv (id, val) select id, 0 from kv where id < 3 on conflict (id) do update set hits = kv.hits + 10 returning id, hits"]
    ["select * from kv order by id"]]))

(deftest on-conflict-generated-keys
  (same-steps
   [["create table sk (id serial primary key, email text unique, n int default 1)"]
    {:sql ["insert into sk (email) values ('a@example.com'), ('b@example.com')"] :opts {:return-keys true}}
    {:sql ["insert into sk (email) values ('a@example.com') on conflict (email) do update set n = sk.n + 1"] :opts {:return-keys true}}
    {:sql ["insert into sk (email) values ('b@example.com') on conflict do nothing"] :opts {:return-keys true}}
    ["select * from sk order by id"]]))

(defn- batch-error
  [f]
  (try (f)
       (catch java.sql.BatchUpdateException e
         {:batch-error (.getSQLState e) :cause (some-> (.getNextException e) .getSQLState)})))

(deftest batches
  (same
   (fn [con]
     (jdbc/execute! con ["create table b (id serial primary key, email text unique, n int)"])
     [(vec (jdbc/execute-batch! con "insert into b (email, n) values (?, ?)"
                                [["a@example.com" 1] ["b@example.com" 2] ["c@example.com" 3]] {}))
      (jdbc/execute-batch! con "insert into b (email, n) values (?, ?)"
                           [["d@example.com" 4] ["e@example.com" 5]] {:return-keys true})
      (vec (jdbc/execute-batch! con "update b set n = n + ? where n > ?" [[10 3] [100 100]] {}))
      (vec (jdbc/execute-batch! con "insert into b (email, n) values (?, ?) on conflict (email) do nothing"
                                [["a@example.com" 9] ["f@example.com" 6]] {}))
      (batch-error #(jdbc/execute-batch! con "insert into b (email, n) values (?, ?)"
                                         [["g@example.com" 7] ["a@example.com" 8]] {}))
      (batch-error #(jdbc/execute-batch! con "insert into b (email, n) values (?, ?)"
                                         [["h@example.com" 7] ["i@example.com" "x"]] {}))
      (with-open [stmt (.createStatement ^java.sql.Connection con)]
        (.addBatch stmt "insert into b (email, n) values ('j@example.com', 1)")
        (.addBatch stmt "delete from b where n = 1")
        (vec (.executeBatch stmt)))
      (with-open [stmt (.createStatement ^java.sql.Connection con)]
        (vec (.executeBatch stmt)))
      (jdbc/execute! con ["select id, email, n from b order by id"])])))

(deftest batches-in-transactions
  (same
   (fn [con]
     (jdbc/execute! con ["create table b (id int primary key)"])
     (let [failed (jdbc/with-transaction [tx con]
                    (jdbc/execute-batch! tx "insert into b values (?)" [[1] [2]] {})
                    (batch-error #(jdbc/execute-batch! tx "insert into b values (?)" [[3] [1]] {})))]
       [failed (jdbc/execute! con ["select * from b order by id"])]))))

(deftest subqueries
  (same-steps
   (into shop-steps
         [["select id from customers where id in (select customer_id from orders) order by id"]
          ["select id from customers where id not in (select customer_id from orders) order by id"]
          ["select id from customers where id not in (select customer_id from orders where customer_id is not null) order by id"]
          ["select id from customers where id in (select customer_id from orders where status = ?) order by id" "paid"]
          ["select id from customers where city in (select city from cities where region = 'north') order by id"]
          ["select id from customers where exists (select 1 from orders o where o.customer_id = customers.id) order by id"]
          ["select c.id from customers c where not exists (select * from orders o where o.customer_id = c.id and o.status = 'open') order by c.id"]
          ["select id, (select count(*) from orders o where o.customer_id = c.id) from customers c order by id"]
          ["select id, (select sum(total) from orders o where o.customer_id = c.id) as spent from customers c order by spent desc nulls last, id"]
          ["select (select max(total) from orders), (select 'x'), (select null)"]
          ["select id from orders where total > (select avg(total) from orders) order by id"]
          ["select id from orders where total >= all (select total from orders) order by id"]
          ["select id from orders where total > any (select total from orders where status = 'paid') order by id"]
          ["select id from orders where customer_id = some (select id from customers where city = 'Springfield') order by id"]
          ["select id from orders where customer_id <> all (select id from customers) order by id"]
          ["select id from orders where customer_id = all (select id from customers where id > 100) order by id"]
          ["select id from customers c where (select count(*) from orders o where o.customer_id = c.id and o.total > (select min(total) from orders o2 where o2.customer_id = c.id)) > 0"]
          ["select c.city, count(*) from customers c where c.id in (select customer_id from orders) group by c.city order by c.city"]
          ["select customer_id, count(*) from orders group by customer_id having count(*) > (select count(*) from cities) - 2 order by customer_id"]
          ["select c.id, o.id from customers c join orders o on o.customer_id = c.id where o.total = (select max(total) from orders o2 where o2.customer_id = c.id) order by c.id"]
          ["select id from customers where id = (select customer_id from orders)"]
          ["select id from customers where id = (select id, name from customers)"]
          ["select id from customers where id in (select id, name from customers)"]
          ["select id from customers where id in (select name from customers)"]
          ["select id from customers where (select nope from orders) is null"]
          ["select id from customers c where exists (select 1 from orders where orders.customer_id = c.nope)"]
          ["update orders set total = (select count(*) from customers c where c.id = orders.customer_id) where status = 'open' returning id, total"]
          ["delete from orders where customer_id not in (select id from customers) returning id"]
          ["insert into cities select city, 'west' from customers where city is not null and city not in (select city from cities) returning *"]
          ["select * from orders order by id"]])))

(deftest correlated-subqueries
  (same-steps
   (into shop-steps
         [["select o.id from orders o where exists (select 1 from orders o2 where o2.customer_id = o.customer_id and o2.status = o.status and o2.id <> o.id) order by o.id"]
          ["select o.id, (select count(*) from customers c where c.id = o.customer_id) from orders o order by o.id"]
          ["select c.id from customers c where exists (select 1 from orders o where o.customer_id = c.id and o.total > c.id * 5) order by c.id"]
          ["select c.id from customers c where 1 = (select count(*) from orders o where c.id = o.customer_id and o.status = ?) order by c.id" "paid"]
          ["select c.id, (select max(o.total) from orders o join customers c2 on c2.id = o.customer_id where c2.city = c.city) from customers c order by c.id"]
          ["select c.id from customers c where c.city in (select ci.city from cities ci where ci.city = c.city and exists (select 1 from orders o where o.customer_id = c.id)) order by c.id"]
          ["select c.id, (select string_agg(o.status, ',') from (select * from orders o where o.customer_id = c.id order by o.id) o) from customers c order by c.id"]
          ["select c.city, (select count(*) from customers c2 where c2.city = c.city) from customers c group by c.city order by c.city"]])))

(deftest set-operations
  (same-steps
   (into shop-steps
         [["select city from customers union select city from cities order by city nulls first"]
          ["select city from customers union all select city from cities order by 1"]
          ["select city from customers intersect select city from cities order by city"]
          ["select city from customers except select city from cities order by city"]
          ["select city from cities except select city from customers order by city"]
          ["select customer_id from orders intersect all select customer_id from orders where status = 'paid' order by 1"]
          ["select customer_id from orders except all select id from customers order by 1"]
          ["select status from orders except all select 'paid' order by 1"]
          ["select 1 as n union select 2 union all select 1 order by n desc"]
          ["select 1 union select 2 intersect select 2 order by 1"]
          ["select 1 except select 1 union select 3"]
          ["select id, total from orders where status = 'paid' union select id, total from orders where total > 10 order by total desc, id limit 2 offset 1"]
          ["select 1 union select 2.5 order by 1"]
          ["select 'a' union select 'b' order by 1"]
          ["select null union select 1 order by 1"]
          ["select id from customers union select name from customers"]
          ["select 1 union select 'x'"]
          ["select 1, 2 union select 1"]
          ["select id from customers union select id from orders order by id + 1"]
          ["select id from customers union select id from orders order by nope"]
          ["select id from customers union select id from orders order by 3"]
          ["(select id from orders order by id desc limit 2) union all (select id from customers order by id limit 1) order by 1"]
          ["select * from (select id from customers union select customer_id from orders) u order by id nulls first"]
          ["select count(*) from (select city from customers union select city from cities) u"]
          ["select id from customers where id in (select customer_id from orders union select 3) order by id"]
          ["insert into cities select 'Capital City', 'west' union select 'Ogdenville', 'east' except select city, region from cities returning *"]])))

(deftest common-table-expressions
  (same-steps
   (into shop-steps
         [["with paid as (select * from orders where status = 'paid') select customer_id, count(*) from paid group by customer_id order by customer_id"]
          ["with a as (select id from customers), b as (select id from a where id > 2) select * from b order by id"]
          ["with t(x, y) as (select id, name from customers) select x, y from t where x = 1"]
          ["with t(x) as (select id, name from customers) select * from t where x = 1"]
          ["with t(x, y, z) as (select id, name from customers) select * from t"]
          ["with orders as (select 1 as id) select * from orders"]
          ["with c as (select * from customers) select c.name, o.id from c join orders o on o.customer_id = c.id order by o.id"]
          ["with c as (select * from customers) select (select count(*) from c), (select max(id) from c c2 where c2.city = 'Springfield')"]
          ["select id, (with x as (select count(*) n from orders o where o.customer_id = c.id) select n from x) from customers c order by id"]
          ["with recursive n(i) as (select 1 union all select i + 1 from n where i < 10) select sum(i), count(*) from n"]
          ["with recursive n(i) as (select 1 union select i % 3 + 1 from n) select * from n order by i"]
          ["with recursive chain(id, depth) as (select id, 0 from customers where id = 1 union all select c.id, ch.depth + 1 from chain ch join customers c on c.id = ch.id + 1 where ch.depth < 5) select * from chain order by depth"]
          ["with recursive r as (select 1 as x) select * from r"]
          ["with x as (select ? as v) select v from x" "hello"]
          ["with x as (select 99 as id) insert into orders (id, customer_id, total, status) select id, 1, 3.50, 'open' from x returning id, status"]
          ["with gone as (select id from orders where status = 'open') delete from orders where id in (select id from gone) returning id"]
          ["with r as (select 2 as id) update customers set city = 'Capital City' where id in (select id from r) returning *"]
          ["select * from orders order by id"]])))

(deftest update-from-and-delete-using
  (same-steps
   (into shop-steps
         [["update orders o set status = 'vip' from customers c where c.id = o.customer_id and c.city = 'Springfield' returning o.id, o.status, c.name"]
          ["update orders set total = total + c.id from customers c, cities ci where c.id = orders.customer_id and ci.city = c.city and ci.region = 'south' returning *"]
          ["update orders set total = 0 from customers c where c.city = 'Nowhere'"]
          ["update customers c set city = ci.region from cities ci join customers c2 on c2.city = ci.city where c.id = c2.id and c.id < 3 returning c.id, c.city"]
          ["update orders set status = s.v from (select 'x' as v, 10 as id union all select 'y', 10) s where s.id = orders.id"]
          ["update orders set total = nope.x from customers c where c.id = orders.customer_id"]
          ["delete from orders o using customers c where c.id = o.customer_id and c.name = 'John Doe' returning o.id, c.name"]
          ["delete from orders using customers c, cities ci where c.id = orders.customer_id and ci.city = c.city returning orders.id"]
          ["select * from orders order by id"]
          ["select c.id, o.id from customers c, orders o where o.customer_id = c.id order by c.id, o.id"]
          ["select c.id, o.id, ci.region from customers c, orders o, cities ci where o.customer_id = c.id and ci.city = c.city and o.total > 1 order by o.id"]])))

(deftest foreign-keys
  (same-steps
   [["create table parent (id int primary key, code text unique)"]
    ["create table child (id serial primary key, parent_id int references parent on delete cascade, code text references parent (code) on delete set null)"]
    ["create table strict (id int primary key, parent_id int not null, constraint strict_parent foreign key (parent_id) references parent (id))"]
    ["insert into parent values (1, 'a'), (2, 'b'), (3, 'c')"]
    ["insert into child (parent_id, code) values (1, 'a'), (1, 'b'), (2, null), (null, 'c')"]
    ["insert into child (parent_id) values (99)"]
    ["insert into child (code) values ('zz')"]
    ["insert into strict values (1, 3)"]
    ["update child set parent_id = 42 where parent_id = 2"]
    ["delete from parent where id = 3"]
    ["update parent set id = 30 where id = 3"]
    ["delete from parent where id = 1"]
    ["select * from child order by id"]
    ["update parent set code = 'bb' where id = 2"]
    ["select * from child order by id"]
    ["truncate parent"]
    ["truncate child"]
    ["drop table parent"]
    ["create table bad (id int references nope)"]
    ["create table bad (id int references parent (code))"]
    ["create table bad (id int references child (parent_id))"]
    ["create table bad (id text references parent)"]
    ["create table nodes (id int primary key, parent_id int references nodes on delete cascade)"]
    ["insert into nodes values (1, null), (2, 1), (3, 2), (4, 1), (5, null)"]
    ["insert into nodes values (6, 7), (7, null)"]
    ["delete from nodes where id = 1"]
    ["select * from nodes order by id"]
    ["create table pk2 (a int, b int, primary key (a, b))"]
    ["create table fk2 (x int, y int, foreign key (y, x) references pk2 (b, a) on delete set null)"]
    ["insert into pk2 values (1, 2)"]
    ["insert into fk2 values (1, 2), (2, 1), (null, 5)"]
    ["insert into fk2 values (1, 2)"]
    ["delete from pk2"]
    ["select * from fk2"]
    ["truncate pk2 cascade"]
    ["drop table pk2 cascade"]
    ["insert into fk2 values (9, 9)"]]))

(deftest foreign-keys-in-transactions
  (same
   (fn [con]
     (jdbc/execute! con ["create table p (id int primary key)"])
     (jdbc/execute! con ["create table c (id int primary key, p_id int references p)"])
     (let [failed (try (jdbc/with-transaction [tx con]
                         (jdbc/execute! tx ["insert into p values (1)"])
                         (jdbc/execute! tx ["insert into c values (1, 1)"])
                         (jdbc/execute! tx ["delete from p"]))
                       (catch java.sql.SQLException e (.getSQLState e)))]
       [failed (jdbc/execute! con ["select count(*) from c"])]))))

(deftest check-constraints
  (same-steps
   [["create table items (id int primary key, qty int check (qty >= 0), price numeric(8,2) constraint positive_price check (price > 0), lo int, hi int, check (lo <= hi), constraint not_five check (qty <> 5))"]
    ["insert into items values (1, 1, 1.00, 1, 2)"]
    ["insert into items values (2, -1, 1.00, 1, 2)"]
    ["insert into items values (3, 1, 0, 1, 2)"]
    ["insert into items values (4, 1, 1.00, 3, 2)"]
    ["insert into items values (5, 5, 1.00, 1, 2)"]
    ["insert into items values (6, null, null, null, 2)"]
    ["update items set qty = -5 where id = 1"]
    ["update items set lo = 10 where id = 6"]
    ["insert into items values (1, -1, 1, 1, 1) on conflict (id) do nothing"]
    ["insert into items values (1, 1, 1, 1, 1) on conflict (id) do update set qty = -1"]
    ["select * from items order by id"]
    ["create table bad (x int check (x > (select 1)))"]]))

(deftest arrays
  (same-steps
   [["create table posts (id int primary key, tags text[], scores int[], grid int[][])"]
    ["insert into posts values (1, '{a,b}', '{1,2,3}', '{{1,2},{3,4}}'), (2, array['b','c d'], array[4,null], null), (3, '{}', null, null)"]
    ["select * from posts order by id"]
    ["select id, tags[1], scores[2], scores[9], grid[2][1] from posts order by id"]
    ["select id from posts where 'b' = any(tags) order by id"]
    ["select id from posts where tags @> array['b'] order by id"]
    ["select id from posts where tags @> '{a,b}' order by id"]
    ["select id from posts where tags <@ array['a','b','c d'] order by id"]
    ["select id from posts where tags && array['c d','z'] order by id"]
    ["select id from posts where 3 = any(scores) or 4 <> all(scores) order by id"]
    ["select id from posts where id = any(?) order by id" (int-array [1 3])]
    ["select id from posts where id = any(?) order by id" (into-array Integer [(int 2)])]
    ["select id from posts where tags = '{a,b}'"]
    ["select array[1,2] || 3, 0 || array[1,2], array[1] || array[2,3], array['x'] || '{y}'::text[]"]
    ["select array_length(scores, 1), cardinality(grid), array_to_string(scores, ',', '*'), array_position(tags, 'b') from posts order by id"]
    ["select array_append(scores, 9), array_prepend(0, scores), array_cat(scores, array[7]), array_remove(scores, 2) from posts where id = 1"]
    ["select array_agg(id order by id desc), array_agg(tags[1] order by id) from posts"]
    ["select array_agg(distinct x) from (select 2 as x union all select 1 union all select 2) v"]
    ["select '{1,2}'::int[], '{\"a,b\",NULL,\"\"}'::text[], array[]::int[], array[1.5, 2]"]
    ["select array[1,2] = array[1,2], array[1,2] < array[1,3], array[1] < array[1,0], array[null::int] = array[null::int]"]
    ["update posts set tags = array_append(tags, 'z') where id = 3 returning tags"]
    ["select id from posts where tags = array['z']"]
    ["select array[1] = array['a']"]
    ["select 1 = any(5)"]
    ["select '{1,2'::int[]"]]))

(deftest array-parameters
  (same
   (fn [^java.sql.Connection con]
     (jdbc/execute! con ["create table t (id int primary key, tags text[], nums bigint[])"])
     (jdbc/execute! con ["insert into t values (?, ?, ?)" 1 (.createArrayOf con "text" (to-array ["a" "b"])) (.createArrayOf con "int8" (to-array [1 2]))])
     (jdbc/execute! con ["insert into t values (?, ?, ?)" 2 (into-array String ["c"]) (long-array [3])])
     [(jdbc/execute! con ["select id from t where nums && ?" (.createArrayOf con "int8" (to-array [2 3]))])
      (mapv (fn [row] (update-vals row #(if (instance? java.sql.Array %) (vec (.getArray ^java.sql.Array %)) %)))
            (jdbc/execute! con ["select * from t order by id"]))])))

(deftest jsonb
  (same-steps
   [["create table docs (id int primary key, body jsonb, raw json)"]
    ["insert into docs values (1, '{\"name\": \"Jane Doe\", \"tags\": [\"a\", \"b\"], \"n\": 1.50, \"nested\": {\"x\": {\"y\": true}}}', '{\"b\":1,  \"a\":[1,2]}'), (2, '[1, 2, {\"k\": null}]', '\"x\"'), (3, 'null', null)"]
    ["select * from docs order by id"]
    ["select id, body -> 'name', body ->> 'name', body -> 'tags' -> 0, body -> 'tags' ->> 1, body #> '{nested,x}', body #>> '{nested,x,y}' from docs order by id"]
    ["select id, body -> 2, body -> -1, body -> 2 ->> 'k', body ->> 'missing' from docs order by id"]
    ["select raw -> 'a', raw ->> 'b', raw -> 'a' -> 1 from docs where id = 1"]
    ["select id from docs where body @> '{\"tags\": [\"b\"]}' order by id"]
    ["select id from docs where body ->> 'name' = 'Jane Doe'"]
    ["select id from docs where body = '{\"n\": 1.5, \"tags\": [\"a\", \"b\"], \"name\": \"Jane Doe\", \"nested\": {\"x\": {\"y\": true}}}'"]
    ["select '{\"a\":1}'::jsonb || '{\"b\":2}', '[1]'::jsonb || '[2]', '{\"a\":1,\"b\":2}'::jsonb - 'a', '[\"a\",\"b\"]'::jsonb - 'a'"]
    ["select jsonb_build_object('a', 1, 'b', 'x', 'c', null, 'd', array[1,2], 'e', true), jsonb_build_array(1, 'two', null)"]
    ["select to_jsonb('x'::text), to_jsonb(1.5), to_jsonb(array['a']), jsonb_typeof(body), jsonb_array_length('[1,2,3]') from docs where id = 1"]
    ["select jsonb_agg(id order by id), jsonb_object_agg(id, body -> 'n') from docs"]
    ["select '{\"b\": 1, \"a\": 2, \"aa\": 3, \"a\": 4}'::jsonb, '{\"x\": \"q\\\"uote\\n\"}'::jsonb, '[1e2, 0.10, -0]'::jsonb"]
    ["select id from docs where body -> 'nested' -> 'x' ->> 'y' = 'true'"]
    ["update docs set body = body || '{\"added\": 1}' where id = 1 returning body"]
    ["select '{bad'::jsonb"]
    ["select raw = raw from docs"]
    ["select jsonb_array_length('{}')"]]))

(deftest jsonb-parameters
  (same
   (fn [con]
     (jdbc/execute! con ["create table t (id int primary key, body jsonb)"])
     (jdbc/execute! con ["insert into t values (1, ?)" (doto (org.postgresql.util.PGobject.) (.setType "jsonb") (.setValue "{\"a\": [1, 2]}"))])
     (jdbc/execute! con ["insert into t values (2, ?::jsonb)" "{\"b\": 2}"])
     [(jdbc/execute! con ["select * from t order by id"])
      (jdbc/execute! con ["select id from t where body @> ?::jsonb" "{\"a\": [2]}"])
      (try (jdbc/execute! con ["insert into t values (3, ?)" "{}"]) (catch java.sql.SQLException e (.getSQLState e)))])))

(deftest intervals
  (same-steps
   [["create table events (id int primary key, at timestamp, d date, span interval)"]
    ["insert into events values (1, '2024-01-31 10:00:00', '2024-01-31', '1 day 2 hours'), (2, '2024-03-01 00:00:00', '2024-02-28', '-1 mon'), (3, '2024-06-15 12:30:00', '2024-06-15', '90 minutes')"]
    ["select * from events order by id"]
    ["select id, at + span, at - span, d + span, at + interval '1 month', d - interval '1 day' from events order by id"]
    ["select id, at - timestamp '2024-01-01' from events order by id"]
    ["select span * 2, span / 4, -span, span + interval '30 seconds' from events order by id"]
    ["select id from events where span > interval '1 hour' order by id"]
    ["select id from events order by span"]
    ["select interval '1 mon' = interval '30 days', interval '25 hours', interval '1.5 years', interval '0', interval '1 week 1 ms', interval '3 days ago', interval 'P1Y2M3DT4H5M6S'"]
    ["select '1 day'::interval + '2 hours', timestamp '2024-01-31' + '1 month'"]
    ["select id from events where at > timestamp '2024-06-15 12:00' - interval '1 hour'"]
    ["select count(*) from events where at < now() - interval '1 day'"]
    ["select interval 'banana'"]
    ["select span / 0 from events"]]))

(deftest multi-statement-scripts
  (same-steps
   [["create table s (id int primary key, note text default 'a;b'); insert into s values (1, 'it''s; fine')"]
    ["select * from s"]
    ["insert into s values (2); /* ; */ insert into s (id) values (3) -- trailing;"]
    ["select * from s order by id"]
    ["insert into s values (?, ?); update s set note = ? where id = ?" 4 "x" "y" 1]
    ["select * from s order by id"]
    ["insert into s values (10); insert into s values (1)"]
    ["select count(*) from s"]
    ["select 1; select 2"]
    ["insert into s values (11); select id from s where id > ? order by id" 3]
    {:sql ["insert into s values (12); select id from s where id > ? order by id; delete from s where id > ?" 3 10] :opts {:multi-rs true}}
    ["select count(*) from s"]
    ["select $$;$$ as a, ';' as b; "]]))

(deftest sql-transaction-control
  (same-steps
   [["create table s (id int primary key)"]
    ["begin"]
    ["insert into s values (1)"]
    ["rollback"]
    ["select * from s"]
    ["start transaction"]
    ["insert into s values (2)"]
    ["commit"]
    ["begin; insert into s values (3); commit"]
    ["begin; insert into s values (4); rollback"]
    ["select * from s order by id"]
    ["begin"]
    ["insert into s values (2)"]
    ["select * from s"]
    ["commit"]
    ["select * from s order by id"]
    ["commit"]
    ["set statement_timeout = 0"]
    ["savepoint a"]
    ["release a"]
    ["rollback to a"]]))

(deftest savepoints
  (same-steps
   [["create table s (id int primary key)"]
    ["begin"]
    ["insert into s values (1)"]
    ["savepoint a"]
    ["insert into s values (2)"]
    ["savepoint b"]
    ["insert into s values (2)"]
    ["select * from s order by id"]
    ["rollback to savepoint b"]
    ["select * from s order by id"]
    ["rollback to a"]
    ["select * from s order by id"]
    ["savepoint a"]
    ["insert into s values (5)"]
    ["release savepoint a"]
    ["rollback to a"]
    ["select * from s"]
    ["rollback"]
    ["begin"]
    ["insert into s values (6)"]
    ["savepoint x"]
    ["savepoint x"]
    ["insert into s values (7)"]
    ["rollback to x"]
    ["insert into s values (8)"]
    ["rollback to x"]
    ["release x"]
    ["release x"]
    ["select * from s order by id"]
    ["commit"]
    ["select * from s order by id"]]))

(deftest jdbc-savepoints
  (same (fn [con]
          (jdbc/execute! con ["create table s (id int primary key)"])
          (let [autocommit-error (try (.setSavepoint con) nil
                                      (catch java.sql.SQLException e (.getSQLState e)))]
            (.setAutoCommit con false)
            (jdbc/execute! con ["insert into s values (1)"])
            (let [sp1 (.setSavepoint con)
                  _ (jdbc/execute! con ["insert into s values (2)"])
                  sp2 (.setSavepoint con "named")
                  dup (q con ["insert into s values (2)"])
                  _ (.rollback con sp2)
                  after-sp2 (q con ["select * from s order by id"])
                  _ (.rollback con sp1)
                  after-sp1 (q con ["select * from s order by id"])
                  sp3 (.setSavepoint con)
                  _ (jdbc/execute! con ["insert into s values (3)"])
                  _ (.releaseSavepoint con sp3)]
              (.commit con)
              (.setAutoCommit con true)
              [autocommit-error dup after-sp2 after-sp1 (.getSavepointName sp2)
               (q con ["select * from s order by id"])])))))

(deftest values-lists
  (same-steps
   [["create table a (x int primary key, y text)"]
    ["insert into a values (1, 'p'), (2, 'q'), (3, 'r')"]
    ["values (1, 'x'), (2, 'y')"]
    ["values (1), (2.5), (null)"]
    ["values (1, 'a'), (2)"]
    ["values ('1'), (2)"]
    ["values (1), ('x')"]
    ["select * from (values (1, 'a'), (2, 'b')) as v(id, name) order by id desc"]
    ["select * from (values (1), (2)) v"]
    ["select column1 + 1 from (values (1), (2)) v order by 1"]
    ["select v.n, a.y from (values (1, 'one'), (3, 'three')) v(id, n) join a on a.x = v.id order by a.x"]
    ["select * from a where x in (select column1 from (values (2), (3)) v) order by x"]
    ["select * from (values (?::int, ?), (?, 'b')) v(n, s)" 1 "a" 2]
    ["values (1) union all values (2) order by 1"]
    ["insert into a select * from (values (4, 's'), (5, 't')) v returning *"]]))

(deftest column-alias-lists
  (same-steps
   [["create table a (x int primary key, y text)"]
    ["insert into a values (1, 'p'), (2, 'q')"]
    ["select * from a as t(m) order by m"]
    ["select t.m, t.y from a t(m, y) order by 1"]
    ["select m from a t(m) where m > 1"]
    ["select x from a t(m)"]
    ["select * from a as t(m, n, o)"]
    ["select * from (select 1, 'z') as s(n, s)"]
    ["select s.n from (select x, y from a) s(n) order by s.n"]
    ["with c as (select x, y from a) select * from c as d(p, q) order by p"]
    ["select * from a t1(k) join a t2(k) using (k) order by k"]]))

(deftest lateral-subqueries
  (same-steps
   [["create table a (x int primary key, y text)"]
    ["create table b (id serial primary key, a_x int, v int)"]
    ["insert into a values (1, 'p'), (2, 'q'), (3, 'r')"]
    ["insert into b (a_x, v) values (1, 10), (1, 20), (1, 30), (2, 5)"]
    ["select a.x, s.z from a, lateral (select a.x * 10 as z) s order by a.x"]
    ["select a.x, s.v from a cross join lateral (select v from b where b.a_x = a.x order by v desc limit 2) s order by a.x, s.v"]
    ["select a.x, s.v from a left join lateral (select v from b where b.a_x = a.x order by v limit 1) s on true order by a.x"]
    ["select a.x, s.c, s.t from a join lateral (select count(*) as c, sum(v) as t from b where b.a_x = a.x) s on s.c > 0 order by a.x"]
    ["select a.x, s.v from a, lateral (select v from b where b.a_x = a.x) s where s.v > 10 order by s.v"]
    ["select a.x, s.n from a, lateral (select 1 as n) s order by a.x"]
    ["select a.x, s.* from a, lateral (select b.v, (select max(v) from b b2 where b2.a_x = a.x) as m from b where b.a_x = a.x) s order by a.x, s.v"]
    ["select x, (select string_agg(s.v::text, ',' order by s.v) from lateral (select v from b where b.a_x = a.x) s) from a order by x"]
    ["select * from a right join lateral (select a.x) s on true"]
    ["select * from a, (select a.x) s"]]))

(deftest sequences
  (same-steps
   [["create sequence s1"]
    ["select nextval('s1'), nextval('s1')"]
    ["select currval('s1')"]
    ["select lastval()"]
    ["create sequence s2 increment by 5 start with 100 maxvalue 110"]
    ["select nextval('s2'), nextval('s2'), nextval('s2')"]
    ["select nextval('s2')"]
    ["select currval('s3')"]
    ["create sequence s3 start 3 minvalue 1 maxvalue 4 cycle"]
    ["select nextval('s3'), nextval('s3'), nextval('s3')"]
    ["create sequence s4"]
    ["select currval('s4')"]
    ["select setval('s4', 42)"]
    ["select currval('s4'), nextval('s4')"]
    ["select setval('s4', 7, false), nextval('s4')"]
    ["select setval('s4', 0)"]
    ["create sequence s4"]
    ["create sequence if not exists s4"]
    ["create sequence down increment -1"]
    ["select nextval('down'), nextval('down')"]
    ["select nextval('S1'), nextval('\"s1\"'), nextval('s1'::regclass)"]
    ["alter sequence s1 restart with 50"]
    ["select nextval('s1')"]
    ["alter sequence s1 restart"]
    ["select nextval('s1')"]
    ["alter sequence s1 increment by 10"]
    ["select nextval('s1'), nextval('s1')"]
    ["create table t (id int default nextval('s1'::regclass), note text)"]
    ["insert into t (note) values ('a'), ('b') returning *"]
    ["drop sequence s1"]
    ["drop sequence s1 cascade"]
    ["insert into t (note) values ('c') returning *"]
    ["drop sequence nope"]
    ["drop sequence if exists nope, s2"]
    ["select nextval('s2')"]
    ["create sequence bad increment 0"]
    ["create sequence small as smallint start 32767"]
    ["select nextval('small')"]
    ["select nextval('small')"]]))

(deftest serial-sequences
  (same-steps
   [["create table u (id serial primary key, name text)"]
    ["select pg_get_serial_sequence('u', 'id') like '%.u_id_seq'"]
    ["insert into u (name) values ('a') returning id"]
    ["select currval('u_id_seq'), nextval('u_id_seq')"]
    ["insert into u (name) values ('b') returning id"]
    ["select setval(pg_get_serial_sequence('u', 'id'), 100)"]
    ["select setval('u_id_seq', 100)"]
    ["insert into u (name) values ('c') returning id"]
    ["begin"]
    ["insert into u (name) values ('d') returning id"]
    ["rollback"]
    ["insert into u (name) values ('e') returning id"]
    ["alter sequence u_id_seq restart with 1"]
    ["insert into u (name) values ('f') returning id"]
    ["truncate u restart identity"]
    ["insert into u (name) values ('g') returning id"]
    ["create table v (id bigint generated always as identity, n int)"]
    ["insert into v (n) values (1), (2) returning id"]
    ["select pg_get_serial_sequence('v', 'id') like '%.v_id_seq', pg_get_serial_sequence('u', 'name')"]
    ["drop table u"]
    ["select nextval('u_id_seq')"]
    ["create sequence v_id_seq"]]))

(deftest indexes
  (same-steps
   [["create table u (id serial primary key, email text, org int, deleted_at timestamp)"]
    ["create index on u (org)"]
    ["create index u_org_idx on u (org)"]
    ["create index if not exists u_org_idx on u (org)"]
    ["create index u_pkey on u (org)"]
    ["create index nope_idx on missing (org)"]
    ["create index bad_idx on u (nope)"]
    ["insert into u (email, org) values ('a@example.com', 1), ('A@example.com', 1)"]
    ["create unique index u_email_lower on u (lower(email))"]
    ["delete from u where email = 'A@example.com'"]
    ["create unique index u_email_lower on u (lower(email))"]
    ["insert into u (email, org) values ('A@EXAMPLE.COM', 2)"]
    ["insert into u (email, org) values ('b@example.com', 2), (null, 2), (null, 2) returning id"]
    ["create unique index u_live on u (org) where deleted_at is null"]
    ["update u set deleted_at = '2024-01-01' where org = 2 and email is null"]
    ["create unique index u_live on u (org, email) where deleted_at is null"]
    ["insert into u (email, org) values ('b@example.com', 2)"]
    ["update u set deleted_at = '2024-01-02' where email = 'b@example.com'"]
    ["insert into u (email, org, deleted_at) values ('c@example.com', 3, now()), ('c@example.com', 3, now())"]
    ["select org, email, deleted_at is null from u order by id"]
    ["insert into u (email, org) values ('d@example.com', 4) on conflict (org, email) where deleted_at is null do nothing returning id"]
    ["insert into u (email, org) values ('d@example.com', 4) on conflict (org, email) where deleted_at is null do nothing returning id"]
    ["insert into u (email, org) values ('D@example.com', 5) on conflict do nothing returning id"]
    ["create unique index u_org_email on u (org, email desc nulls last)"]
    ["insert into u (email, org) values ('e@example.com', 6) on conflict (org, email) do update set org = 7 returning org"]
    ["insert into u (email, org) values ('e@example.com', 6) on conflict (org, email) do update set org = 7 returning org"]
    ["drop index u_org_idx, u_org_idx1"]
    ["drop index u_org_idx"]
    ["drop index if exists u_org_idx"]
    ["drop index u_pkey"]
    ["drop index u_email_lower"]
    ["insert into u (email, org) values ('a@EXAMPLE.com', 9) returning org"]
    ["create table p (id int, code text)"]
    ["create unique index p_code on p (code)"]
    ["create table c (p_code text references p (code))"]
    ["create unique index p_part on p (id) where code is not null"]
    ["create table c2 (p_id int references p (id))"]
    ["drop table p cascade"]
    ["create index p_code on u (org)"]]))

(deftest enums
  (same-steps
   [["create type mood as enum ('sad', 'ok', 'happy')"]
    ["create type mood as enum ('x')"]
    ["create type dup as enum ('a', 'a')"]
    ["create table p (id int primary key, m mood not null default 'ok', ms mood[])"]
    ["create table bad (m nosuchtype)"]
    ["insert into p (id, m) values (1, 'happy'), (2, 'sad'), (3, default) returning *"]
    ["insert into p (id, m) values (4, 'angry')"]
    ["insert into p (id, m) values (4, ?)" "happy"]
    {:sql ["insert into p (id, m) values (4, ?)" (jdbc-types/as-other "happy")]}
    ["insert into p (id, m) values (5, ?::mood)" "ok"]
    ["select id, m from p order by m, id"]
    ["select id from p where m > 'ok' order by id"]
    ["select id from p where m = 'happy' order by id"]
    ["select id from p where m = 'nope'"]
    ["select min(m), max(m) from p"]
    ["select m, count(*) from p group by m order by m"]
    ["select m::text || '!' from p where id = 1"]
    ["select 'sad'::mood < 'happy'::mood, 'happy'::mood"]
    ["select 'nope'::mood"]
    ["select 1::mood"]
    ["update p set ms = array['sad', 'happy']::mood[] where id = 1 returning ms"]
    ["alter type mood add value 'meh' before 'ok'"]
    ["alter type mood add value 'ecstatic'"]
    ["alter type mood add value 'ok'"]
    ["alter type mood add value if not exists 'ok'"]
    ["alter type mood add value 'x' after 'nope'"]
    ["insert into p (id, m) values (6, 'meh'), (7, 'ecstatic')"]
    ["select id, m from p order by m desc, id"]
    ["create table t (m text)"]
    ["insert into t select m from p where id = 1 returning *"]
    ["drop type mood"]
    ["drop type if exists nope"]
    ["drop type nope"]
    ["drop table p"]
    ["drop type mood"]
    ["select 'ok'::mood"]]))

(deftest alter-table-columns
  (same-steps
   [["create table t (id serial primary key, name text not null)"]
    ["insert into t (name) values ('a'), ('b')"]
    ["alter table t add column score int default 5"]
    ["select * from t order by id"]
    ["alter table t add column flag boolean"]
    ["alter table t add column must text not null"]
    ["alter table t add column must text not null default 'x'"]
    ["alter table t add column score int"]
    ["alter table t add column if not exists score int"]
    ["alter table t add code text unique, add column n serial"]
    ["insert into t (name, code) values ('c', 'k1'), ('d', 'k1')"]
    ["insert into t (name, code) values ('c', 'k1') returning *"]
    ["select * from t order by id"]
    ["alter table t drop column flag"]
    ["alter table t drop column flag"]
    ["alter table t drop column if exists flag"]
    ["select * from t order by id"]
    ["alter table t rename column score to points"]
    ["alter table t rename name to label"]
    ["alter table t rename column nope to x"]
    ["alter table t rename column label to points"]
    ["select id, label, points from t order by id"]
    ["insert into t (label) values ('e') returning id, label, points, must, n"]
    ["alter table t alter column points type bigint"]
    ["alter table t alter column points set data type text"]
    ["select points from t order by id"]
    ["alter table t alter column points type int"]
    ["alter table t alter column points type int using points::int"]
    ["select points + 1 from t order by id"]
    ["alter table t alter column points set default 10"]
    ["insert into t (label) values ('f') returning points"]
    ["alter table t alter column points drop default"]
    ["insert into t (label) values ('g') returning points"]
    ["alter table t alter column points set default 'nope'"]
    ["alter table t alter column points set not null"]
    ["update t set points = 0 where points is null"]
    ["alter table t alter column points set not null"]
    ["insert into t (label) values ('h')"]
    ["alter table t alter points drop not null"]
    ["alter table t alter column id drop not null"]
    ["alter table t rename to t2"]
    ["select count(*) from t"]
    ;; pgjdbc caches table names by oid, so results after the rename avoid table-qualified labels
    ["insert into t2 (label) values ('i') returning id + 0 as id"]
    ["alter table if exists nope add column x int"]
    ["alter table nope add column x int"]
    ["alter table t2 drop column code"]
    ["insert into t2 (label, code) values ('j', 'k')"]
    ["select count(*), max(label), sum(points), max(must), max(n) from t2"]]))

(deftest alter-table-constraints
  (same-steps
   [["create table p (id int, code text)"]
    ["insert into p values (1, 'a'), (2, 'b'), (2, 'c')"]
    ["alter table p add primary key (id)"]
    ["delete from p where code = 'c'"]
    ["alter table p add primary key (id)"]
    ["alter table p add constraint p_pk2 primary key (code)"]
    ["insert into p values (1, 'z')"]
    ["alter table p add constraint p_code_u unique (code)"]
    ["alter table p add constraint p_code_u unique (id)"]
    ["create table c (id int, p_id int, qty int)"]
    ["insert into c values (1, 1, 5), (2, 3, 6)"]
    ["alter table c add constraint c_p_fk foreign key (p_id) references p (id)"]
    ["delete from c where p_id = 3"]
    ["alter table c add constraint c_p_fk foreign key (p_id) references p (id) on delete cascade"]
    ["alter table c add check (qty > 5)"]
    ["alter table c add check (qty > 0)"]
    ["insert into c values (3, 1, -1)"]
    ["alter table c add constraint qty_small check (qty < 100)"]
    ["insert into c values (3, 1, 200)"]
    ["delete from p where id = 1"]
    ["select * from c"]
    ["insert into p values (1, 'a')"]
    ["insert into c values (4, 1, 7)"]
    ["alter table p drop constraint p_pkey"]
    ["alter table p drop constraint p_pkey cascade"]
    ["insert into c values (5, 99, 7)"]
    ["alter table c drop constraint qty_small"]
    ["insert into c values (6, 1, 200)"]
    ["alter table c drop constraint c_qty_check"]
    ["insert into c values (7, 1, -5)"]
    ["alter table c drop constraint nope"]
    ["alter table c drop constraint if exists nope"]
    ["insert into p values (3, 'a')"]
    ["alter table p drop constraint p_code_u"]
    ["insert into p values (3, 'a')"]
    ["alter table c add column p_code text references p (code)"]
    ["alter table p add constraint p_code_u unique (code)"]
    ["delete from p where id = 3"]
    ["alter table p add constraint p_code_u unique (code)"]
    ["alter table c add column p_code text references p (code)"]
    ["insert into c (id, p_code) values (8, 'nope')"]
    ["insert into c (id, p_code) values (8, 'a') returning id, p_code"]
    ["alter table p drop column code"]
    ["alter table p drop column code cascade"]
    ["insert into c (id, p_code) values (9, 'nope') returning id"]
    ["create unique index c_qty_idx on c (qty) where qty > 100"]
    ["alter table c rename column qty to amount"]
    ["insert into c (id, amount) values (10, 300), (11, 300)"]
    ["alter table c drop column amount"]
    ["drop index c_qty_idx"]
    ["select * from c order by id"]]))

(deftest drop-type-cascade
  (same-steps
   [["create type color as enum ('red', 'blue')"]
    ["create table t (id int, c color, cs color[])"]
    ["insert into t values (1, 'red', array['blue']::color[])"]
    ["drop type color"]
    ["drop type color cascade"]
    ["select * from t"]
    ["insert into t values (2) returning *"]]))

(deftest string-functions
  (same-steps
   [["select length('héllo'), char_length('abc'), octet_length('é'), length(null)"]
    ["select substring('hello' from 2 for 3), substring('hello' from 3), substring('hello', 0, 3), substr('hello', 2)"]
    ["select substring('hello', 2, -1)"]
    ["select substring('abc123def' from '[0-9]+'), substring('abc123' from 'c(\\d)'), substring('abc' from 'z')"]
    ["select position('l' in 'hello'), strpos('hello', 'z')"]
    ["select trim('  a  '), trim(both 'x' from 'xxaxx'), trim(leading from '  a '), trim(trailing 'x' from 'axx'), btrim('xyax', 'xy'), ltrim('  a'), rtrim('a  ')"]
    ["select initcap('hello wORLD-foo'), upper('a'), lower('B')"]
    ["select concat('a', 1, null, true, 2.50), concat_ws('-', 'a', null, 'b', 3), concat_ws(null, 'a')"]
    ["select replace('aaa', 'a', 'bb'), translate('hello', 'el', 'ip'), translate('abc', 'abc', 'x')"]
    ["select split_part('a,b,c', ',', 2), split_part('a,b,c', ',', 5), split_part('a,b,c', ',', -1)"]
    ["select split_part('a,b', ',', 0)"]
    ["select left('hello', 2), right('hello', 2), left('hello', -2), right('hello', -2)"]
    ["select lpad('7', 3, '0'), rpad('ab', 5, 'xy'), lpad('hello', 2), lpad('a', 3)"]
    ["select repeat('ab', 3), repeat('x', 0), reverse('abc'), starts_with('hello', 'he')"]
    ["select md5('abc'), chr(65), ascii('A'), ascii(''), to_hex(255)"]
    ["select quote_ident('a b'), quote_ident('ab'), quote_literal('it''s'), quote_nullable(null)"]
    ["select format('%s is %s', 'x', 1), format('%I.%L', 'My Table', 'v'), format('%s%%', 5), format('[%s]', null)"]
    ["select regexp_replace('a1b2', '[0-9]', 'X'), regexp_replace('a1b2', '[0-9]', 'X', 'g'), regexp_replace('John Smith', '(\\w+) (\\w+)', '\\2, \\1')"]
    ["select regexp_match('foo123bar', '(\\d)(\\d)'), regexp_match('abc', 'b'), regexp_match('abc', 'z')"]
    ["select regexp_split_to_array('a b  c', '\\s+'), string_to_array('a,b,,c', ','), string_to_array('a,b', ',', 'b'), string_to_array('abc', null)"]
    ["select 'abc' ~ 'b', 'abc' ~* 'B', 'abc' !~ 'b', 'abc' !~* 'B', null ~ 'a'"]
    ["select 'abc' similar to 'a%', 'abc' similar to 'a_', 'abc' similar to '(a|z)bc', 'a.c' similar to 'a.c', 'abc' not similar to 'a.c'"]
    ["create table s (id int, name text)"]
    ["insert into s values (1, 'Alice'), (2, 'bob'), (3, null)"]
    ["select id, upper(left(name, 1)) || substring(name from 2) from s order by id"]
    ["select id from s where name ~* '^a' or name ~ 'ob$' order by id"]
    ["select string_agg(lower(name), ',' order by id) from s"]
    ["select length(1)"]
    ["select nosuchfn(1)"]]))

(deftest math-functions
  (same-steps
   [["select abs(-5), abs(-5::bigint), abs(-2.5), abs(-2.5::float8)"]
    ["select ceil(5), ceil(2.1), ceil(-2.5::float8), ceiling(2.1), floor(5), floor(-2.5), floor(2.5::float8)"]
    ["select round(5), round(2.5), round(-2.5), round(2.5::float8), round(3.5::float8), round(2.567, 2), round(1234.5, -2), round(2, 1)"]
    ["select trunc(5), trunc(2.57, 1), trunc(-2.5), trunc(-2.5::float8)"]
    ["select mod(7, 3), mod(-7, 3), mod(7::bigint, 3), mod(7.5, 2)"]
    ["select mod(1, 0)"]
    ["select power(2, 3), power(2.0, 3), 2 ^ 3, 2.0 ^ 3, power(2, -1), power(4, 0.5)"]
    ["select sqrt(16), sqrt(2.0), cbrt(27), exp(0), ln(1), log(100), log(2, 8.0)"]
    ["select sqrt(-1)"]
    ["select ln(0)"]
    ["select sign(-3), sign(0.0), sign(2.5::float8), pi(), div(7, 2), div(-7.5, 2)"]
    ["select gcd(12, 18), lcm(4, 6), gcd(12::bigint, 18)"]
    ["select degrees(pi()), radians(180), sin(0), cos(0), atan2(1, 1)"]
    ["select width_bucket(5, 0, 10, 5), width_bucket(-1, 0, 10, 5), width_bucket(10, 0, 10, 5)"]
    ["select scale(1.230), trim_scale(1.2300), trim_scale(100)"]
    ["select greatest(1, 2.5, null), least(3, 1, 2), greatest('a', 'b'), greatest(null, null::int), least(1)"]
    ["select nullif(1, 1), nullif(1, 2), nullif('a', 'b'), nullif(null, 1)"]
    ["select 5 & 3, 5 | 3, 5 # 3, ~5, 1 << 4, 16 >> 2, 5::bigint & 3"]
    ["select random() >= 0 and random() < 1"]
    ["select num_nulls(1, null, null), num_nonnulls(1, null, 'a')"]
    ["select 1 is distinct from 2, 1 is distinct from 1, null is distinct from null, null is not distinct from null, 1 is distinct from null"]
    ["select true is true, null is true, false is not true, null is unknown, true is not unknown, null is false"]
    ["create table n (id int, v numeric(6,2), f float8)"]
    ["insert into n values (1, 2.55, 2.5), (2, -1.25, null), (3, null, 0.1)"]
    ["select id, round(v, 1), abs(v), ceil(f), coalesce(greatest(v, f::numeric), 0) from n order by id"]
    ["select id from n where v is distinct from 2.55 order by id"]
    ["select pg_typeof(1)::text, pg_typeof(1.5)::text, pg_typeof('a'::text)::text"]]))

(deftest date-functions
  (same-steps
   [["create table d (id int, ts timestamp, tz timestamptz, dt date, iv interval)"]
    ["insert into d values (1, '2024-03-15 13:45:30.123456', '2024-03-15 13:45:30.5+00', '2024-03-15', '1 year 2 mons 3 days 04:05:06.5'), (2, '1999-12-31 23:59:59', '2000-01-01 00:00:00+00', '2000-02-29', '-40 days')"]
    ["select id, extract(year from ts), extract(month from ts), extract(day from ts), extract(hour from ts), extract(minute from ts), extract(second from ts) from d order by id"]
    ["select id, extract(dow from ts), extract(isodow from ts), extract(doy from ts), extract(week from ts), extract(quarter from ts), extract(epoch from ts) from d order by id"]
    ["select id, extract(epoch from tz), extract(year from dt), extract(epoch from dt), extract(century from ts), extract(decade from ts), extract(millennium from ts) from d order by id"]
    ["select id, extract(milliseconds from ts), extract(microseconds from ts), extract(isoyear from dt) from d order by id"]
    ["select id, extract(year from iv), extract(month from iv), extract(day from iv), extract(hour from iv), extract(second from iv), extract(epoch from iv) from d order by id"]
    ["select id, date_part('year', ts), date_part('epoch', tz), date_part('day', iv) from d order by id"]
    ["select extract(hour from date '2024-01-01')"]
    ["select id, date_trunc('hour', ts), date_trunc('day', ts), date_trunc('week', ts), date_trunc('month', ts), date_trunc('quarter', ts), date_trunc('year', ts) from d order by id"]
    ["select id, date_trunc('second', ts), date_trunc('milliseconds', ts), date_trunc('decade', ts), date_trunc('century', ts), date_trunc('day', dt) from d order by id"]
    ["select id, date_trunc('day', tz), date_trunc('month', iv), date_trunc('hour', iv) from d order by id"]
    ["select date_trunc('fortnight', ts) from d"]
    ["select age(timestamp '2024-03-15', timestamp '2023-01-20'), age(timestamp '2023-01-31', timestamp '2023-03-01'), age(timestamp '2024-01-01 10:00', timestamp '2024-01-01 12:30')"]
    ["select age(date '2001-04-10', date '1957-06-13')"]
    ["select make_date(2024, 2, 29), make_timestamp(2024, 1, 2, 3, 4, 5.5), make_interval(1, 2, 0, 3)"]
    ["select make_date(2023, 2, 29)"]
    ["select to_timestamp(0) = timestamptz '1970-01-01 00:00:00+00', to_timestamp(1700000000.5) = timestamptz '2023-11-14 22:13:20.5+00'"]
    ["select to_date('2024-03-15', 'YYYY-MM-DD'), to_date('15/03/2024', 'DD/MM/YYYY'), to_date('Mar 5 2024', 'Mon DD YYYY')"]
    ["select to_timestamp('2024-03-15 13:45:30', 'YYYY-MM-DD HH24:MI:SS') = timestamptz '2024-03-15 13:45:30', to_timestamp('03/15/2024 01:45 PM', 'MM/DD/YYYY HH12:MI AM') = timestamptz '2024-03-15 13:45'"]
    ["select id, to_char(ts, 'YYYY-MM-DD HH24:MI:SS'), to_char(ts, 'DD Mon YYYY'), to_char(ts, 'FMMonth FMDD, YYYY'), to_char(ts, 'Day'), to_char(ts, 'HH12:MI AM'), to_char(ts, 'MS US') from d order by id"]
    ["select id, to_char(dt, 'YYYY/MM/DD'), to_char(ts, 'Q IW DDD D ID'), to_char(ts, 'dy DY mon MON') from d order by id"]
    ["select to_char(1234.5, '9999.99'), to_char(5, '000'), to_char(-12.3, '999.9'), to_char(1234567, '9,999,999'), to_char(3.14159, 'FM999.00'), to_char(12345, '99')"]
    ["select id, (ts at time zone 'UTC') = tz, tz at time zone 'America/New_York', ts at time zone 'Asia/Tokyo' from d order by id"]
    ["select id, ts::text, tz::text, dt::text from d order by id"]
    ["select id, concat('at ', ts), format('%s', dt) from d order by id"]
    ["select localtimestamp <= now()::timestamp, clock_timestamp() >= now(), transaction_timestamp() = now(), statement_timestamp() >= now()"]
    ["select current_user"]
    ["select id from d where extract(year from ts) = 2024 and date_trunc('month', ts) = timestamp '2024-03-01'"]]))

(deftest aggregate-filter
  (same-steps
   [["create table s (id int, g text, v int)"]
    ["insert into s values (1, 'a', 10), (2, 'a', null), (3, 'b', 5), (4, 'b', 7), (5, 'c', 1)"]
    ["select count(*) filter (where v > 5), sum(v) filter (where g = 'b'), count(*) from s"]
    ["select g, count(*) filter (where v is not null) as n, max(v) filter (where id > 1) from s group by g order by g"]
    ["select array_agg(id order by id desc) filter (where v > 1) from s"]
    ["select g from s group by g having count(*) filter (where v > 6) > 0 order by g"]
    ["select count(*) filter (where 1) from s"]
    ["select lower(g) filter (where v > 1) from s"]]))

(deftest window-functions
  (same-steps
   [["create table w (id int, dept text, sal int)"]
    ["insert into w values (1, 'a', 100), (2, 'a', 200), (3, 'a', 200), (4, 'b', 50), (5, 'b', null), (6, 'c', 300)"]
    ["select id, row_number() over (order by id) from w order by id"]
    ["select id, rank() over (partition by dept order by sal), dense_rank() over (partition by dept order by sal) from w order by id"]
    ["select id, percent_rank() over (order by sal), cume_dist() over (order by sal) from w order by id"]
    ["select id, ntile(4) over (order by id), ntile(2) over (partition by dept order by id) from w order by id"]
    ["select id, lag(sal) over (order by id), lead(sal, 2) over (order by id), lag(sal, 1, 0) over (order by id) from w order by id"]
    ["select id, first_value(id) over (partition by dept order by id), last_value(id) over (partition by dept order by id) from w order by id"]
    ["select id, last_value(id) over (partition by dept order by id rows between unbounded preceding and unbounded following) from w order by id"]
    ["select id, nth_value(id, 2) over (order by id) from w order by id"]
    ["select id, sum(sal) over (order by id), sum(sal) over (), count(*) over (partition by dept) from w order by id"]
    ["select id, sum(sal) over (order by sal), avg(sal) over (partition by dept) from w order by id"]
    ["select id, sum(id) over (order by id rows between 1 preceding and 1 following) from w order by id"]
    ["select id, sum(id) over (order by id rows 2 preceding) from w order by id"]
    ["select id, sum(id) over (order by sal range between 50 preceding and current row) from w order by id"]
    ["select id, count(*) over (order by sal groups between 1 preceding and current row) from w order by id"]
    ["select id, max(sal) over (order by id rows between current row and unbounded following) from w order by id"]
    ["select id, sum(sal) filter (where sal > 100) over (partition by dept) from w order by id"]
    ["select id, row_number() over win, sum(sal) over win from w window win as (partition by dept order by id) order by id"]
    ["select dept, sum(sal), rank() over (order by sum(sal) desc nulls last) from w group by dept order by dept"]
    ["select id, row_number() over (order by sal desc nulls last, id) as rn from w order by rn"]
    ["select id, row_number() over (partition by dept order by id) as rn from w order by dept, rn desc"]
    ["select * from (select id, dept, row_number() over (partition by dept order by sal desc) as rn from w) x where rn = 1 order by id"]
    ["select id, sal - lag(sal) over (order by id) as diff from w order by id"]
    ["select distinct dept, count(*) over (partition by dept) from w order by dept"]
    ["select row_number() over (order by id) from w where id < 3 order by 1"]
    ["select id from w where row_number() over () > 1"]
    ["select row_number() from w"]
    ["select id, lower(dept) over () from w"]
    ["select sum(row_number() over ()) over () from w"]
    ["select id, row_number() over missing from w"]]))

(deftest views
  (same-steps
   [["create table p (id int primary key, name text, score int)"]
    ["insert into p values (1, 'Jane Doe', 10), (2, 'John Doe', 20), (3, 'Alex Roe', null)"]
    ["create view high as select id, name from p where score > 15"]
    ["select * from high"]
    ["create view named (pid, label) as select id, upper(name) from p"]
    ["select pid, label from named order by pid"]
    ["select n.label, h.name from named n join high h on h.id = n.pid"]
    ["select * from named x (a, b) where a < 3 order by a"]
    ["create view nested as select pid from named where pid > 1"]
    ["select count(*) from nested"]
    ["insert into p values (4, 'Sam Poe', 30)"]
    ["select * from high order by id"]
    ["create view high as select 1"]
    ["create or replace view high as select id, name, score from p where score > 25"]
    ["select * from high"]
    ["create or replace view high as select id from p"]
    ["create or replace view high as select id, score from p"]
    ["create view v2 (a, b, c, d) as select id from p"]
    ["create table high (x int)"]
    ["drop view p"]
    ["drop table high"]
    ["drop view missing"]
    ["drop view if exists missing"]
    ["drop table p"]
    ["drop view named"]
    ["drop view named cascade"]
    ["select * from nested"]
    ["alter table p rename to people"]
    ["select * from high order by id"]
    ["drop table people cascade"]
    ["select * from high"]]))

(deftest create-table-as
  (same-steps
   [["create table src (id int, name text, amount numeric(8,2))"]
    ["insert into src values (1, 'a', 1.50), (2, 'b', 2.25), (3, 'c', null)"]
    ["create table copy as select * from src where id < 3"]
    ["select * from copy order by id"]
    ["create table renamed (x, y) as select id, name from src"]
    ["select * from renamed order by x"]
    ["create table empty as select id, name from src with no data"]
    ["select count(*) from empty"]
    ["insert into empty values (9, 'z')"]
    ["select * from empty"]
    ["create table copy as select 1"]
    ["create table if not exists copy as select 1"]
    ["create table calc as select id * 2 as doubled, 'k' as label, amount + 1 as more from src"]
    ["select * from calc order by doubled"]
    ["create table toomany (a, b, c) as select id from src"]
    ["create table dup as select id, id from src"]]))

(deftest more-ddl
  (same-steps
   [["create table parent (id int primary key, code text unique)"]
    ["create table child (id int, pid int references parent (id) on update cascade, pcode text references parent (code) on update set null)"]
    ["insert into parent values (1, 'a'), (2, 'b')"]
    ["insert into child values (10, 1, 'a'), (11, 2, 'b'), (12, 1, null)"]
    ["update parent set id = id + 100"]
    ["select * from child order by id"]
    ["update parent set code = 'z' where code = 'a'"]
    ["select * from child order by id"]
    ["create table gchild (cid int, pid int, foreign key (pid) references parent (id) on update restrict)"]
    ["insert into gchild values (1, 101)"]
    ["update parent set id = 5 where id = 101"]
    ["create table t (a int constraint a_pos check (a > 0), b int constraint b_key unique)"]
    ["alter table t rename constraint a_pos to a_positive"]
    ["insert into t values (-1, 1)"]
    ["alter table t rename constraint b_key to b_unique"]
    ["insert into t values (1, 1), (2, 1)"]
    ["alter table t rename constraint missing to x"]
    ["alter table t rename constraint a_positive to b_unique"]
    ["create type mood as enum ('sad', 'ok', 'happy')"]
    ["create table m (id int, v mood, vs mood[])"]
    ["insert into m values (1, 'ok', array['sad', 'ok']::mood[]), (2, 'happy', null)"]
    ["alter type mood rename value 'ok' to 'fine'"]
    ["select id, v::text, vs::text from m order by id"]
    ["select id from m where v = 'fine'"]
    ["select id from m where v < 'happy' order by id"]
    ["alter type mood rename value 'missing' to 'x'"]
    ["alter type mood rename value 'sad' to 'happy'"]]))

(deftest json-extras
  (same-steps
   [["create table d (id int, j jsonb, js json)"]
    ["insert into d values (1, '{\"a\": 1, \"b\": {\"c\": [1, 2, 3]}, \"n\": null}', '{\"a\": 1,  \"b\": [1, 2]}'), (2, '[\"x\", \"y\", 3]', '[1, 2]'), (3, '\"x\"', null)"]
    ["select id, j ?? 'a', j ?? 'x' from d order by id"]
    ["select id, j ??| array['a', 'y'], j ??& array['x', 'y'] from d order by id"]
    ["select id from d where j ?? ? order by id" "x"]
    ["select js ?? 'a' from d"]
    ["select id, j #- '{b,c,0}', j #- '{0}' from d where id < 3 order by id"]
    ["select 5 # -3"]
    ["select j - 'a', j - 1, j - array['a', 'b'] from d where id = 1"]
    ["select j - 0, j - -1, j - array['x'] from d where id = 2"]
    ["select j['b']['c'][1], j['a'] from d where id = 1"]
    ["select js['a'] from d"]
    ["select jsonb_set(j, '{b,c,1}', '\"z\"'), jsonb_set(j, '{q}', '5'), jsonb_set(j, '{q}', '5', false) from d where id = 1"]
    ["select jsonb_set(j, '{5}', '9'), jsonb_set(j, '{-9}', '0') from d where id = 2"]
    ["select jsonb_insert(j, '{1}', '\"new\"'), jsonb_insert(j, '{1}', '\"new\"', true) from d where id = 2"]
    ["select jsonb_insert(j, '{a}', '2') from d where id = 1"]
    ["select jsonb_insert(j, '{z}', '2') from d where id = 1"]
    ["select jsonb_strip_nulls(j), jsonb_pretty(j) from d where id = 1"]
    ["select jsonb_extract_path(j, 'b', 'c'), jsonb_extract_path_text(j, 'b', 'c', '2'), json_extract_path_text(js, 'b', '0') from d where id = 1"]
    ["select json_build_object('a', 1, 'b', 'x', 'c', null, 'd', true), json_build_array(1, 'a', null, 2.5)"]
    ["select to_json('x'::text), to_json(5), to_json(array[1, 2]), json_typeof('{}'), json_array_length('[1, 2]')"]
    ["select json_build_object('k', js) from d where id = 1"]
    ["select jsonb_exists(j, 'a'), jsonb_exists_any(j, array['q', 'a']), jsonb_exists_all(j, array['q', 'a']) from d where id = 1"]]))

(deftest array-slices
  (same-steps
   [["create table a (id int, xs int[], ts text[])"]
    ["insert into a values (1, '{1,2,3,4,5}', '{a,b,c}'), (2, '{}', null), (3, null, '{x}')"]
    ["select id, xs[2:3], xs[:2], ts[2:5], xs[4:2] from a order by id"]
    ["select (array[1, 2, 3])[2:3], (array['a', 'b'])[:1]"]
    ["select xs[0:2] from a where id = 1"]
    ["select array_upper(xs, 1), array_lower(xs, 1), array_ndims(xs), array_ndims(array[[1, 2], [3, 4]]) from a order by id"]
    ["select array_replace(xs, 3, 30), array_positions(array[1, 2, 1], 1), trim_array(xs, 2) from a where id = 1"]
    ["select trim_array(xs, 9) from a where id = 1"]]))

(deftest catalog-queries
  (same-steps
   [["create table accounts (id serial primary key, email varchar(100) not null unique, balance numeric(10,2) default 0, active boolean default true, note text default 'x', created timestamptz default now())"]
    ["create table entries (id bigint generated always as identity primary key, account_id int references accounts (id) on delete cascade, amount float8, tags text[])"]
    ["create index entries_amount_idx on entries (amount)"]
    ["create view big as select id from entries where amount > 100"]
    ["create sequence counter start 5 increment 2"]
    ["select table_name, table_type, is_insertable_into from information_schema.tables where table_schema = current_schema() order by table_name"]
    ["select count(*) from information_schema.tables where table_schema = current_schema() and table_name = 'schema_migrations'"]
    ["select table_name, column_name, ordinal_position, column_default, is_nullable, data_type, character_maximum_length, numeric_precision, numeric_scale, udt_name, is_identity, identity_generation from information_schema.columns where table_schema = current_schema() and table_name in ('accounts', 'entries') order by table_name, ordinal_position"]
    ["select table_name, column_name, data_type from information_schema.columns where table_schema = current_schema() and table_name = 'big'"]
    ["select constraint_name, table_name, constraint_type from information_schema.table_constraints where table_schema = current_schema() and constraint_type <> 'CHECK' order by constraint_name"]
    ["select constraint_name, table_name, column_name, ordinal_position, position_in_unique_constraint from information_schema.key_column_usage where table_schema = current_schema() order by constraint_name, ordinal_position"]
    ["select constraint_name, unique_constraint_name, update_rule, delete_rule from information_schema.referential_constraints where constraint_schema = current_schema()"]
    ["select sequence_name, data_type, start_value, minimum_value, increment, cycle_option from information_schema.sequences where sequence_schema = current_schema() order by sequence_name"]
    ["select table_name, check_option from information_schema.views where table_schema = current_schema()"]
    ["select count(*) from information_schema.schemata where schema_name = current_schema()"]
    ["select tablename, hasindexes, hastriggers from pg_tables where schemaname = current_schema() order by tablename"]
    ["select tablename, indexname from pg_indexes where schemaname = current_schema() order by indexname"]
    ["select viewname from pg_catalog.pg_views where schemaname = current_schema()"]
    ["select sequencename, data_type::text, start_value, increment_by, cycle, last_value from pg_sequences where schemaname = current_schema() order by sequencename"]
    ["select nextval('counter')"]
    ["select last_value from pg_sequences where schemaname = current_schema() and sequencename = 'counter'"]
    ["select count(*) from pg_namespace where nspname = current_schema()"]
    ["select to_regclass('accounts') is not null, to_regclass('missing') is null"]
    ["select pg_try_advisory_lock(42), pg_advisory_unlock(42), pg_advisory_unlock(42)"]
    ["select * from information_schema.nonexistent"]]))

(deftest locking-clauses
  (same-steps
   [["create table q (id int primary key, state text)"]
    ["insert into q values (1, 'new'), (2, 'new'), (3, 'done')"]
    ["select id from q where state = 'new' order by id limit 1 for update skip locked"]
    ["select * from q where id = 2 for update nowait"]
    ["select * from q for share"]
    ["select * from q for no key update"]
    ["select * from q for key share"]
    ["select state, count(*) from q group by state for update"]
    ["select distinct state from q for update"]
    ["select count(*) from q for update"]]))

(deftest row-constructors
  (same-steps
   [["create table ch (id int primary key, channel int, name text)"]
    ["create table used (channel int, name text)"]
    ["insert into ch values (1, 10, 'a'), (2, 20, 'b'), (3, null, 'c'), (4, 40, null)"]
    ["insert into used values (10, 'a'), (20, 'x'), (null, 'c')"]
    ["select id from ch where (channel, name) = (10, 'a')"]
    ["select id, (channel, name) <> (20, 'b') from ch order by id"]
    ["select id, (channel, name) < (20, 'b'), (channel, name) <= (20, 'b'), (channel, name) > (10, 'z'), (channel, name) >= (40, null) from ch order by id"]
    ["select id, (channel, name) is distinct from (40, null), (channel, name) is not distinct from (40, null) from ch order by id"]
    ["select id from ch where (channel, name) in ((10, 'a'), (20, 'b')) order by id"]
    ["select id from ch where (channel, name) in ((10, 'a')) order by id"]
    ["select id, (channel, name) not in ((10, 'a'), (20, 'b')) from ch order by id"]
    ["select id, (channel, name) in (select channel, name from used) from ch order by id"]
    ["select id, (channel, name) not in (select channel, name from used) from ch order by id"]
    ["select id from ch c where (c.channel, c.name) not in (select u.channel, u.name from used u where u.channel is not null) order by id"]
    ["select id from ch where (channel, name) in (select channel from used)"]
    ["select id from ch where (channel, name) = (1, 2, 3)"]
    ["select id from ch where (channel, name) = any (select channel, name from used) order by id"]]))

(deftest text-search
  (same-steps
   [["create table node (id int primary key, name text, state text)"]
    ["insert into node values (1, 'NODE3743d0d6', 'Active'), (2, 'node9999', null), (3, null, 'east-1'), (4, 'Other Node', 'west')"]
    ["select id from node n where to_tsvector('simple', coalesce(n.name, '') || ' ' || coalesce(n.state, '') || ' ') @@ to_tsquery('simple', ? || ':*') order by id"
     "NODE3743d0d6"]
    ["select id from node n where to_tsvector('simple', coalesce(n.name, '') || ' ' || coalesce(n.state, '')) @@ to_tsquery('simple', 'node:*') order by id"]
    ["select id from node where to_tsvector('simple', name) @@ to_tsquery('simple', 'node') order by id"]
    ["select id, to_tsvector('simple', state) @@ to_tsquery('simple', 'east-1') from node order by id"]
    ["select to_tsvector('simple', s)::text from (values ('Hello World hello'), ('NODE3743d0d6 east-1 foo-bar-baz'), ('a.b c_d e1.5 -3 4,5'), ('x  y'), (''), ('foo--bar  -baz- 12-34 v1-2'), ('test@example.com www.example.com /usr/bin 1.2.3 3.14 1e5'), ('ab12cd 12ab ab_12 cool-stuff'), ('x0d6 0x1F'), ('one, two; three. four!'), ('it''s')) v(s)"]
    ["select to_tsquery('simple', q)::text from (values ('NODE3743d0d6:*'), ('a & b | !c'), ('a <-> b'), ('a <2> (b | c)'), ('Foo-Bar'), ('''x y'''), ('a:AB'), ('!a'), ('a & (b | c) & !d'), ('a:*B'), ('east-1:*'), ('ab12cd:*')) v(q)"]
    ["select plainto_tsquery('simple', q)::text, phraseto_tsquery('simple', q)::text, websearch_to_tsquery('simple', q)::text from (values ('The Quick fox'), ('foo-bar baz'), ('\"big cat\" -dog or mouse'), ('a & b')) v(q)"]
    ["select to_tsvector('simple', 'a b c') @@ to_tsquery('simple', q) from (values ('a <-> b'), ('a <-> c'), ('a <2> c'), ('b & !c'), ('b | z'), ('!z'), ('(a | z) & c'), ('a:*'), ('z:*'), ('a:A'), ('a <-> b <-> c')) v(q)"]
    ["select 'a b'::tsvector::text, 'b:1 a:2,3'::tsvector::text, 'x & y:*'::tsquery::text"]
    ["select to_tsquery('simple', 'a') @@ to_tsvector('simple', 'a b')"]
    ["select (to_tsvector('simple', 'a b') || to_tsvector('simple', 'c a'))::text"]
    ["select to_tsvector('simple', null), to_tsvector('simple', 'a') @@ null"]
    ["select pg_typeof(to_tsvector('simple', 'a'))::text, pg_typeof(to_tsquery('simple', 'a'))::text"]
    ["select to_tsvector('simple', 'a b'), to_tsquery('simple', 'a & b')"]
    ["select to_tsquery('simple', 'a &')"]
    ["select to_tsquery('simple', '(a')"]]))

(deftest blank-lines
  (same-steps
   [["create table bl (id int, note text)"]
    ["insert into bl values (1, 'a\n\n\nb')"]
    ["with x as (\n\n\n  select id, note\n\n\n  from bl\n)\n\n\nselect id, note,\n\n\n'c\n\n\nd' as lit\nfrom x\n\n\nwhere id = ?" 1]
    ["select $$p\n\n\nq$$ as dollar"]]))

(deftest parameter-metadata
  (same
   (fn [con]
     (jdbc/execute! con ["create table pm (id uuid primary key, t timestamp, s text, n int, b bigint, j jsonb, d date, tz timestamptz, v varchar(10), f float8, ok bool, num numeric, ids uuid[])"])
     (vec (for [sql ["insert into pm (id, t, n) values (?, ?, ?)"
                     "insert into pm values (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
                     "select * from pm p where p.id = ? and t > ? and s in (?, ?) and ? = n and id = any(?) and s like ? limit ? offset ?"
                     "update pm set t = ?, s = upper(?) where id = ? and b between ? and ?"
                     "select ?, ?::int, ? || 'x', n + ?, coalesce(s, ?) from pm"
                     "insert into pm (id) values (?) on conflict (id) do update set j = ?"
                     "select 1 from pm where (id, n) = (?, ?) and id in (select id from pm where s = ?)"
                     "select 1 from pm where ok = ? and num > ? and ids @> ? and j @> ? and ? = any(ids)"
                     "with x as (select ? as a) select * from x"
                     "insert into pm (id, s) select ?, ?"
                     "delete from pm where id = ? returning id"
                     "select 1 from pm where coalesce(id, id) = ? and nullif(n, b) = ? and greatest(f, ?) > 0"
                     "select 1 from pm where case when ok then id end = ? and case n when ? then s else ? end = 'x'"
                     "select 1 from pm where id is distinct from ? and t is not distinct from ?"
                     "select 1"]]
            (with-open [ps (.prepareStatement ^java.sql.Connection con sql)]
              (let [m (.getParameterMetaData ps)]
                (mapv #(vector (.getParameterTypeName m %) (.getParameterType m %) (.getParameterClassName m %))
                      (range 1 (inc (.getParameterCount m)))))))))))

(deftest written-datetime-input
  (same-steps
   [["select 'Tue Dec 31 19:00:00 EST 2019'::timestamp::text as a, 'Tue Dec 31 19:00:00 EST 2019'::timestamptz::text as b, 'Tue Dec 31 19:00:00 EST 2019'::date::text as c"]
    ["select 'Wed Jan 01 00:00:00 UTC 2020'::timestamptz::text as a, 'Tue Dec 31 16:00:00.25 2019 PST'::timestamptz::text as b, 'Dec 31 19:05 2019'::timestamp::text as c"]
    ["select '2019-12-31 23:00:00+00'::date::text as a"]
    ["select 'Tue Dec 31 19:00:00 XYZ 2019'::timestamp"]
    ["select 'Tue Foo 31 19:00:00 2019'::timestamp"]]))

(deftest java-util-date-parameters
  (same
   (fn [con]
     (jdbc/execute! con ["create table jd (t timestamp, tz timestamptz, d date)"])
     (let [d #inst "2020-01-01T00:00:00.000Z"
           run (fn [t]
                 (try
                   (with-open [ps (.prepareStatement ^java.sql.Connection con "insert into jd values (?, ?, ?)")]
                     (dotimes [i 3] (.setObject ps (inc i) d (int t)))
                     (.executeUpdate ps))
                   (catch java.sql.SQLException e (.getSQLState e))))]
       [(mapv run [java.sql.Types/TIMESTAMP java.sql.Types/OTHER java.sql.Types/TIMESTAMP_WITH_TIMEZONE java.sql.Types/VARCHAR])
        (q con ["select t::text, tz::text, d::text from jd order by 1"])
        (with-open [ps (.prepareStatement ^java.sql.Connection con "select ?::text, ?::date::text")]
          (.setObject ps 1 d (int java.sql.Types/VARCHAR))
          (.setObject ps 2 d (int java.sql.Types/DATE))
          (with-open [rs (.executeQuery ps)] (.next rs) [(.getString rs 1) (.getString rs 2)]))]))))

(deftest unnest-arrays
  (same-steps
   [["create table un (id int primary key, tags text[], ids uuid[])"]
    ["insert into un values (1, array['a', 'b'], array['00000000-0000-0000-0000-000000000001'::uuid]), (2, '{}', null), (3, array['c'], array['00000000-0000-0000-0000-000000000002'::uuid, '00000000-0000-0000-0000-000000000003'::uuid])"]
    ["select * from unnest(array[3, 1, 2])"]
    ["select u.id from unnest('{00000000-0000-0000-0000-000000000002,00000000-0000-0000-0000-000000000003}'::uuid[]) as u(id) order by 1"]
    ["select x from unnest(array[1, 2]) as x"]
    ["select * from unnest(array[1, 2]) with ordinality as t(x, n)"]
    ["select * from unnest(array[1, 2, 3], array['a', 'b']) as t(a, b)"]
    ["select un.id, t from un, unnest(un.tags) t order by 1, 2"]
    ["select un.id, t.v from un left join lateral unnest(un.ids) as t(v) on true order by 1, 2"]
    ["select unnest(array[1, 2]) as n"]
    ["select unnest(array[1, 2])"]
    ["select id, unnest(tags) from un order by 1, 2"]
    ["select id, unnest(tags), unnest(array[10, 20, 30]) from un where id = 1"]
    ["select id from un where id in (select unnest(array[1, 3])) order by 1"]
    ["select count(*) from un where 'b' = any(select unnest(tags))"]
    ["select * from unnest(array[[1, 2], [3, 4]])"]
    ["select unnest(null::int[])"]
    ["select distinct unnest(tags) as t from un order by t"]
    ["select * from unnest(1)"]
    ["select ids from un join unnest(array[1, 3]) as k(id) using (id) order by 1"]]))

(deftest bytea-columns
  (let [b #(byte-array (map unchecked-byte %))]
    (same-steps
     [["create table by (id int primary key, data bytea unique, note text)"]
      ["insert into by values (1, ?, 'a'), (2, ?, 'b'), (3, ?, 'c'), (4, ?, 'd')" (b [1 2 255]) (b [0]) (b []) nil]
      ["select * from by order by id"]
      ["select id from by where data = ?" (b [1 2 255])]
      ["select id from by where data > ? order by data" (b [0])]
      ["select id, data::text from by order by data nulls first"]
      ["select data, count(*) from by group by data order by data"]
      ["insert into by values (5, ?, 'e')" (b [0])]
      ["insert into by values (5, ?, 'e') on conflict (data) do update set note = 'dup' returning id, data, note" (b [0])]
      ["select a.id, b.id from by a join by b on a.data = b.data order by 1"]
      ["update by set data = ? where id = 3 returning data" (b [7 8])]
      ["select id from by where data in (?, ?) order by 1" (b [7 8]) (b [1 2 255])]
      ["select array_agg(data order by id) from by where data is not null"]])
    (same
     (fn [con]
       (with-open [ps (.prepareStatement ^java.sql.Connection con "select ?::bytea as a, 'x'::text as t")]
         (.setBytes ps 1 (b [222 173 190 239]))
         (with-open [rs (.executeQuery ps)]
           (.next rs)
           (let [m (.getMetaData rs)
                 pm (.getParameterMetaData ps)]
             [(vec (.getBytes rs 1)) (vec (.getBytes rs "t")) (.getString rs 1) (vec ^bytes (.getObject rs 1))
              [(.getColumnType m 1) (.getColumnTypeName m 1) (.getColumnClassName m 1)]
              [(.getParameterType pm 1) (.getParameterTypeName pm 1) (.getParameterClassName pm 1)]])))))))

(deftest java-time-parameters
  (let [odt (java.time.OffsetDateTime/parse "2020-01-01T00:00:00Z")
        ldt (java.time.LocalDateTime/parse "2020-01-01T00:00:00")]
    (same-steps
     [["create table jt (id int, tz timestamptz, t timestamp, d date)"]
      ["insert into jt values (1, ?, ?, ?)" odt ldt (java.time.LocalDate/parse "2020-01-01")]
      ["select id from jt where tz = ? and tz <= ? and t = ? and d = ?" odt odt ldt (java.time.LocalDate/parse "2020-01-01")]
      ["select tz::text, t::text, d::text from jt"]
      ["select id from jt where tz = ?" (java.time.Instant/parse "2020-01-01T00:00:00Z")]
      ["select id from jt where tz = ?" (java.time.ZonedDateTime/parse "2020-01-01T00:00:00Z[UTC]")]])))

(deftest json-aggregates
  (same-steps
   [["create table ja (g text, r text, v int)"]
    ["insert into ja values ('a', 'z', 1), ('a', 'y', 2), ('b', 'x', 3), ('b', null, null)"]
    ["select g, json_agg(json_build_object('r', r, 'v', v) order by r) as c from ja group by g order by g"]
    ["select g, json_agg(v order by r desc)::text from ja group by g order by g"]
    ["select json_agg(distinct g)::text from ja"]
    ["select json_object_agg(r, v order by v)::text from ja where r is not null"]
    ["select json_object_agg(r, v)::text from ja"]
    ["select json_agg(v)::text from ja where false"]
    ["select g, json_agg(v)::text from ja group by g having count(*) > 1 order by g"]]))

(deftest arrays-are-pgjdbc-arrays
  (same
   (fn [con]
     (let [^java.sql.Connection con con
           created (.createArrayOf con "text" (object-array ["a" "b"]))]
       (with-open [ps (.prepareStatement con "select array_agg(x order by x), cardinality(?) from (values (2), (1)) v(x)")]
         (.setArray ps 1 created)
         (with-open [rs (.executeQuery ps)]
           (.next rs)
           (let [a (.getObject rs 1)]
             [(instance? org.postgresql.jdbc.PgArray a) (instance? org.postgresql.jdbc.PgArray created)
              (vec (.getArray ^java.sql.Array a)) (.getBaseTypeName ^java.sql.Array a) (str a) (.getInt rs 2)])))))))

(deftest threads-sharing-a-transaction-connection
  ;; pgjdbc runs one statement at a time per connection, so no update is lost
  (same
   (fn [con]
     (let [^java.sql.Connection con con
           rows 400
           threads 8]
       (jdbc/execute! con ["create table event (id int primary key, published boolean)"])
       (doseq [id (range 1 (inc rows))]
         (jdbc/execute! con ["insert into event values (?, false)" id]))
       (.setAutoCommit con false)
       (->> (range threads)
            (mapv (fn [t]
                    (future
                      (doseq [id (range (inc t) (inc rows) threads)]
                        (jdbc/execute! con ["update event set published = true where id = ?" id])))))
            (run! deref))
       (jdbc/execute-one! con ["select count(*) filter (where published) as published from event"])))))

(deftest row-expressions-order-and-group
  ;; a row sorts and groups element by element; null elements sort last ascending
  (same-steps
   [["create table j (job int, kind text, name text, n int)"]
    ["insert into j values (1, 'a', 'x', 1), (1, 'a', 'x', 2), (2, 'b', null, 3), (2, null, 'y', 4), (null, 'c', 'z', 5)"]
    ["select n from j order by (job, kind, name), n"]
    ["select n from j order by (job, kind, name) desc, n"]
    ["select n from j order by (kind, job) nulls first, n"]
    ["select n, count(*) over (partition by (job, kind, name)) from j order by n"]
    ["select n, row_number() over (order by (job, name) desc) from j order by n"]
    ["select distinct on ((job, kind, name)) n from j order by (job, kind, name), n"]
    ["select array_agg(n order by (kind, name)) from j"]]))

(deftest row-compared-with-subquery
  ;; (a, b) = (select x, y ...) compares with the subquery's one row; no row gives null,
  ;; more than one is an error
  (same-steps
   [["create table mismatch (job_id int, kind text, name text, reserved_at timestamptz, reserved_on text, seen_on text, seen_at timestamptz, mismatched boolean)"]
    ["insert into mismatch (job_id, kind, name, reserved_at, reserved_on) values (1, 'device', 'dev-1', '2026-01-01T00:00:00Z', 'pod-a'), (2, 'device', 'dev-1', '2026-01-02T00:00:00Z', 'pod-a'), (3, 'device', 'dev-2', '2026-01-01T00:00:00Z', 'pod-b')"]
    [(str "update mismatch set seen_on = 'pod-x', seen_at = cast('2026-01-03T00:00:00Z' as timestamptz), mismatched = reserved_on <> 'pod-x' "
          "where (job_id, kind, name) = (select latest.job_id, latest.kind, latest.name from mismatch latest "
          "where latest.kind = ? and latest.name = ? order by latest.reserved_at desc, latest.job_id limit 1) "
          "and reserved_at <= cast('2026-01-03T00:00:00Z' as timestamptz) and (seen_at is null or seen_at <= cast('2026-01-03T00:00:00Z' as timestamptz)) "
          "returning job_id, seen_on, mismatched")
     "device" "dev-1"]
    ["select job_id from mismatch where (kind, name) = (select kind, name from mismatch where job_id = 99)"]
    ["select ((kind, name) = (select kind, name from mismatch where job_id = 99)) is null from mismatch where job_id = 1"]
    ["select job_id from mismatch where (kind, name) = (select kind, name from mismatch) order by 1"]
    ["select job_id from mismatch where (select kind, name from mismatch where job_id = 3) = (kind, name) order by 1"]
    ["select job_id from mismatch where (job_id, name) < (select 2, 'dev-1') order by 1"]
    ["select job_id from mismatch m where (m.kind, m.name) <> (select o.kind, o.name from mismatch o where o.job_id = m.job_id) order by 1"]
    ["select job_id from mismatch where (kind, name) = (select kind from mismatch where job_id = 1)"]]))

(deftest names-ending-in-as
  ;; "daas (" must not read as "da" followed by "as ("
  (same-steps
   [["create table daas (id int, name text)"]
    ["insert into daas values (1, 'x')"]
    ["create table copy_as as select id from daas"]
    ["select * from copy_as"]
    ["create view view_as as select name from daas"]
    ["select * from view_as"]]))

(deftest enum-labels-with-spaces-and-quotes
  (same-steps
   [["create type spaced as enum ('Business Partner' , 'it''s',\n 'x,y')"]
    ["select 'Business Partner'::spaced a, 'it''s'::spaced b, 'x,y'::spaced c"]
    ["select 'Business'::spaced"]
    ["create type trailing as enum ('a',)"]]))

(deftest nulls-not-distinct
  (same-steps
   [["create table nnd (a int, b int, constraint nnd_uq unique nulls not distinct (a, b))"]
    ["insert into nnd values (1, null)"]
    ["insert into nnd values (1, null)"]
    ["insert into nnd values (null, null)"]
    ["insert into nnd values (null, null)"]
    ["create table nndi (a int)"]
    ["create unique index nndi_a on nndi (a) nulls not distinct"]
    ["insert into nndi values (null)"]
    ["insert into nndi values (null)"]
    ["create table nd (a int)"]
    ["create unique index nd_a on nd (a) nulls distinct"]
    ["insert into nd values (null), (null)"]
    ["select count(*) from nd"]]))

(deftest timestamp-precision-and-offset-spacing
  (same-steps
   [["create table tsp (a timestamp(6) without time zone, b timestamp(3) with time zone)"]
    ["insert into tsp values ('2023-05-11 07:32:24', '2023-05-11 07:32:24.421 +00:00')"]
    ["select a, b from tsp"]
    ["select '2023-05-11 07:32:24.421099 +02:00'::timestamptz = '2023-05-11 05:32:24.421099+00'::timestamptz"]]))

(deftest replica-identity-is-accepted
  (same-steps
   [["create table ri (id int primary key)"]
    ["alter table ri replica identity full"]
    ["alter table ri replica identity using index ri_pkey"]
    ["alter table ri replica identity default"]
    ["insert into ri values (1)"]
    ["select * from ri"]]))

(deftest parenthesized-joins
  ;; pg_dump writes view bodies with joins in parentheses
  (same-steps
   [["create table ja (id int, job int, at int)"]
    ["create table jb (job int, name text)"]
    ["create table jc (job int, n int)"]
    ["insert into ja values (1, 10, 1), (2, 10, 2), (3, 20, 1), (4, 30, 5)"]
    ["insert into jb values (10, 'x'), (20, 'y')"]
    ["insert into jc values (10, 7)"]
    ["select ja.id from (ja join (select job, max(at) as at from ja group by job) latest on ja.job = latest.job and ja.at = latest.at) order by ja.id"]
    ["select ja.id, jb.name, jc.n from ((ja left join jb on ja.job = jb.job) left join jc on jc.job = ja.job) order by ja.id"]
    ["select ja.id, jb.name from ja join (jb join jc on jb.job = jc.job) on ja.job = jb.job order by ja.id"]
    ["select ja.id from ja, (jb cross join jc) where ja.job = jb.job order by ja.id"]
    ["create view jv as select ja.id, jb.name from (ja join jb on ja.job = jb.job)"]
    ["select * from jv order by id"]
    ["update ja set at = 9 from (jb join jc on jb.job = jc.job) where ja.job = jb.job"]
    ["delete from ja using (jb join jc on jb.job = jc.job) where ja.job = jb.job"]
    ["select * from ja order by id"]]))

(deftest materialized-views
  (same-steps
   [["create table mvt (job int, at int)"]
    ["insert into mvt values (10, 1), (10, 2), (20, 5)"]
    ["create materialized view mv as select job, max(at) as at from mvt group by job"]
    ["select * from mv order by job"]
    ["insert into mvt values (30, 7)"]
    ["select * from mv order by job"]
    ["create unique index mv_job on mv (job)"]
    ["refresh materialized view mv"]
    ["select * from mv order by job"]
    ["refresh materialized view concurrently mv"]
    ["select count(*) from mv"]
    ["create materialized view mv_empty (j) as select job from mvt with no data"]
    ["refresh materialized view mv_empty with data"]
    ["select * from mv_empty order by j"]
    ["refresh materialized view mvt"]
    ["drop materialized view mv"]
    ["drop materialized view if exists mv"]
    ["select * from mv"]]))

(deftest generated-columns
  (same-steps
   [["create table gen (quantity int, cost_per_unit numeric, total_cost numeric generated always as (round((quantity * cost_per_unit), 2)) stored not null, label text generated always as (upper(note)) stored, note text)"]
    ["insert into gen (quantity, cost_per_unit, note) values (3, 1.555, 'a')"]
    ["insert into gen values (2, 2.5, default, default, 'b')"]
    ["insert into gen (quantity, cost_per_unit, total_cost) values (1, 1, 5)"]
    ["insert into gen (quantity, cost_per_unit) values (null, 1)"]
    ["select * from gen order by quantity"]
    ["update gen set quantity = quantity + 10, note = 'z' where note = 'a' returning total_cost, label"]
    ["update gen set total_cost = 1"]
    ["update gen set total_cost = default where quantity = 2"]
    ["insert into gen (quantity, cost_per_unit, note) values (4, 1, 'b') on conflict do nothing returning total_cost"]
    ["alter table gen rename column quantity to qty"]
    ["insert into gen (qty, cost_per_unit) values (5, 2) returning total_cost"]
    ["select * from gen order by qty"]]))

(deftest full-text-index-with-regconfig
  (same-steps
   [["create table fts (a text, b text)"]
    ["create index fts_ftx on fts using gin (to_tsvector('simple'::regconfig, ((coalesce(a, ''::text) || ' '::text) || coalesce(b, ''::text))))"]
    ["insert into fts values ('Hello World', null), ('other', 'thing')"]
    ["select a from fts where to_tsvector('simple'::regconfig, a) @@ to_tsquery('simple', 'hello')"]]))

(deftest text-search-english
  (same-steps
   [["select to_tsvector('english', 'The quick brown foxes were running over the lazy dogs')::text"]
    ["select to_tsvector('english', 'Generously communicated arsenals: dying, lying, skies, news, proceeding')::text"]
    ["select to_tsvector('english', 'state-of-the-art self-serving NODE3743d0d6 test@example.com 1.2.3 -42 /usr/bin')::text"]
    ["select to_tsvector('The connections were nationally rationalized')::text"]
    ["select to_tsquery('english', 'running & !the & (dogs | cats)')::text"]
    ["select to_tsquery('english', 'cat <-> the <-> dog')::text"]
    ["select to_tsquery('english', 'the <-> cat <2> sat')::text"]
    ["select to_tsquery('english', 'connections:*')::text"]
    ["select to_tsquery('english', 'the & a')::text"]
    ["select plainto_tsquery('english', 'the cats are running')::text"]
    ["select phraseto_tsquery('english', 'the cat sat on the mat')::text"]
    ["select websearch_to_tsquery('english', '\"the running dogs\" or cats -the -foxes')::text"]
    ["select websearch_to_tsquery('simple', 'a b or c d or e')::text"]
    ["select to_tsvector('english', 'Cats were running') @@ to_tsquery('english', 'cat & run')"]
    ["select to_tsvector('english', 'the cat sat on the mat') @@ phraseto_tsquery('english', 'cat sat on a mat')"]
    ["select to_tsvector('Cats') @@ plainto_tsquery('cat')"]
    ["create table posts (id int, title text, body text)"]
    ["insert into posts values (1, 'Running dogs', 'The dogs ran over the hills'), (2, 'Cats', 'A cat sleeps')"]
    ["create materialized view post_search as select id, to_tsvector(coalesce(title, '') || ' ' || coalesce(body, '')) as doc from posts with no data"]
    ["refresh materialized view post_search"]
    ["select id, doc::text from post_search order by id"]
    ["select id from post_search where doc @@ to_tsquery('dog & hill') order by id"]]))

(deftest list-partitions
  ;; the shape pg_dump writes: tables, then attach, then constraints
  (same-steps
   [["create table inv (id int not null, partitioned boolean not null, amount int) partition by list (partitioned)"]
    ["create table inv_yes (id int not null, partitioned boolean not null, amount int)"]
    ["create table inv_no (id int not null, partitioned boolean not null, amount int)"]
    ["insert into inv_no values (1, false, 10)"]
    ["alter table only inv attach partition inv_yes for values in (true)"]
    ["alter table only inv attach partition inv_no for values in (false)"]
    ["alter table inv add constraint inv_pkey primary key (id, partitioned)"]
    ["insert into inv values (2, true, 20), (3, false, 30)"]
    ["select * from inv order by id"]
    ["select * from inv_yes order by id"]
    ["select * from inv_no order by id"]
    ["insert into inv_yes values (4, true, 40) returning *"]
    ["insert into inv_yes values (5, false, 50)"]
    ["insert into inv_no values (1, false, 11)"]
    ["insert into inv values (1, true, 12)"]
    ["update inv set partitioned = true where id = 3"]
    ["select * from inv_yes order by id"]
    ["update inv_yes set partitioned = false where id = 4"]
    ["update inv_yes set amount = amount + 1 returning *"]
    ["delete from inv_no where amount = 10"]
    ["select * from inv order by id, partitioned"]
    ["select y.id, n.id from inv_yes y left join inv_no n on n.id = y.id order by y.id"]
    ["create table inv_ref (inv_id int, partitioned boolean, foreign key (inv_id, partitioned) references inv (id, partitioned))"]
    ["insert into inv_ref values (2, true)"]
    ["insert into inv_ref values (9, true)"]
    ["create table loose (id int, partitioned boolean)"]
    ["insert into inv values (7, null, 1)"]
    ["alter table inv_yes attach partition loose for values in (true)"]
    ["alter table loose attach partition inv_yes for values in (true)"]
    ["alter table inv attach partition loose for values in (true)"]]))

(deftest range-and-default-partitions
  (same-steps
   [["create table ev (id int, at date, kind text) partition by range (at)"]
    ["create table ev_old partition of ev for values from (minvalue) to ('2024-01-01')"]
    ["create table ev_2024 partition of ev for values from ('2024-01-01') to ('2025-01-01')"]
    ["insert into ev values (1, '2023-06-01', 'a'), (2, '2024-06-01', 'b'), (3, '2024-12-31', 'c')"]
    ["insert into ev values (4, '2025-01-01', 'd')"]
    ["insert into ev values (5, null, 'e')"]
    ["create table ev_rest partition of ev default"]
    ["insert into ev values (4, '2025-01-01', 'd'), (5, null, 'e')"]
    ["select id from ev_old order by id"]
    ["select id from ev_2024 order by id"]
    ["select id from ev_rest order by id"]
    ["create table ev_dup partition of ev default"]
    ["create table ev_2025 (id int, at date, kind text)"]
    ["alter table ev attach partition ev_2025 for values from ('2025-01-01') to ('2026-01-01')"]
    ["select id from ev_rest order by id"]
    ["truncate ev_old"]
    ["select id from ev order by id"]
    ["drop table ev_2024"]
    ["select id from ev order by id"]
    ["insert into ev values (6, '2024-03-01', 'f')"]
    ["create table mc (a int, b int, v text) partition by range (a, b)"]
    ["create table mc_low partition of mc for values from (minvalue, minvalue) to (10, 5)"]
    ["create table mc_mid partition of mc for values from (10, 5) to (20, maxvalue)"]
    ["insert into mc values (1, 100, 'x'), (10, 4, 'y'), (10, 5, 'z'), (20, 999, 'w')"]
    ["insert into mc values (21, 0, 'q')"]
    ["select v from mc_low order by v"]
    ["select v from mc_mid order by v"]
    ["drop table ev"]
    ["select * from ev_old"]]))

(deftest nested-partitions-and-unique-on-partition
  (same-steps
   [["create table tk (id int, region text, yr int) partition by list (region)"]
    ["create table tk_east partition of tk for values in ('east') partition by range (yr)"]
    ["create table tk_east_old partition of tk_east for values from (minvalue) to (2020)"]
    ["create table tk_east_new partition of tk_east for values from (2020) to (maxvalue)"]
    ["create table tk_west partition of tk for values in ('west', null)"]
    ["create unique index tk_east_new_id on tk_east_new (id)"]
    ["insert into tk values (1, 'east', 2010), (1, 'east', 2021), (2, 'west', 2021), (3, null, 1)"]
    ["insert into tk values (1, 'east', 2022)"]
    ["insert into tk values (1, 'west', 2022)"]
    ["insert into tk values (9, 'north', 2022)"]
    ["select id, yr from tk_east order by yr"]
    ["select id, yr from tk_east_new"]
    ["select id, region from tk_west order by id"]
    ["insert into tk_east values (5, 'east', 1999) returning *"]
    ["insert into tk_east values (6, 'west', 1999)"]
    ["select count(*) from tk_east_old"]]))

(deftest qualified-wildcards
  (same-steps
   [["create table qw (id int primary key, qty int, cost numeric)"]
    ["create table qw_note (qw_id int, note text)"]
    ["insert into qw values (1, 2, 3.5), (2, 4, 1.25)"]
    ["insert into qw_note values (1, 'a'), (2, 'b')"]
    ["select qw.* from qw order by id"]
    ["select x.*, n.note from qw x join qw_note n on n.qw_id = x.id order by x.id"]
    ["select n.*, x.* from qw x join qw_note n on n.qw_id = x.id order by x.id"]
    ["select new.*, old.qty from qw new join qw old on new.id = old.id order by new.id"]
    ["select s.* from (select id, qty * 2 as dbl from qw) s order by s.id"]
    ["select c.* from (with c as (select id from qw) select * from c) c order by id"]
    ["select x.* from qw x where x.id in (select y.id from qw y where y.qty > 2)"]
    ["update qw new set qty = old.qty + 10 from qw old where new.id = old.id and new.id = 1 returning new.*, old.qty as original_qty, old.cost as original_cost"]
    ["update qw set cost = 9 where id = 2 returning qw.*"]
    ["update qw q set cost = 8 from qw_note n where n.qw_id = q.id and n.note = 'b' returning q.*, n.*"]
    ["insert into qw values (3, 1, 1) returning qw.*"]
    ["insert into qw as ins values (4, 1, 1) returning ins.*"]
    ["delete from qw d using qw_note n where n.qw_id = d.id and n.note = 'a' returning d.*, n.note"]
    ["select * from qw order by id"]
    ["select nope.* from qw"]]))

(deftest update-returning-new-and-old-on-partitioned-table
  (same-steps
   [["create table est (id int not null, partitioned boolean not null, quantity numeric, cost_per_unit numeric, total_cost numeric generated always as (round((quantity * cost_per_unit), 2)) stored, primary key (id, partitioned)) partition by list (partitioned)"]
    ["create table est_yes partition of est for values in (true)"]
    ["create table est_no partition of est for values in (false)"]
    ["insert into est (id, partitioned, quantity, cost_per_unit) values (1, true, 2, 1.5), (2, false, 3, 2)"]
    ["update est new set quantity = 5 from est old where new.id = old.id and new.id = 1 returning new.*, old.quantity as original_quantity, old.total_cost as original_total_cost"]
    ["update est_no new set quantity = 7 from est old where new.id = old.id and new.id = 2 returning new.*, old.total_cost as original_total_cost"]
    ["select * from est order by id"]]))
