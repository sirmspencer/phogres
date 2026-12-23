(ns pg-tester.review-values-test
  "regression tests for value comparison, arithmetic and text output, compared against real postgres"
  (:require [clojure.test :refer [deftest]]
            [pg-tester.harness :refer [same-steps]])
  (:import [java.util TimeZone]))

(defn- with-zone
  "runs f with the jvm default zone set, which pgjdbc also sends as the postgres session zone"
  [zone f]
  (let [original (TimeZone/getDefault)]
    (try
      (TimeZone/setDefault (TimeZone/getTimeZone ^String zone))
      (f)
      (finally
        (TimeZone/setDefault original)))))

(deftest jsonb-objects-compare-values
  (same-steps
   [["select '{\"a\":1}'::jsonb = '{\"a\":2}'::jsonb, '{\"a\":1}'::jsonb <> '{\"a\":2}'::jsonb"]
    ["select '{\"a\":1}'::jsonb < '{\"a\":2}'::jsonb, '{\"a\":3}'::jsonb > '{\"a\":2}'::jsonb"]
    ["select '{\"b\":1,\"aa\":2}'::jsonb < '{\"b\":2,\"aa\":1}'::jsonb, '{\"a\":2,\"b\":1}'::jsonb < '{\"a\":1,\"c\":1}'::jsonb"]
    ["select '{\"z\":1,\"aa\":1}'::jsonb < '{\"bb\":1,\"aa\":1}'::jsonb, '{\"a\":{\"x\":1}}'::jsonb < '{\"a\":1,\"bb\":1}'::jsonb"]
    ["create table t (id int, j jsonb)"]
    ["insert into t values (1, '{\"a\":3,\"bb\":1}'), (2, '{\"a\":1,\"bb\":2}'), (3, '{\"a\":1,\"bb\":1}'), (4, '{\"a\":{\"x\":2}}'), (5, '{\"a\":{\"x\":1}}'), (6, '{\"a\":[1]}')"]
    ["select id from t order by j, id"]
    ["select count(distinct j) from t"]]))

(deftest timestamptz-arithmetic-across-dst
  (with-zone "America/New_York"
    #(same-steps
      [["select ('2020-03-09 00:00-04'::timestamptz - '2020-03-08 00:00-05'::timestamptz)::text"]
       ["select ('2020-03-08 00:00-05'::timestamptz + interval '24 hours')::text"]
       ["select ('2020-03-08 00:00-05'::timestamptz + interval '1 day')::text"]
       ["select ('2020-03-08 00:00-05'::timestamptz + interval '1 month 1 day 2 hours')::text"]
       ["select ('2020-03-09 00:00-04'::timestamptz - interval '24 hours')::text"]
       ["select ('2020-03-09 00:00'::timestamp - '2020-03-08 00:00'::timestamp)::text"]
       ["select ('2020-03-08 00:00'::timestamp + interval '24 hours')::text"]])))

(deftest non-finite-floats-compare-across-types
  (same-steps
   [["create table t (f float8, r real)"]
    ["insert into t values ('Infinity', 'NaN'), ('-Infinity', '-Infinity'), ('NaN', 1), (1, 'Infinity')"]
    ["select f::text from t where f > 0 order by f"]
    ["select r::text from t where r > 0 order by r"]
    ["select f::text from t where f < 1.5 order by f"]
    ["select count(*) from t where f = 'NaN'::float8"]]))

(deftest float-text-output
  (same-steps
   [["select v::text from unnest(array['1', '1.5', '-2', '1e14', '123456789012345', '1e15', '1e20', '1.2345678901234568e+17', '0.0001', '1e-5', '0.00012345678', '1.5e300', '1e-310', '5e-324', '1.7976931348623157e308', 'NaN', 'Infinity', '-Infinity', '-0', '0.30000000000000004']::float8[]) v"]
    ["select v::text from unnest(array['1', '100000', '999999', '1e6', '1234567', '12345678', '0.0001', '1e-5', '3.4e38', '0.1', '1.4e-45', 'NaN', 'Infinity', '-Infinity', '-0']::float4[]) v"]
    ["select array['1', '1e20', 'NaN', '-0']::float8[]::text, 'x' || 1e20::float8, concat(2.5::float4, '|', 1e-7::float8)"]]))

(deftest json-timestamps
  (with-zone "UTC"
    #(same-steps
      [["select to_json(timestamp '2020-01-01 10:00:00.12')::text, to_json(timestamp '2020-01-01 10:00')::text"]
       ["select to_json(date '2020-01-01')::text, json_build_array(timestamp '2020-01-01 10:00:00.5')::text"]])))

(deftest strpos-counts-characters
  (same-steps
   [["select strpos('😀abc', 'a'), position('b' in '😀😀abc'), strpos('abc', 'z')"]]))
