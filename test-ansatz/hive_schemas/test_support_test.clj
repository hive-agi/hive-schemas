(ns hive-schemas.test-support-test
  "The kernel fixture itself (needs the ansatz kernel; runs under
   -M:ansatz-test only). One JVM holds one kernel session, so a subject name
   is taken by the first namespace that defines it. A second namespace asking
   for the same name is told so, where it used to run its tests against an
   unbound function."
  (:require [clojure.test :refer [deftest testing is]]
            [hive-schemas.test-support :as ts]))

;; SPDX-License-Identifier: MIT
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

(def ^:private owner 'hive-schemas.test-support-test)

(def ^:private subject
  '[(malli.core/=> tsOwned [:=> [:cat nat-int?] nat-int?])
    (ansatz.core/defn tsOwned [n] n)])

(deftest a-subject-is-defined-once-and-kept
  (ts/ensure-subject! owner "tsOwned" subject)
  (is (ts/kernel-has? "tsOwned"))
  (is (= 4 (long ((ns-resolve (the-ns owner) 'tsOwned) 4))))
  (testing "asking again from the owning namespace changes nothing"
    (is (nil? (ts/ensure-subject! owner "tsOwned" subject)))))

(deftest a-name-another-namespace-took-is-refused
  (ts/ensure-subject! owner "tsOwned" subject)
  (let [other (ns-name (create-ns 'hive-schemas.test-support-test.other))
        thrown (try (ts/ensure-subject! other "tsOwned" subject)
                    (catch clojure.lang.ExceptionInfo e (ex-data e)))]
    (is (= :hive-schemas.test-support/subject-name-taken (:error thrown)))
    (is (= "tsOwned" (:subject thrown)))
    (is (= other (:ns thrown)))))
