(ns hive-schemas.verified-test
  "Rung-E proof for the differential-verification facet (needs the ansatz Lean 4
   CIC kernel — runs ONLY under `clojure -M:ansatz-test`, never the pinned
   Maven build). Two claims:

     1. faithfulness  — an `a/defn` subject whose `m/=>` schema is registered
                        agrees with the kernel evaluator across generated inputs
                        (verified-divergence -> nil).
     2. teeth         — a well-typed but source-unfaithful runtime (an
                        elaboration bug) is CAUGHT here, though rung A (malli
                        conformance) is blind to it: its output still conforms.

   The single schema `[:=> [:cat nat-int? nat-int?] nat-int?]` on `vdiff2` is the shared
   source: malli reads it for conformance, the kernel term is elaborated from
   the SAME schema, and the differential lane pins runtime value against kernel
   whnf. Mirrors ansatz.malli-surface-test/test-differential-lane, but exercised
   through hive-schemas.verified (the nil/violation-message oracle idiom)."
  (:require [clojure.test :refer [deftest testing is use-fixtures]]
            [ansatz.core :as a]
            [ansatz.kernel.env :as env]
            [ansatz.kernel.name :as kname]
            [malli.core :as m]
            [hive-schemas.verified :as v]
            [hive-schemas.test-support :as ts]))

;; SPDX-License-Identifier: MIT
;; Copyright (C) 2026 Pedro Gomes Branquinho (BuddhiLW) <pedrogbranquinho@gmail.com>

;; schema FIRST — the m/=> registry is namespace-keyed (like instrumentation);
;; `declare` gives the var a compile-time binding before the fixture's a/defn
;; sets its root AND installs the matching kernel term. The teeth test injects
;; its faulty runtime through verified-divergence's :runtime seam instead of
;; rebinding this var.
(declare vdiff2)
(m/=> vdiff2 [:=> [:cat nat-int? nat-int?] nat-int?])

;; Scope subjects (see the scope tests below). vint-sub is over unbounded :int, so
;; the kernel term is Int and negatives are exercised; the refused ones carry a
;; schema the differential lane cannot encode, so verified-divergence answers a
;; message for them.
(declare vint-add vint-sub vbounded vpos vkw)
(m/=> vint-add [:=> [:cat :int :int] :int])
(m/=> vint-sub [:=> [:cat :int :int] :int])
(m/=> vbounded [:=> [:cat [:int {:min -5 :max 5}]] :int])
(m/=> vpos [:=> [:cat pos-int?] pos-int?])
(m/=> vkw [:=> [:cat :keyword] :keyword])

;; Boot the kernel once, then elaborate `vdiff2` from its m/=> schema into the
;; live env (idempotent: skipped when already present).
(use-fixtures :once
  (ts/subject-fixture 'hive-schemas.verified-test
                      ["vdiff2" '[(ansatz.core/defn vdiff2 [x y]
                                   (match-as x Nat Nat (zero y) (succ [k] (+ 1 (vdiff2 k y)))))]]
                      ["vint-add" '[(ansatz.core/defn vint-add [x y] (+ x y))]]
                      ["vint-sub" '[(ansatz.core/defn vint-sub [x y] (- x y))]]
                      ["vbounded" '[(ansatz.core/defn vbounded [x] (+ x 1))]]
                      ["vpos"     '[(ansatz.core/defn vpos [x] (+ x 1))]]
                      ["vkw"      '[(ansatz.core/defn vkw [x] x)]]))

;; --- claim 1: faithfulness (macro-synthesized deftest) -----------------------
;; vdiff2's compiled runtime agrees with the kernel across 15 generated inputs.
(v/deftrifecta-verified vdiff2-faithful hive-schemas.verified-test/vdiff2 :runs 15)

;; --- claim 2: teeth — rung E catches what rung A cannot ----------------------
(deftest differential-catches-what-conformance-misses
  (testing "malli conformance (rung A) accepts a wrong-but-well-typed output;
            the differential lane (rung E) catches it against the kernel term"
    (let [buggy   (fn [x y] (+ x y 1))    ; well-typed: always an int, but +1 wrong
          int?-ok (m/validator :int)]
      ;; rung A is blind: the elaboration-bug output still conforms to :int
      (is (int?-ok (buggy 3 4))
          "conformance oracle accepts the wrong-but-well-typed value")
      ;; rung E is not: runtime (x+y+1) diverges from the kernel term (x+y).
      ;; The faulty runtime is INJECTED through the :runtime seam; vdiff2's var
      ;; is never rebound.
      (let [msg (v/verified-divergence 'hive-schemas.verified-test 'vdiff2 15
                                       {:runtime buggy})]
        (is (some? msg) "differential lane flags the divergence conformance missed")
        (is (re-find #"(?i)diverg" msg) (str "message names the divergence: " msg)))
      (is (nil? (v/verified-divergence 'hive-schemas.verified-test 'vdiff2 15))
          "the real subject is untouched by the injected double"))))

;; --- honest-error surface: no m/=> schema -> a message, not a throw ----------
(deftest missing-schema-is-a-message
  (testing "verified-divergence stays in the nil/message idiom even when the
            subject carries no m/=> schema"
    (let [msg (v/verified-divergence 'hive-schemas.verified-test 'not-a-fn 5)]
      (is (some? msg) "missing-schema returns a message, does not throw"))))

;; --- stated scope: what the differential lane covers on ansatz 0.2.715 -------
;; The ns docstring and the README state this scope; these tests pin it.
(defn- kernel-type [const-name]
  (str (.-type (env/lookup (a/env) (kname/from-string const-name)))))

(deftest scope-nat-subject-is-over-nat
  (testing "nat-int? elaborates to kernel Nat, never Int"
    (is (re-find #"const Nat" (kernel-type "vdiff2")))
    (is (not (re-find #"const Int" (kernel-type "vdiff2"))))))

(deftest scope-int-subject-is-over-int
  (testing "unbounded :int elaborates to kernel Int (0.2.715), not Nat"
    (is (re-find #"const Int" (kernel-type "vint-add")))
    (is (not (re-find #"const Nat" (kernel-type "vint-add")))))
  (testing "a faithful Int subject agrees with the kernel"
    (is (nil? (v/verified-divergence 'hive-schemas.verified-test 'vint-add 25)))
    (is (nil? (v/verified-divergence 'hive-schemas.verified-test 'vint-sub 25))))
  (testing "the lane exercises NEGATIVE inputs: a runtime that truncates at zero
            (the Nat reading of subtraction) is caught on an :int subject"
    (let [msg (v/verified-divergence 'hive-schemas.verified-test 'vint-sub 50
                                     {:runtime (fn [x y] (max 0 (- x y)))})]
      (is (some? msg) "Nat-style truncation diverges from the Int kernel term")
      (is (re-find #"(?i)diverg" msg) (str msg)))))

(deftest scope-refused-schemas-answer-a-message
  (testing "schemas the lane cannot encode are reported, not silently passed"
    (doseq [[sym frag] [['vbounded #"(?i)bounded :int"]
                        ['vpos     #"(?i)unsupported generator"]
                        ['vkw      #"(?i)opaque"]]]
      (let [msg (v/verified-divergence 'hive-schemas.verified-test sym 5)]
        (is (some? msg) (str sym " must not verify as nil"))
        (is (re-find frag (str msg)) (str sym ": " msg))))))
