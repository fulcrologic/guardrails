(ns com.fulcrologic.guardrails.bb.notice-test
  "Run with guardrails enabled and NOT silent: the first >defprotocol expansion in babashka reports, once per process,
   that protocol calls are not checked."
  (:require
   [clojure.string :as str]
   [clojure.test :refer [deftest is]]
   [com.fulcrologic.guardrails.core]
   [com.fulcrologic.guardrails.malli.core]))

(defn- notices [s] (count (re-seq #"NOT checked in babashka" s)))

(deftest one-time-protocol-notice
  (is (System/getProperty "guardrails.enabled") "this test needs -Dguardrails.enabled")
  (is (nil? (System/getProperty "guardrails.silent")) "this test needs guardrails.silent unset")
  (let [out (with-out-str
              (binding [*ns* (find-ns 'com.fulcrologic.guardrails.bb.notice-test)]
                (eval '(com.fulcrologic.guardrails.core/>defprotocol P1 (p1 [::P1 => int?])))
                (eval '(com.fulcrologic.guardrails.malli.core/>defprotocol P2 (p2 [::P2 => :int])))
                (eval '(com.fulcrologic.guardrails.core/>defprotocol P3 (p3 [::P3 => int?])))))]
    (print out)
    (is (= 1 (notices out)) "the notice is reported exactly once")
    (is (str/includes? out ">defprotocol"))))
