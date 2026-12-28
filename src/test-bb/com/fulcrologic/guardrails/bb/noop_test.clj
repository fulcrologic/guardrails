(ns com.fulcrologic.guardrails.bb.noop-test
  "The noop namespace in babashka: plain defn/defprotocol, never checked."
  (:require
   [clojure.test :refer [deftest is]]
   [com.fulcrologic.guardrails.noop :refer [>defn >defprotocol =>]]))

(>defn noop-greet [n] [string? => string?] (str "hi " n))

(>defprotocol NoopProto (noop-m [::NoopProto int? => int?]))

(extend-protocol NoopProto String (noop-m [this n] (+ n (count this))))

(deftest noop-never-checks
  (is (= "hi 1" (noop-greet 1)))
  (is (= 4 (noop-m "abc" 1)))
  (is (satisfies? NoopProto "x")))
