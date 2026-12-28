(ns com.fulcrologic.guardrails.bb.spec-test
  "The spec flavor in babashka: >defn/>defn-/>def are checked when guardrails is enabled; >defprotocol defines a plain
   (unchecked) protocol that every kind of implementation can extend, plus the `::Proto` spec."
  (:require
   [clojure.spec.alpha :as s]
   [clojure.test :refer [deftest is testing]]
   [com.fulcrologic.guardrails.core :refer [>defn >defn- >def >defprotocol => ?]]))

(def enabled? (boolean (System/getProperty "guardrails.enabled")))

(defmacro rejected?
  "True iff `form` throws a guardrails validation error (the test config sets `:throw? true`)."
  [form]
  `(try ~form false
        (catch clojure.lang.ExceptionInfo e#
          (if (= :com.fulcrologic.guardrails/validation-error (:type (ex-data e#))) true (throw e#)))))

(>def ::name string?)

(>defn greet [n] [::name => string?] (str "hi " n))
(>defn- bad-return [] [=> int?] "not an int")
(>defn maybe-len [s] [(? string?) => int?] (count s))

(deftest guarded-functions
  (testing "good calls pass"
    (is (= "hi bob" (greet "bob")))
    (is (= 3 (maybe-len "abc")))
    (is (= 0 (maybe-len nil))))
  (testing "bad calls are rejected iff guardrails is enabled"
    (is (= enabled? (rejected? (greet 42))))
    (is (= enabled? (rejected? (bad-return))))
    (is (= enabled? (rejected? (maybe-len [1 2]))))))

(deftest guarded-def
  (is (s/valid? ::name "x"))
  (is (not (s/valid? ::name 1))))

(>defprotocol Store
  "An item store."
  (fetch [::Store int? => string?] [::Store int? string? => string?] "Fetches an item.")
  (size [::Store => int?]))

(defrecord RecordStore [items]
  Store
  (fetch [_ id] (get items id "none"))
  (fetch [_ id default] (get items id default))
  (size [_] (count items)))

(deftype TypeStore []
  Store
  (fetch [_ id] (str "type-" id))
  (fetch [_ id default] (str "type-" id "-" default))
  (size [_] 0))

(extend-protocol Store
  String
  (fetch ([this id] (str this id)) ([this id d] (str this id d)))
  (size [this] (count this)))

(extend-type clojure.lang.Keyword
  Store
  (fetch ([this id] (str (name this) id)) ([this id d] (str (name this) id d)))
  (size [_] 1))

(defn reified []
  (reify Store
    (fetch [_ id] (str "reified-" id))
    (fetch [_ id d] (str "reified-" id d))
    (size [_] 7)))

(deftest guarded-protocol
  (let [rec (->RecordStore {1 "one"})]
    (testing "every kind of implementation works"
      (is (= "one" (fetch rec 1)))
      (is (= "dflt" (fetch rec 2 "dflt")))
      (is (= 1 (size rec)))
      (is (= "type-1" (fetch (->TypeStore) 1)))
      (is (= "s1" (fetch "s" 1)))
      (is (= "s1x" (fetch "s" 1 "x")))
      (is (= 3 (size "abc")))
      (is (= "k1" (fetch :k 1)))
      (is (= "reified-1" (fetch (reified) 1)))
      (is (= 7 (size (reified)))))
    (testing "protocol calls are NOT checked in babashka"
      (is (= "none" (fetch rec "not-an-int")))
      (is (= "s:x" (fetch "s" :x))))
    (testing "::Store validates values that satisfy the protocol"
      (is (satisfies? Store rec))
      (is (s/valid? ::Store rec))
      (is (s/valid? ::Store "a string"))
      (is (s/valid? ::Store :kw))
      (is (s/valid? ::Store (reified)))
      (is (not (s/valid? ::Store 42))))))

(>defn describe [st] [::Store => string?] (str "store " (pr-str st)))

(deftest protocol-spec-in-guarded-fn
  (is (string? (describe (->RecordStore {}))))
  (is (= enabled? (rejected? (describe 42)))))
