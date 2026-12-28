(ns com.fulcrologic.guardrails.bb.malli-test
  "The Malli flavor in babashka: >defn/>defn-/>def are checked when guardrails is enabled; >defprotocol defines a plain
   (unchecked) protocol plus the `::Proto` schema."
  (:require
   [clojure.test :refer [deftest is testing]]
   [com.fulcrologic.guardrails.malli.core :refer [>defn >defn- >def >defprotocol =>]]
   [com.fulcrologic.guardrails.malli.registry :as gr.reg]
   [malli.core :as m]))

(def enabled? (boolean (System/getProperty "guardrails.enabled")))

(defmacro rejected?
  "True iff `form` throws a guardrails validation error (the test config sets `:throw? true`)."
  [form]
  `(try ~form false
        (catch clojure.lang.ExceptionInfo e#
          (if (= :com.fulcrologic.guardrails/validation-error (:type (ex-data e#))) true (throw e#)))))

(defn valid? [schema x] (m/validate schema x {:registry gr.reg/registry}))

(>def ::name :string)

(>defn greet [n] [::name => :string] (str "hi " n))
(>defn- bad-return [] [=> :int] "not an int")
(>defn maybe-len [s] [[:maybe :string] => :int] (count s))

(deftest guarded-functions
  (testing "good calls pass"
    (is (= "hi bob" (greet "bob")))
    (is (= 3 (maybe-len "abc")))
    (is (= 0 (maybe-len nil))))
  (testing "bad calls are rejected iff guardrails is enabled"
    (is (= enabled? (rejected? (greet 42))))
    (is (= enabled? (rejected? (bad-return))))
    (is (= enabled? (rejected? (maybe-len [1 2]))))))

(defn registered? [k] (contains? @gr.reg/schema-atom k))

(deftest guarded-def
  ;; As on the JVM, the Malli `>def` registers its schema only when guardrails is enabled.
  (is (= enabled? (registered? ::name)))
  (when enabled?
    (is (valid? ::name "x"))
    (is (not (valid? ::name 1)))))

(>defprotocol MStore
  "An item store."
  (mfetch [::MStore :int => :string] "Fetches an item."))

(defrecord MRecordStore [items]
  MStore
  (mfetch [_ id] (get items id "none")))

(extend-protocol MStore
  String
  (mfetch [this id] (str this id)))

(deftest guarded-protocol
  (let [rec (->MRecordStore {1 "one"})
        r   (reify MStore (mfetch [_ id] (str "reified-" id)))]
    (testing "every kind of implementation works"
      (is (= "one" (mfetch rec 1)))
      (is (= "s1" (mfetch "s" 1)))
      (is (= "reified-1" (mfetch r 1))))
    (testing "protocol calls are NOT checked in babashka"
      (is (= "none" (mfetch rec "not-an-int"))))
    (is (= enabled? (registered? ::MStore)))
    (when enabled?
      (testing "::MStore validates values that satisfy the protocol"
        (is (valid? ::MStore rec))
        (is (valid? ::MStore "s"))
        (is (valid? ::MStore r))
        (is (not (valid? ::MStore 42)))))))

(>defn describe [st] [::MStore => :string] (str "store " (pr-str st)))

(deftest protocol-schema-in-guarded-fn
  (is (string? (describe (->MRecordStore {}))))
  (is (= enabled? (rejected? (describe 42)))))
