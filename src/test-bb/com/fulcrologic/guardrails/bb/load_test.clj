(ns com.fulcrologic.guardrails.bb.load-test
  "Loads every namespace under src/main in babashka."
  (:require
   [clojure.java.io :as io]
   [clojure.string :as str]
   [clojure.test :refer [deftest is testing]]))

(def skipped
  "Namespaces that cannot load in babashka for reasons outside guardrails."
  '#{com.fulcrologic.guardrails.malli.fulcro-spec-helpers}) ; needs the optional fulcro-spec dependency

(defn- file->ns [root f]
  (-> (str (.relativize (.toPath (io/file root)) (.toPath f)))
      (str/replace #"\.(clj|cljc|bb)$" "")
      (str/replace java.io.File/separator ".")
      (str/replace "_" "-")
      symbol))

(defn main-namespaces []
  (->> (file-seq (io/file "src/main"))
       (filter #(re-find #"\.(clj|cljc|bb)$" (.getName %)))
       (map #(file->ns "src/main" %))
       (remove skipped)
       sort))

(deftest all-namespaces-load
  (let [nses (main-namespaces)]
    (is (< 10 (count nses)) "found the namespaces under src/main")
    (doseq [n nses]
      (testing (str n)
        (is (nil? (require n)) (str n " loads"))))))
