(ns com.fulcrologic.guardrails.bb.runner
  "Entry point of the babashka smoke check (`bb test-bb`). Not part of the JVM (kaocha) or CLJS test suites.

   `smoke`  runs the load and behaviour tests. Whether guardrails is enabled is decided by the `guardrails.enabled`
            system property, which is read at macro-expansion time, so `bb test-bb` runs this in two processes.
   `notice` checks the one-time babashka protocol notice (needs guardrails enabled and NOT silent)."
  (:require
   [clojure.test :as t]))

(def suites
  {"smoke"  '[com.fulcrologic.guardrails.bb.load-test
              com.fulcrologic.guardrails.bb.spec-test
              com.fulcrologic.guardrails.bb.malli-test
              com.fulcrologic.guardrails.bb.noop-test]
   "notice" '[com.fulcrologic.guardrails.bb.notice-test]})

(defn -main [& [suite]]
  (let [nses (or (get suites (or suite "smoke"))
                 (do (println "Unknown suite" suite "- expected one of" (keys suites)) (System/exit 2)))]
    (println "guardrails.enabled =" (pr-str (System/getProperty "guardrails.enabled")))
    (apply require nses)
    (let [{:keys [fail error]} (apply t/run-tests nses)]
      (System/exit (if (zero? (+ fail error)) 0 1)))))
