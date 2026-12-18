;; muschel's test namespaces that run on Jolt. Not listed: the Geschichte
;; filesystem and the git builtin (Geschichte is not on the Jolt classpath yet)
;; and the Spindel session (test-spindel/).
(ns jolt-runner
  (:require [clojure.test :as t]))

(def namespaces
  '[muschel.arith-test
    muschel.awk-host-test
    muschel.awk-test
    muschel.budget-test
    muschel.builtins-test
    muschel.cli-test
    muschel.diff-test
    muschel.emit-test
    muschel.env-test
    muschel.errors-test
    muschel.exec-test
    muschel.fs-disk-test
    muschel.fs-mount-test
    muschel.fs-test
    muschel.fs-versioned-test
    muschel.host-builtin-test
    muschel.host.sandboxed-integration-test
    muschel.host.sandboxed-test
    muschel.lex-test
    muschel.mvdan-sh-test
    muschel.parse-test
    muschel.permit-argv-any-test
    muschel.permit-test
    muschel.sandbox-containment-test
    muschel.sandbox-escape-test
    muschel.session-test
    muschel.text-path-builtins-test
    muschel.trace-test
    muschel.version-store-test
    muschel.write-builtins-test])

(defn- runnable?
  "^:integration tests start a JVM (`clojure -M:cli`); Jolt runs the CLI in
   process through cli-test's other tests."
  [v]
  (not (:integration (meta v))))

(defn -main [& _]
  (apply require namespaces)
  (let [summary (binding [t/*report-counters* (ref t/*initial-report-counters*)]
                  (doseq [ns namespaces]
                    (t/do-report {:type :begin-test-ns :ns (the-ns ns)})
                    (t/test-vars (filter runnable? (vals (ns-interns ns))))
                    (t/do-report {:type :end-test-ns :ns (the-ns ns)}))
                  @t/*report-counters*)]
    (t/do-report (assoc summary :type :summary))
    (System/exit (if (t/successful? summary) 0 1))))
