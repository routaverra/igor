(ns routaverra.igor.adapter
  (:require [clojure.java.io :as io]
            [clojure.string :as string])
  (:import [java.io File StringWriter BufferedReader InputStreamReader]))

(defn env [] :clj)

(defn system-text? [x]
  (boolean
   (or (string/includes? x "===")
       (string/includes? x "---")
       (string/includes? x "UNSATISFIABLE"))))

(defmulti minizinc-solution-seq
  "Spawn the solver for the generated model and return a lazy solution source:

     {:solutions <lazy seq of xfn-applied solution lines>
      :complete? <promise delivering a bool at end-of-stream>
      :error     <promise delivering the stderr string (non-zero exit) or nil>}

   The lazy seq realizes the process stdout on demand — the fundamental thing a
   backend produces is a lazy sequence of solutions. Completeness (the solver
   proved it enumerated everything / optimality) and errors are only known once
   the stream ends, so they are carried out-of-band via promises that are
   delivered when the seq is realized to its end.

   Because the promises are delivered at end-of-stream, only fully-realizing
   consumers (->set, maximize, minimize) may deref them; a consumer that stops
   early (witness taking `first`) must not, or it will block forever."
  (fn [env _all? _mzn _xfn _opts] env))

(defmethod minizinc-solution-seq :clj
  [_env all? mzn xfn {:keys [timeout-ms]}]
  (let [temp-file (doto (File/createTempFile "igor" ".mzn") .deleteOnExit)
        _ (spit temp-file mzn)
        args (cond-> ["minizinc"]
               all?       (conj "-a")
               timeout-ms (conj "--time-limit" (str timeout-ms))
               :always    (conj (.getAbsolutePath temp-file)))
        proc (.exec (Runtime/getRuntime) (into-array String args))
        out-reader (BufferedReader. (InputStreamReader. (.getInputStream proc)))
        xf (or xfn identity)
        complete? (promise)
        error (promise)
        ;; Fired exactly once, at natural end-of-stream: drain stderr, reap the
        ;; process, close the reader, and publish completeness + any error.
        finish! (fn [complete-acc]
                  (let [err-writer (StringWriter.)]
                    (io/copy (.getErrorStream proc) err-writer)
                    (let [exit (.waitFor proc)]
                      (.close out-reader)
                      (deliver complete? complete-acc)
                      (deliver error (when (not= exit 0) (.toString err-writer))))))
        step (fn step [lines complete-acc]
               (lazy-seq
                (if-let [ls (seq lines)]
                  (let [line (first ls)
                        ;; The completion marker is itself system text, so detect
                        ;; it before the filter drops the line.
                        complete-acc' (or complete-acc
                                          (string/includes? line "=========="))]
                    (if (system-text? line)
                      (step (rest ls) complete-acc')
                      (cons (xf line) (step (rest ls) complete-acc'))))
                  (do (finish! complete-acc) nil))))]
    {:solutions (step (line-seq out-reader) false)
     :complete? complete?
     :error error}))
