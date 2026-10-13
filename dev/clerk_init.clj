(ns clerk-init
  (:require [nextjournal.clerk :as clerk]))

(def native-namespaces
  '[routaverra.igor.native.domains
    routaverra.igor.native.fixpoint
    routaverra.igor.native.search
    routaverra.igor.native.engine
    routaverra.igor.native.propagators
    routaverra.igor.native.globals
    routaverra.igor.native.sets])

(defn serve
  "Pre-loads the native-solver namespaces, then starts Clerk. Workaround
   for nextjournal/clerk#497: Clerk's analyzer NPEs on defrecord in an
   unloaded namespace. Requiring the namespace first puts the records
   into the runtime so the analyzer can resolve them."
  [opts]
  (run! require native-namespaces)
  (clerk/serve! opts)
  @(promise))

(defn show
  "REPL helper: pre-loads namespaces, serves, and shows the given file."
  [path]
  (run! require native-namespaces)
  (clerk/serve! {:port 7777})
  (clerk/show! path))
