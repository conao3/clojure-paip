(ns cljpaip.core
  (:require
   [clojure.tools.logging :as log]
   [cljpaip.chapter6.eliza :as eliza])
  (:gen-class))

(defn -main
  "The entrypoint."
  [& args]
  (if (= ["eliza"] args)
    (eliza/chat)
    (log/info args)))
