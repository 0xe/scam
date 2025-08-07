(ns scam.core
  (:gen-class))

(require '[scam.interpreter :as interpreter])

(defn -main
  "I don't do a whole lot ... yet."
  [& args]
  (interpreter/eval-scm args interpreter/ROOT))
