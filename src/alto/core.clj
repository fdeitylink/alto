(ns alto.core
  (:gen-class)
  (:require
   [alto.textIO :refer (process-filename display-usage)]))

(defn -main
  "Compiler entry point."
  [& args]
  (if (= (count args) 1)
    (process-filename (first args))
    (display-usage args)))
