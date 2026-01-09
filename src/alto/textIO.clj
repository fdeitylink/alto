(ns alto.textIO
  (:require
   [alto.checker :refer [split-decl check-program-5tuple]]
   [alto.genIR :refer [transform-5tuple gen-from-6tuple]]
   [alto.lexer :refer [make-next]]
   [alto.machine :refer [load-and-go]]
   [alto.parser :refer [parser]]
   [clojure.java.io :as io]
   [clojure.pprint :as pp])
  (:import java.io.FileNotFoundException))

(defn process-filename [file-name]
  (try
    (let [content-str  (slurp file-name)
          next-token   (make-next content-str)
          tree         (parser next-token)
          transformed  (split-decl tree)
          transformed2 (transform-5tuple transformed)
          triple       (gen-from-6tuple transformed2)]
      (println "File:")
      (println content-str)
      (check-program-5tuple transformed)
      (println "Transformed2 Tree:")
      (pp/pprint transformed2)
      (pp/pprint triple (io/writer "out.txt"))
      (print "Result: ")
      (load-and-go triple))
    (catch FileNotFoundException _ (println "File not found."))
    #_(catch Exception e (println (str "A problem was found. "
                                       (.getMessage e)
                                       "\nExecution ending.")))))

(defn display-usage [_]
  (println "Usage: lein run <filename>"))
