(ns alto.textIO
  (:import java.io.FileNotFoundException)
  (:use [alto.lexer :only (make-next)])
  (:use [alto.parser :only (parser)])
  (:use [alto.checker :only (split-decl check-program-5tuple)])
  (:use [alto.genIR :only (transform-5tuple gen-from-6tuple)])
  (:use [alto.machine :only (load-and-go)])
  (:use clojure.java.io)
  (:use clojure.pprint))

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
      (pprint transformed2)
      (pprint triple (writer "out.txt"))
      (print "Result: ")
      (load-and-go triple))
    (catch FileNotFoundException e (println "File not found."))
    #_(catch Exception e (println (str "A problem was found. "
                                       (.getMessage e)
                                       "\nExecution ending.")))))

(defn display-usage [args]
  (println "Usage: lein run <filename>"))
