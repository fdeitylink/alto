(ns alto.machine
  (:require
   [alto.helperFunctions :refer [lookup]]
   [alto.machineAltoRuntime :refer :all]
   [alto.machineStruct :refer :all]))

; New code representation
; (
;  list of static variables
;  list of init instructions
;  list of (label instruction-list)
; )

; global environment

(defn build-genv-table [names]
  (loop [names names lst '()]
    (if (empty? names)
      (apply hash-map lst)
      (recur (rest names) (conj lst (atom nil) (first names))))))

; local environment

(def empty-lenv '())

; machine execution

(defn run-machine [code jump-table prim-table genv lenv vstack cstack]
  ;(println vstack)
  ;(println (first code))
  ;(println lenv)
  (if (empty? code)
    'stopping
    (let [instr (first code)]
      (cond (symbol? instr)
            (recur (rest code) jump-table prim-table genv lenv vstack cstack)
            (ldc? instr)
            (let [v (instr-arg1 instr)]
              (recur (rest code) jump-table prim-table genv lenv (conj vstack v) cstack))
            (load? instr)
            (let [v (lookup (instr-arg1 instr) lenv)]
              (recur (rest code) jump-table prim-table genv lenv (conj vstack v) cstack))
            (load-global? instr)
            (let [v (deref (genv (instr-arg1 instr)))]
              (recur (rest code) jump-table prim-table genv lenv (conj vstack v) cstack))
            (extend? instr)
            (let [x (instr-arg1 instr)
                  v (first vstack)
                  x+v (list x v)]
              (recur (rest code) jump-table prim-table genv (conj lenv x+v) (rest vstack) cstack))
            (store? instr)
            (let [ref (genv (instr-arg1 instr))]
              (reset! ref (first vstack))
              (recur (rest code) jump-table prim-table genv lenv (rest vstack) cstack))
            (prim? instr)
            (let [new-vstack ((prim-table (instr-arg1 instr)) vstack)]
              (recur (rest code) jump-table prim-table genv lenv new-vstack cstack))
            (invoke? instr)
            (let [new-cstack (conj cstack lenv (rest code))
                  new-code   (jump-table (instr-arg1 instr))]
              (recur new-code jump-table prim-table genv empty-lenv vstack new-cstack))
            (invoke-closure? instr)
            (let [f (first vstack)]
              (if (closure-object? f)
                (let [data  (closure-data f)
                      label (closure-label f)
                      new-cstack (conj cstack lenv (rest code))
                      new-code (jump-table label)
                      new-lenv (conj empty-lenv (list closure-var-num data))]
                  (recur new-code jump-table prim-table genv new-lenv (rest vstack) new-cstack))
                (throw (Exception. (str "In run-machine, expected closure, not " f)))))
            (tail-invoke? instr)
            (let [new-code   (jump-table (instr-arg1 instr))]
              (recur new-code jump-table prim-table genv empty-lenv vstack cstack))
            (tail-invoke-closure? instr)
            (let [f (first vstack)]
              (if (closure-object? f)
                (let [data  (closure-data f)
                      label (closure-label f)
                      new-code (jump-table label)
                      new-lenv (conj empty-lenv (list closure-var-num data))]
                  (recur new-code jump-table prim-table genv new-lenv (rest vstack) cstack))
                (throw (Exception. (str "In run-machine, expected closure, not " f)))))
            (create-closure? instr)
            (let [label (instr-arg1 instr)
                  data  (first vstack)
                  ob    (new-closure label data)]
              (recur (rest code) jump-table prim-table genv lenv (conj (rest vstack) ob) cstack))
            (return? instr)
            (let [new-code (first cstack)
                  cstack1  (rest cstack)
                  new-lenv (first cstack1)
                  cstack2  (rest cstack1)]
              (recur new-code jump-table prim-table genv new-lenv vstack cstack2))
            (goto? instr)
            (let [new-code (jump-table (instr-arg1 instr))]
              (recur new-code jump-table prim-table genv lenv vstack cstack))
            (if-not-goto? instr)
            (let [v (first vstack)
                  new-code (jump-table (instr-arg1 instr))]
              (if v
                (recur (rest code) jump-table prim-table genv lenv (rest vstack) cstack)
                (recur new-code jump-table prim-table genv lenv (rest vstack) cstack)))
            (if-icmpeq-goto? instr)
            (let [v1 (first vstack)
                  v2 (second vstack)
                  new-vstack (rest (rest vstack))
                  new-code (jump-table (instr-arg1 instr))]
              (if (= v1 v2)
                (recur new-code jump-table prim-table genv lenv new-vstack cstack)
                (recur (rest code) jump-table prim-table genv lenv new-vstack cstack)))
            (if-icmpne-goto? instr)
            (let [v1 (first vstack)
                  v2 (second vstack)
                  new-vstack (rest (rest vstack))
                  new-code (jump-table (instr-arg1 instr))]
              (if (= v1 v2)
                (recur (rest code) jump-table prim-table genv lenv new-vstack cstack)
                (recur new-code jump-table prim-table genv lenv new-vstack cstack)))
            (if-icmplt-goto? instr)
            (let [v1 (first vstack)
                  v2 (second vstack)
                  new-vstack (rest (rest vstack))
                  new-code (jump-table (instr-arg1 instr))]
              (if (< v1 v2)
                (recur new-code jump-table prim-table genv lenv new-vstack cstack)
                (recur (rest code) jump-table prim-table genv lenv new-vstack cstack)))
            (if-icmple-goto? instr)
            (let [v1 (first vstack)
                  v2 (second vstack)
                  new-vstack (rest (rest vstack))
                  new-code (jump-table (instr-arg1 instr))]
              (if (<= v1 v2)
                (recur new-code jump-table prim-table genv lenv new-vstack cstack)
                (recur (rest code) jump-table prim-table genv lenv new-vstack cstack)))
            (if-icmpgt-goto? instr)
            (let [v1 (first vstack)
                  v2 (second vstack)
                  new-vstack (rest (rest vstack))
                  new-code (jump-table (instr-arg1 instr))]
              (if (> v1 v2)
                (recur new-code jump-table prim-table genv lenv new-vstack cstack)
                (recur (rest code) jump-table prim-table genv lenv new-vstack cstack)))
            (if-icmpge-goto? instr)
            (let [v1 (first vstack)
                  v2 (second vstack)
                  new-vstack (rest (rest vstack))
                  new-code (jump-table (instr-arg1 instr))]
              (if (>= v1 v2)
                (recur new-code jump-table prim-table genv lenv new-vstack cstack)
                (recur (rest code) jump-table prim-table genv lenv new-vstack cstack)))
            (create-tuple? instr)
            (let [vs (take (instr-arg1 instr) vstack)
                  new-vstack (drop (instr-arg1 instr) vstack)
                  t (new-tuple vs)]
              (recur (rest code) jump-table prim-table genv lenv (conj new-vstack t) cstack))
            (tuple-name? instr)
            (let [v (first vstack)
                  ob (update-name v (instr-arg1 instr))]
              (recur (rest code) jump-table prim-table genv lenv (conj (rest vstack) ob) cstack))
            (halt? instr) (do (alto-print (first vstack)) (println))
            (error-instr? instr) (println (str "Alto Error: " (first vstack)))
            :else (throw (Exception. (str "In run-machine, unexpected instruction " (str instr))))))))

; jump table

(defn build-jump-table-list-helper [code list-table]
  (cond (empty? code) list-table
        (symbol? (first code))
        (conj (build-jump-table-list-helper (rest code) list-table)
              (rest code)
              (first code))
        :else (build-jump-table-list-helper (rest code) list-table)))

(defn build-jump-table-list [label-code-pairs]
  (if (empty? label-code-pairs)
    '()
    (let [pair  (first label-code-pairs)
          label (first pair)
          code  (second pair)]
      (conj (build-jump-table-list-helper code (build-jump-table-list (rest label-code-pairs)))
            code
            label))))

(defn build-jump-table [code label-code-pairs]
  (let [list-table       (build-jump-table-list label-code-pairs)
        jump-table-list (build-jump-table-list-helper code list-table)]
    ;(println jump-table-list)
    (apply hash-map jump-table-list)))

; primitive functionality

(defn make-prim-behavior [n f]
  (fn [vstack]
    (let [top (take n vstack)
          new-vstack (conj (drop n vstack) (apply f top))]
      new-vstack)))

(def prim-table
  {'*Cons* (make-prim-behavior 2 alto-cons) ,
   '*==d* (make-prim-behavior 2 =) ,
   '*!=d* (make-prim-behavior 2 not=) ,
   '*<=d* (make-prim-behavior 2 <=) ,
   '*<d* (make-prim-behavior 2 <) ,
   '*>=d* (make-prim-behavior 2 >=) ,
   '*>d* (make-prim-behavior 2 >) ,
   '*+i* (make-prim-behavior 2 +) ,
   '*-i* (make-prim-behavior 2 -) ,
   '**i* (make-prim-behavior 2 *) ,
   '*divi* (make-prim-behavior 2 quot) ,
   '*negi* (make-prim-behavior 1 -) ,
   '*+d* (make-prim-behavior 2 +) ,
   '*-d* (make-prim-behavior 2 -) ,
   '**d* (make-prim-behavior 2 *) ,
   '*divd* (make-prim-behavior 2 /) ,
   '*negd* (make-prim-behavior 1 -) ,
   '*gen-unit* (make-prim-behavior 0 (fn [] alto-unit)) ,
   '*gen-empty-list* (make-prim-behavior 0 (fn [] alto-empty-list)) ,
   '*getTuple* (make-prim-behavior 2 get-tuple) ,
   '*isEqual* (make-prim-behavior 2 =) ,
   '*isUnit* (make-prim-behavior 1 (fn [a] (= a alto-unit))) ,
   '*isEmptyList* (make-prim-behavior 1 (fn [a] (= a alto-empty-list))) ,
   '*isTupleLike* (make-prim-behavior 1 is-tuple-like) ,
   '*getTupleName* (make-prim-behavior 1 get-tuple-name)})

; start machine

(defn load-and-go-helper [global-names init-code label-code-pairs]
  (let [jump-table  (build-jump-table init-code label-code-pairs)
        genv-table  (build-genv-table global-names)
        main-code   '((prim *gen-unit*) (invoke main) (halt))]
    (run-machine init-code jump-table prim-table genv-table empty-lenv '() '())
    (run-machine main-code jump-table prim-table genv-table empty-lenv '() '())))

(defn load-and-go [triple]
  (let [global-names     (first triple)
        init-code        (second triple)
        label-code-pairs (first (rest (rest triple)))]
    (load-and-go-helper global-names init-code label-code-pairs)))
