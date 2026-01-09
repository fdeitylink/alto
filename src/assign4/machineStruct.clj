(ns assign4.machineStruct)

; machine oriented helper code

(defn emit [instr instructions] (conj instructions instr))

(def closure-var-num 0)

; constructors for machine instructions

(defn make-ldc [c] (list 'ldc c))

(defn make-load [id] (list 'load id))

(defn make-load-global [id] (list 'load-global id))

(defn make-extend [id] (list 'extend id))

(defn make-store [id] (list 'store id))

(defn make-prim [name] (list 'prim name))

(defn make-invoke [label] (list 'invoke label))

(defn make-invoke-closure [] (list 'invoke-closure))

(defn make-tail-invoke [label] (list 'tail-invoke label))

(defn make-tail-invoke-closure [] (list 'tail-invoke-closure))

(defn make-create-closure [label] (list 'create-closure label))

(defn make-return [] (list 'return))

(defn make-goto [label] (list 'goto label))

(defn make-if-not-goto [label] (list 'if-not-goto label))

(defn make-if-icmpeq-goto [label] (list 'if-icmpeq-goto label))

(defn make-if-icmpne-goto [label] (list 'if-icmpne-goto label))

(defn make-if-icmplt-goto [label] (list 'if-icmplt-goto label))

(defn make-if-icmple-goto [label] (list 'if-icmple-goto label))

(defn make-if-icmpgt-goto [label] (list 'if-icmpgt-goto label))

(defn make-if-icmpge-goto [label] (list 'if-icmpge-goto label))

(defn make-create-tuple [n] (list 'create-tuple n))

(defn make-tuple-name [name] (list 'tuple-name name))

(defn make-halt [] (list 'halt))

(defn make-error-instr [] (list 'error))

; predicates for machine instructions

(defn ldc? [a] (and (seq? a) (not (empty? a)) (= (first a) 'ldc)))

(defn load? [a] (and (seq? a) (not (empty? a)) (= (first a) 'load)))

(defn load-global? [a] (and (seq? a) (not (empty? a)) (= (first a) 'load-global)))

(defn extend? [a] (and (seq? a) (not (empty? a)) (= (first a) 'extend)))

(defn store? [a] (and (seq? a) (not (empty? a)) (= (first a) 'store)))

(defn prim? [a] (and (seq? a) (not (empty? a)) (= (first a) 'prim)))

(defn invoke? [a] (and (seq? a) (not (empty? a)) (= (first a) 'invoke)))

(defn invoke-closure? [a] (and (seq? a) (not (empty? a)) (= (first a) 'invoke-closure)))

(defn tail-invoke? [a] (and (seq? a) (not (empty? a)) (= (first a) 'tail-invoke)))

(defn tail-invoke-closure? [a] (and (seq? a) (not (empty? a)) (= (first a) 'tail-invoke-closure)))

(defn create-closure? [a] (and (seq? a) (not (empty? a)) (= (first a) 'create-closure)))

(defn return? [a] (and (seq? a) (not (empty? a)) (= (first a) 'return)))

(defn goto? [a] (and (seq? a) (not (empty? a)) (= (first a) 'goto)))

(defn if-not-goto? [a] (and (seq? a) (not (empty? a)) (= (first a) 'if-not-goto)))

(defn if-icmpeq-goto? [a] (and (seq? a) (not (empty? a)) (= (first a) 'if-icmpeq-goto)))

(defn if-icmpne-goto? [a] (and (seq? a) (not (empty? a)) (= (first a) 'if-icmpne-goto)))

(defn if-icmplt-goto? [a] (and (seq? a) (not (empty? a)) (= (first a) 'if-icmplt-goto)))

(defn if-icmple-goto? [a] (and (seq? a) (not (empty? a)) (= (first a) 'if-icmple-goto)))

(defn if-icmpgt-goto? [a] (and (seq? a) (not (empty? a)) (= (first a) 'if-icmpgt-goto)))

(defn if-icmpge-goto? [a] (and (seq? a) (not (empty? a)) (= (first a) 'if-icmpge-goto)))

(defn create-tuple? [a] (and (seq? a) (not (empty? a)) (= (first a) 'create-tuple)))

(defn tuple-name? [a] (and (seq? a) (not (empty? a)) (= (first a) 'tuple-name)))

(defn halt? [a] (and (seq? a) (not (empty? a)) (= (first a) 'halt)))

(defn error-instr? [a] (and (seq? a) (not (empty? a)) (= (first a) 'error)))

; selectors

(defn instr-arg1 [a] (nth a 1))

(defn instr-arg2 [a] (nth a 2))

