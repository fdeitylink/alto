(ns assign4.treeStruct)

; constructors

(defn make-decls [decls] (list 'decls decls))

(defn make-data-decl [id fmls cs] (list 'decl-data id fmls cs))

(defn make-data-construct [id t] (list 'constructor id t))

(defn make-type-decl [id t] (list 'decl-type id t))

(defn make-boolean-type [] (list 'BoolType))

(defn make-integer-type [] (list 'IntType))

(defn make-double-type [] (list 'DoubleType))

(defn make-string-type [] (list 'StringType))

(defn make-named-type [id t] (list 'NamedType id t))

(defn make-list-type [t] (make-named-type '*List* t))

(defn make-arrow-type [t1 t2] (list 'ArrowType t1 t2))

(defn make-forall-type [ids t] (list 'forall ids t)) ; new 3

(defn make-def [id e] (list 'def id e))

(defn separate-params [params+e a k]
   (if (empty? (rest params+e))
       (k (reverse a) (first params+e))
       (recur (rest params+e) (conj a (first params+e)) k)))

(defn make-fun-def [id params cparams+e]
  (separate-params (conj cparams+e params) '() (fn [params e] (list 'defun id params e))))

(defn make-call [rator rands] (list 'call rator rands))

(defn make-call-pat [struct rands] (list 'call-pat struct rands))



(defn make-unit-type [] (list 'UnitType))

(defn make-tuple-type [lst] (list 'TupleType lst))

(defn make-type-parens [lst]
   (cond (empty? lst) (make-unit-type)
         (empty? (rest lst)) (first lst)
         :else (make-tuple-type lst)))

(defn make-unit [] (list 'Unit))

(defn make-tuple [lst] (list 'Tuple lst))

(defn make-from-parens [lst]
   (cond (empty? lst) (make-unit)
         (empty? (rest lst)) (first lst)
         :else (make-tuple lst)))

(defn make-empty-list [] (list 'EmptyList))

(defn make-cons [e1 e2] (make-call '*Cons* (make-from-parens (list e1 e2))))

(defn make-from-brackets [lst]
   (if (empty? lst) 
       (make-empty-list)
       (make-cons (first lst) 
                  (make-from-brackets (rest lst)))))


(defn make-unit-pat [] (make-unit))

(defn make-tuple-pat [lst] (list 'TuplePat lst))

(defn make-pat-from-parens [lst]
   (cond (empty? lst) (make-unit-pat)
         (empty? (rest lst)) (first lst)
         :else (make-tuple-pat lst)))

(defn make-cons-pat [p1 p2] (make-call-pat '*Cons* (make-pat-from-parens (list p1 p2))))

(defn make-empty-list-pat [] (make-empty-list))

(defn make-pat-from-brackets [lst]
   (if (empty? lst) 
       (make-empty-list-pat)
       (make-cons-pat (first lst) 
                      (make-pat-from-brackets (rest lst)))))




(defn make-or [e1 e2] (list 'or e1 e2))

(defn make-and [e1 e2] (list 'and e1 e2))

(defn make-if [e1 e2 e3] (list 'if e1 e2 e3))

(defn make-case [e mbs] (list 'case e mbs))

(defn make-let [ds e] (list 'let ds e))

(defn make-lambda [mbs] (list 'lambda mbs))

(defn make-lambda1 [id e] (list 'lambda1 id e)) ; new 3

(defn make-let1 [id e ebody] (list 'let1 id e ebody)) ; new 4

(defn make-let-thunk [id e ebody] (list 'let-thunk id e ebody)) ; new 4

(defn make-tail-call-thunk [id] (list 'tail-call-thunk id)) ; new 4

(defn make-global-call [id e] (list 'global-call id e)) ; new 4

(defn make-closure [f-name free] (list 'closure f-name free)) ; new 4

(defn make-error [e] (list 'error e))



(defn make-equali [e1 e2] (make-call '*==i* (make-from-parens (list e1 e2))))

(defn make-notEquali [e1 e2] (make-call '*!=i* (make-from-parens (list e1 e2))))

(defn make-lessEquali [e1 e2] (make-call '*<=i* (make-from-parens (list e1 e2))))

(defn make-lessi [e1 e2] (make-call '*<i* (make-from-parens (list e1 e2))))

(defn make-grEquali [e1 e2] (make-call '*>=i* (make-from-parens (list e1 e2))))

(defn make-greati [e1 e2] (make-call '*>i* (make-from-parens (list e1 e2))))

(defn make-equald [e1 e2] (make-call '*==d* (make-from-parens (list e1 e2))))

(defn make-notEquald [e1 e2] (make-call '*!=d* (make-from-parens (list e1 e2))))

(defn make-lessEquald [e1 e2] (make-call '*<=d* (make-from-parens (list e1 e2))))

(defn make-lessd [e1 e2] (make-call '*<d* (make-from-parens (list e1 e2))))

(defn make-grEquald [e1 e2] (make-call '*>=d* (make-from-parens (list e1 e2))))

(defn make-greatd [e1 e2] (make-call '*>d* (make-from-parens (list e1 e2))))

(defn make-sumi [e1 e2] (make-call '*+i* (make-from-parens (list e1 e2))))

(defn make-diffi [e1 e2] (make-call '*-i* (make-from-parens (list e1 e2))))

(defn make-prodi [e1 e2] (make-call '**i* (make-from-parens (list e1 e2))))

(defn make-quoi [e1 e2] (make-call '*divi* (make-from-parens (list e1 e2))))

(defn make-negi [e] (make-call '*negi* e))

(defn make-sumd [e1 e2] (make-call '*+d* (make-from-parens (list e1 e2))))

(defn make-diffd [e1 e2] (make-call '*-d* (make-from-parens (list e1 e2))))

(defn make-prodd [e1 e2] (make-call '**d* (make-from-parens (list e1 e2))))

(defn make-quod [e1 e2] (make-call '*divd* (make-from-parens (list e1 e2))))

(defn make-negd [e] (make-call '*negd* e))



; selectors

(defn arg1 [a] (nth a 1))

(defn arg2 [a] (nth a 2))

(defn arg3 [a] (nth a 3))

(defn arg4 [a] (nth a 4))

; predicates

(def variable? symbol?)

(defn boolean? [a] (or (= a true) (= a false)))

; use integer? from clojure.core

(defn double? [a] (and (number? a) (not (integer? a))))

; use string?

(defn unit? [a] (and (seq? a) (not (empty? a)) (= (first a) 'Unit)))

(defn empty-list? [a] (and (seq? a) (not (empty? a)) (= (first a) 'EmptyList)))

(defn constant? [a]
  (or (boolean? a)
      (integer? a)
      (double? a)
      (string? a)
      (unit? a)
      (empty-list? a)))

(defn tuple? [a] (and (seq? a) (not (empty? a)) (= (first a) 'Tuple)))



(defn decls? [a] (and (seq? a) (not (empty? a)) (= (first a) 'decls)))

(defn data-decls? [a] (and (seq? a) (not (empty? a)) (= (first a) 'decl-data)))

(defn data-construct? [a] (and (seq? a) (not (empty? a)) (= (first a) 'constructor)))

(defn type-decl? [a] (and (seq? a) (not (empty? a)) (= (first a) 'decl-type)))

(defn def? [a] (and (seq? a) (not (empty? a)) (= (first a) 'def)))

(defn fun-def? [a] (and (seq? a) (not (empty? a)) (= (first a) 'defun)))


(defn or? [a] (and (seq? a) (not (empty? a)) (= (first a) 'or)))

(defn and? [a] (and (seq? a) (not (empty? a)) (= (first a) 'and)))

(defn if? [a] (and (seq? a) (not (empty? a)) (= (first a) 'if)))

(defn case? [a] (and (seq? a) (not (empty? a)) (= (first a) 'case)))

(defn let? [a] (and (seq? a) (not (empty? a)) (= (first a) 'let)))

(defn lambda? [a] (and (seq? a) (not (empty? a)) (= (first a) 'lambda)))

(defn lambda1? [a] (and (seq? a) (not (empty? a)) (= (first a) 'lambda1))) ; new 3

(defn let1? [a] (and (seq? a) (not (empty? a)) (= (first a) 'let1))) ; new 4

(defn let-thunk? [a] (and (seq? a) (not (empty? a)) (= (first a) 'let-thunk))) ; new 4

(defn tail-call-thunk? [a] (and (seq? a) (not (empty? a)) (= (first a) 'tail-call-thunk))) ; new 4

(defn global-call? [a] (and (seq? a) (not (empty? a)) (= (first a) 'global-call))) ; new 4

(defn closure? [a] (and (seq? a) (not (empty? a)) (= (first a) 'closure))) ; new 4

(defn error? [a] (and (seq? a) (not (empty? a)) (= (first a) 'error)))

(defn call? [a] (and (seq? a) (not (empty? a)) (= (first a) 'call)))



(defn boolean-type? [a] (and (seq? a) (not (empty? a)) (= (first a) 'BoolType)))

(defn integer-type? [a] (and (seq? a) (not (empty? a)) (= (first a) 'IntType)))

(defn double-type? [a] (and (seq? a) (not (empty? a)) (= (first a) 'DoubleType)))

(defn string-type? [a] (and (seq? a) (not (empty? a)) (= (first a) 'StringType)))

(defn unit-type? [a] (and (seq? a) (not (empty? a)) (= (first a) 'UnitType)))

(defn base-type? [a]
  (or (boolean-type? a)
      (integer-type? a)
      (double-type? a)
      (string-type? a)
      (unit-type? a)))

(defn tuple-type? [a] (and (seq? a) (not (empty? a)) (= (first a) 'TupleType)))

(defn arrow-type? [a] (and (seq? a) (not (empty? a)) (= (first a) 'ArrowType)))

(defn named-type? [a] (and (seq? a) (not (empty? a)) (= (first a) 'NamedType)))

(defn forall-type? [a] (and (seq? a) (not (empty? a)) (= (first a) 'forall)))


(def unit-pat? unit?)

(def empty-list-pat? empty-list?)

(defn constant-pat? [a]
  (or (boolean? a)
      (integer? a)
      (double? a)
      (string? a)
      (unit-pat? a)
      (empty-list-pat? a)))

(defn tuple-pat? [a] (and (seq? a) (not (empty? a)) (= (first a) 'TuplePat)))

(defn call-pat? [a] (and (seq? a) (not (empty? a)) (= (first a) 'call-pat)))

