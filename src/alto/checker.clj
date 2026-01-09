;; Author: Eloise Christian (bpc6565)

(ns alto.checker
  (:require
   [alto.helperFunctions :refer :all]
   [alto.treeStruct :refer :all]
   [alto.unification :refer [unify-type-4 failure extend-history theta-identity]]
   [clojure.set :as set]))

;; universalize functions

(defn free-variables-from-type [t] ; return a set of type variables
  (cond (base-type? t) #{}
        (variable? t) (set (list t))
        (tuple-type? t) (reduce set/union #{} (map free-variables-from-type (arg1 t)))
        (arrow-type? t) (set/union (free-variables-from-type (arg1 t))
                                   (free-variables-from-type (arg2 t)))
        (named-type? t) (recur (arg2 t))
        :else (throw (Exception. (str "In free-variables-from-type, unexpected type: " t)))))

(defn universalize-type [t]
  (let [ids (free-variables-from-type t)]
    (make-forall-type (into '() ids) t)))

;; generate constructor types

(defn types-from-data
  [data-decls]
  (mapcat
   (fn [[id type-vars ctors]]
     (let [named-type (make-named-type id (make-type-parens type-vars))
           ctor-type-vars (transduce (map (comp free-variables-from-type arg2))
                                     set/union
                                     ctors)]
       (if-not (set/subset? ctor-type-vars (set type-vars))
         (throw (Exception. (str "In types-from-data, undeclared data constructor type variables: "
                                 (set/difference ctor-type-vars (set type-vars)))))
         (map (fn [ctor]
                (list (arg1 ctor) (universalize-type (make-arrow-type (arg2 ctor) named-type))))
              ctors))))
   data-decls))

;; built-in/primitive type environment

(def init-con-env
  '((*Cons* (forall (a) (ArrowType (TupleType (a (NamedType *List* a))) (NamedType *List* a))))))

(def init-type-env
  '((*==i* (forall () (ArrowType (TupleType ((IntType) (IntType))) (BoolType))))
    (*!=i* (forall () (ArrowType (TupleType ((IntType) (IntType))) (BoolType))))
    (*<=i* (forall () (ArrowType (TupleType ((IntType) (IntType))) (BoolType))))
    (*<i* (forall () (ArrowType (TupleType ((IntType) (IntType))) (BoolType))))
    (*>=i* (forall () (ArrowType (TupleType ((IntType) (IntType))) (BoolType))))
    (*>i* (forall () (ArrowType (TupleType ((IntType) (IntType))) (BoolType))))
    (*==d* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (BoolType))))
    (*!=d* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (BoolType))))
    (*<=d* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (BoolType))))
    (*<d* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (BoolType))))
    (*>=d* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (BoolType))))
    (*>d* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (BoolType))))
    (*+i* (forall () (ArrowType (TupleType ((IntType) (IntType))) (IntType))))
    (*-i* (forall () (ArrowType (TupleType ((IntType) (IntType))) (IntType))))
    (**i* (forall () (ArrowType (TupleType ((IntType) (IntType))) (IntType))))
    (*divi* (forall () (ArrowType (TupleType ((IntType) (IntType))) (IntType))))
    (*negi* (forall () (ArrowType (IntType) (IntType))))
    (*+d* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (DoubleType))))
    (*-d* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (DoubleType))))
    (**d* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (DoubleType))))
    (*divd* (forall () (ArrowType (TupleType ((DoubleType) (DoubleType))) (DoubleType))))
    (*negd* (forall () (ArrowType (DoubleType) (DoubleType))))))

(def empty-dec-env '())

;; transformation functions

(defn gen-formal [] (gensym "x*"))

(defn gen-formals [n]
  (if (= n 0)
    '()
    (cons (gen-formal) (gen-formals (- n 1)))))

;; process defn and transform to regular function definition

(defn process-funs
  [fdefs]
  (sequence
   (comp
    (partition-by arg1)
    (map (fn [fdefs]
           (if-not (apply = (map (comp count arg2) fdefs))
             (throw (Exception. "function definition parameter count mismatch"))
             (let [id (-> fdefs first arg1)
                   formals (gen-formals (-> fdefs first arg2 count))
                   body (make-case
                         (make-from-parens formals)
                         (map (fn [fdef] (list (make-pat-from-parens (arg2 fdef)) (arg3 fdef))) fdefs))]
               (list id (reduce #(make-lambda1 %2 %1) body (reverse formals))))))))
   fdefs))

;; reduce forms --- eliminate if, let, lambda, and, or

(declare reduce-forms)

(defn reduce-let
  [bindings body]
  (if (empty? bindings)
    (reduce-forms body)
    (let [[[p e] & bindings] bindings]
      (make-case (reduce-forms e)
                 (list (list p (reduce-let bindings body)))))))

(defn reduce-forms
  [exp]
  (cond
    (constant? exp) exp
    (variable? exp) exp
    (tuple? exp) (make-tuple (map reduce-forms (arg1 exp)))
    (or? exp) (recur (make-if (arg1 exp) true (arg2 exp)))
    (and? exp) (recur (make-if (arg1 exp) (arg2 exp) false))
    (if? exp) (make-case
               (reduce-forms (arg1 exp))
               (list (list true (reduce-forms (arg2 exp)))
                     (list false (reduce-forms (arg3 exp)))))
    (case? exp) (make-case
                 (reduce-forms (arg1 exp))
                 (map
                  (fn [[p e]] (list p (reduce-forms e)))
                  (arg2 exp)))
    (let? exp) (reduce-let (arg1 exp) (arg2 exp))
    (lambda? exp) (let [x (gen-formal)]
                    (make-lambda1
                     x
                     (make-case
                      x
                      (map
                       (fn [[p e]] (list p (reduce-forms e)))
                       (arg1 exp)))))
    (lambda1? exp) (make-lambda1 (arg1 exp) (reduce-forms (arg2 exp)))
    (error? exp) (make-error (reduce-forms (arg1 exp)))
    (call? exp) (make-call (reduce-forms (arg1 exp))
                           (reduce-forms (arg2 exp)))
    :else (throw (Exception. (str "In reduce-forms unexpected expression: " exp)))))

;; rename local variables

(def empty-rename-env '())

(defn extend-rename-env [env x y] (conj env (list x y)))

(defn extend-rename-env* [env xs ys] ; assumes xs and ys are same length
  (if (empty? xs)
    env
    (recur (extend-rename-env env (first xs) (first ys)) (rest xs) (rest ys))))

(defn gen-rename [var-name] (gensym (str (str var-name) "*")))

(defn free-variables-from-pat [p] ; returns list NOT set representation
  (cond (constant-pat? p) '()
        (variable? p) (list p)
        (tuple-pat? p) (reduce concat '() (map free-variables-from-pat (arg1 p)))
        (call-pat? p) (free-variables-from-pat (arg2 p))
        :else (throw (Exception. (str "In free-variabales-from-pat, unexpected pattern: " p)))))

(def no-repeats? (some-fn empty? (partial apply distinct?)))

(defn rename-pat-locals
  [env pat]
  (cond
    (constant-pat? pat) pat
    (variable? pat) (rename-lookup pat env)
    (tuple-pat? pat) (make-tuple-pat (map (partial rename-pat-locals env) (arg1 pat)))
    (call-pat? pat) (make-call-pat (arg1 pat) (rename-pat-locals env (arg2 pat)))
    :else (throw (Exception. (str "In rename-pat-locals, unexpected pattern: " pat)))))

(defn rename-locals
  ([exp]
   (rename-locals empty-rename-env exp))
  ([env exp]
   (cond
     (constant? exp) exp
     (variable? exp) (rename-lookup exp env)
     (tuple? exp) (make-tuple (map (partial rename-locals env) (arg1 exp)))
     (case? exp) (make-case
                  (rename-locals env (arg1 exp))
                  (map
                   (fn [[p e]]
                     (let [vars (distinct (free-variables-from-pat p))
                           env (extend-rename-env* env vars (map gen-rename vars))]
                       (list (rename-pat-locals env p)
                             (rename-locals env e))))
                   (arg2 exp)))
     (lambda1? exp) (let [v (gen-rename (arg1 exp))
                          env (extend-rename-env env (arg1 exp) v)]
                      (make-lambda1 v (rename-locals env (arg2 exp))))
     (error? exp) (make-error (rename-locals env (arg1 exp)))
     (call? exp) (make-call (rename-locals env (arg1 exp))
                            (rename-locals env (arg2 exp)))
     :else (throw (Exception. (str "In rename-locals, unexpected expression: " exp))))))

(defn simplify-exp [exp] (rename-locals (reduce-forms exp)))

;; transform declaration tree to simplified five tuple

(defn split-decl
  [decls]
  (let [l1 (sequence (comp (filter data-decls?)
                           (map rest))
                     (arg1 decls))
        l2 (append init-con-env (types-from-data l1))
        l3 init-type-env
        l4 (sequence (comp (filter type-decl?)
                           (map rest)
                           (map (fn [[id t]] (list id (universalize-type t)))))
                     (arg1 decls))
        l5 (map (fn [[id e]] (list id (simplify-exp e)))
                (append (sequence (comp (filter def?)
                                        (map rest))
                                  (arg1 decls))
                        (process-funs (filter fun-def? (arg1 decls)))))]
    (list l1 l2 l3 l4 l5)))

;;; type checker

(defn gen-type-var [] (gensym "?t"))

(defn gen-type-vars [n]
  (if (zero? n)
    ()
    (cons (gen-type-var) (gen-type-vars (dec n)))))

; gamma functions

(defn extend-gamma [gamma x t] (conj gamma (list x t)))

(defn copy-type [vTable t]
  (cond (base-type? t) t
        (variable? t) (vTable t)
        (tuple-type? t) (make-tuple-type (for [t1 (arg1 t)] (copy-type vTable t1)))
        (arrow-type? t) (make-arrow-type (copy-type vTable (arg1 t)) (copy-type vTable (arg2 t)))
        (named-type? t) (make-named-type (arg1 t) (copy-type vTable (arg2 t)))
        :else (throw (Exception. (str "In copy-type, unexpected type: " t)))))

(defn bindings-from-vars [vars] ; returns a map from old var to fresh
  (loop [vars vars bindings {}]
    (if (empty? vars)
      bindings
      (recur (rest vars) (assoc bindings (first vars) (gen-type-var))))))

(defn gen-fresh-type2 [vars t]
  (if (empty? vars)
    t
    (copy-type (bindings-from-vars vars) t)))

(defn gen-fresh-type [t]
  (if (forall-type? t) (gen-fresh-type2 (arg1 t) (arg2 t)) t))

(defn apply-gamma [gamma x]
  (let [t (lookup-gamma gamma x)]
    (gen-fresh-type t)))

(defn apply-gamma-all [gamma-con gamma-prim gamma-dec x]
  (let [t (lookup-gamma-all gamma-con gamma-prim gamma-dec x)]
    (gen-fresh-type t)))

;; judge-type

(declare judge-type)

(defn make-judge-type [fixed-type]
  (fn [type theta history]
    (unify-type-4 type fixed-type theta (extend-history history type fixed-type))))

(def judge-type-boolean (make-judge-type (make-boolean-type)))

(def judge-type-integer (make-judge-type (make-integer-type)))

(def judge-type-double (make-judge-type (make-double-type)))

(def judge-type-string (make-judge-type (make-string-type)))

(def judge-type-unit (make-judge-type (make-unit-type)))

(defn judge-type-empty-list
  [type theta history]
  (let [list-t (make-list-type (gen-type-var))]
    (unify-type-4 type list-t theta (extend-history history type list-t))))

(defn judge-type-var
  [gamma-con gamma-prim gamma-dec exp type theta history]
  (let [var-t (apply-gamma-all gamma-con gamma-prim gamma-dec exp)]
    (unify-type-4 type var-t theta (extend-history history type var-t))))

(defn judge-type-tuple
  [gamma-con gamma-prim gamma-dec exp type theta history]
  (let [subexps (arg1 exp)
        subtypes (gen-type-vars (count subexps))
        theta (reduce
               (fn [theta [subexp subtype]]
                 (judge-type gamma-con gamma-prim gamma-dec subexp subtype theta history))
               theta
               (map vector subexps subtypes))
        tup-t (make-tuple-type subtypes)]
    (unify-type-4 type tup-t theta (extend-history history type tup-t))))

(declare judge-pat-type)

(defn judge-type-case [gamma-con gamma-prim gamma-dec exp type theta history]
  (let [match-exp (arg1 exp)
        ps+es     (arg2 exp)
        m-type    (gen-type-var)
        theta2    (judge-type gamma-con gamma-prim gamma-dec match-exp m-type theta history)]
    (loop [ps+es ps+es theta theta2]
      (if (empty? ps+es)
        theta
        (let [p+e (first ps+es)
              p   (first p+e)
              e   (second p+e)
              [theta3 gamma-dec2] (judge-pat-type gamma-con gamma-dec p m-type theta history)
              theta4 (judge-type gamma-con gamma-prim gamma-dec2 e type theta3 history)]
          (recur (rest ps+es) theta4))))))

(defn judge-type-lambda1
  [gamma-con gamma-prim gamma-dec exp type theta history]
  (let [in (arg1 exp)
        in-t (gen-type-var)
        gamma-dec' (extend-gamma gamma-dec in in-t)
        out (arg2 exp)
        out-t (gen-type-var)
        theta (judge-type gamma-con gamma-prim gamma-dec' out out-t theta history)
        fn-t (make-arrow-type in-t out-t)]
    (unify-type-4 type fn-t theta (extend-history history type fn-t))))

(defn judge-type-error
  [gamma-con gamma-prim gamma-dec exp type theta history]
  (let [s-exp (arg1 exp)
        s-type (make-string-type)]
    (judge-type gamma-con gamma-prim gamma-dec s-exp s-type theta history)))

(defn judge-type-call
  [gamma-con gamma-prim gamma-dec exp type theta history]
  (let [in (arg2 exp)
        in-t (gen-type-var)
        theta (judge-type gamma-con gamma-prim gamma-dec in in-t theta history)
        fn (arg1 exp)
        fn-t (make-arrow-type in-t type)]
    (judge-type gamma-con gamma-prim gamma-dec fn fn-t theta history)))

(defn judge-type [gamma-con gamma-prim gamma-dec exp type theta history]
  (cond (boolean? exp)    (judge-type-boolean type theta history)
        (integer? exp)    (judge-type-integer type theta history)
        (double? exp)     (judge-type-double type theta history)
        (string? exp)     (judge-type-string type theta history)
        (unit? exp)       (judge-type-unit type theta history)
        (empty-list? exp) (judge-type-empty-list type theta history)
        (variable? exp)   (judge-type-var gamma-con gamma-prim gamma-dec exp type theta history)
        (tuple? exp)      (judge-type-tuple gamma-con gamma-prim gamma-dec exp type theta history)
        (case? exp)       (judge-type-case gamma-con gamma-prim gamma-dec exp type theta history)
        (lambda1? exp)    (judge-type-lambda1 gamma-con gamma-prim gamma-dec exp type theta history)
        (error? exp)      (judge-type-error gamma-con gamma-prim gamma-dec exp type theta history)
        (call? exp)       (judge-type-call gamma-con gamma-prim gamma-dec exp type theta history)
        :else (throw (Exception. (str "In judge-type, unexpected form: " exp)))))

; judge-pat-type

(declare judge-pat-type-helper)

(defn judge-pat-type-var
  [gamma-dec pat type theta history]
  (let [var-t (apply-gamma gamma-dec pat)]
    (unify-type-4 type var-t theta (extend-history history type var-t))))

(defn judge-pat-type-tuple
  [gamma-con gamma-dec pat type theta history]
  (let [subpats (arg1 pat)
        subtypes (repeatedly (count subpats) gen-type-var)
        theta (reduce
               (fn [theta [subpat subtype]]
                 (judge-pat-type gamma-con gamma-dec subpat subtype theta history))
               theta
               (map vector subpats subtypes))
        tup-t (make-tuple-type subtypes)]
    (unify-type-4 type tup-t theta (extend-history history type tup-t))))

(defn judge-pat-type-call
  [gamma-con gamma-dec pat type theta history]
  (let [in (arg2 pat)
        in-t (gen-type-var)
        theta (judge-pat-type gamma-con gamma-dec in in-t theta history)
        fn (arg1 pat)
        fn-t (make-arrow-type in-t type)
        fn-t' (apply-gamma gamma-con fn)]
    (unify-type-4 fn-t' fn-t theta (extend-history history fn-t' fn-t))))

(defn judge-pat-type-helper
  [gamma-con gamma-dec pat type theta history]
  (cond (boolean? pat) (judge-type-boolean type theta history)
        (integer? pat) (judge-type-integer type theta history)
        (double? pat) (judge-type-double type theta history)
        (string? pat) (judge-type-string type theta history)
        (unit? pat) (judge-type-unit type theta history)
        (empty-list? pat) (judge-type-empty-list type theta history)
        (variable? pat) (judge-pat-type-var gamma-dec pat type theta history)
        (tuple-pat? pat) (judge-pat-type-tuple gamma-con gamma-dec pat type theta history)
        (call-pat? pat) (judge-pat-type-call gamma-con gamma-dec pat type theta history)
        :else (throw (Exception. (str "In judge-pat-type, unexpected form: " pat)))))

(defn judge-pat-type [gamma-con gamma-dec pat type theta history]
  (let [vars (free-variables-from-pat pat)]
    (if (no-repeats? vars)
      (loop [vars vars gamma-dec2 gamma-dec]
        (if (empty? vars)
          (let [theta2 (judge-pat-type-helper gamma-con gamma-dec2 pat type theta history)]
            [theta2 gamma-dec2])
          (recur (rest vars) (extend-gamma gamma-dec2 (first vars) (gen-type-var)))))
      (failure history "Non-linear pattern!"))))

; interface to program representation

(defn check-expression [gamma-con gamma-prim gamma-dec exp type]
  (let [simple-type (if (forall-type? type) (arg2 type) type)
        history '()
        theta (judge-type gamma-con gamma-prim gamma-dec exp simple-type theta-identity history)]
    theta))

(defn check-program-5tuple [lst]
  (let [gamma-con  (second lst)
        gamma-prim (third lst)
        gamma-dec  (fourth lst)
        code-defs  (fifth lst)
        type-names (for [p gamma-dec] (first p))
        code-names (for [p code-defs] (first p))]
    (or (and (no-repeats? type-names)
             (no-repeats? code-names)
             (= (count type-names) (count code-names)))
        (throw (Exception. (str "Incompatible number of type declarations and variable definitions."))))
    (if-not (member? 'main code-names)
      (throw (Exception. "No main function"))
      (let [main-t (make-arrow-type (make-unit-type) (gen-type-var))]
        (judge-type gamma-con gamma-prim gamma-dec 'main main-t theta-identity '())))
    (loop [code-defs code-defs]
      (if (empty? code-defs)
        'type-table
        (let [id+e (first code-defs)
              id   (first id+e)
              exp  (second id+e)
              type (lookup-gamma gamma-dec id)
              theta (check-expression gamma-con gamma-prim gamma-dec exp type)]
          (recur (rest code-defs)))))))
