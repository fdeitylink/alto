(ns alto.unification
  (:require [alto.helperFunctions :refer [lookup-logic-var]]
            [alto.treeStruct :refer :all]))

;;; unparse types

(defn add-parens [s] (str "(" s ")"))

(declare show-arrow-right-context)
(declare show-simple-type)
(declare logic-variable?)

(defn show-arrow-left-context [t]
  (cond (arrow-type? t)
        (add-parens (str (show-arrow-left-context (arg1 t))
                         " -> "
                         (show-arrow-right-context (arg2 t))))
        :else (show-simple-type t)))

(defn show-arrow-right-context [t]
  (cond (arrow-type? t)
        (str (show-arrow-left-context (arg1 t))
             " -> "
             (show-arrow-right-context (arg2 t)))
        :else (show-simple-type t)))

(defn unparse-type [t] (show-arrow-right-context t))

(defn show-tuple-arg [ts]
  (cond (empty? ts) (throw (Exception. "Empty list of types."))
        (empty? (rest ts)) (unparse-type (first ts))
        :else (str (unparse-type (first ts)) ", " (show-tuple-arg (rest ts)))))

(defn show-simple-type [t]
  (cond (boolean-type? t) "Boolean"
        (integer-type? t) "Integer"
        (double-type? t) "Double"
        (string-type? t) "String"
        (unit-type? t) "()"
        (logic-variable? t) (str (apply str (rest (str t))) "'")
        (variable? t) (str t)
        (tuple-type? t) (str "(" (show-tuple-arg (arg1 t)) ")")
        (named-type? t)
        (cond (= (arg1 t) '*List*)
              (str "[" (unparse-type (arg2 t)) "]")
              (unit-type? (arg2 t)) (str (arg1 t) (unparse-type (arg2 t)))
              (tuple-type? (arg2 t)) (str (arg1 t) (unparse-type (arg2 t)))
              :else (str (arg1 t) (add-parens (unparse-type (arg2 t)))))
        :else (throw (Exception. (str "Unexpected type expression: " t)))))

;;; history

(defn extend-history [hList t1 t2]
  (conj hList (str (unparse-type t1) " =?= " (unparse-type t2))))

(defn display-history [hList]
  (println "Attempted type check:")
  (loop [L hList]
    (if (empty? L)
      nil
      (do (println (str (first L)))
          (recur (rest L))))))

;;; failure

(defn failure [history message]
  (display-history history)
  (throw (Exception. message)))

;;; logic variables

(defn logic-variable? [a]
  (and (symbol? a)
       (= (first (str a)) \?)))

;;; substitution code

(def theta-identity '())

(defn apply-unifier [theta x]
  (let [term (lookup-logic-var x theta)]
    (cond (= term nil) x
          (logic-variable? term) (recur theta term)
          :else term)))

(defn occurs-in? [x term theta] ; x is canonical
  (cond (seq? term) (some (fn [t] (occurs-in? x t theta)) term)
        (logic-variable? term)
        (let [y (apply-unifier theta term)] (= x y))
        :else false))

(defn extend-unifier [theta x term history]
  (if (occurs-in? x term theta) ; do occurs check
    (failure history (str "Circular equation " (unparse-type x) (unparse-type term)))
    (conj theta (list x term))))

;;; unification

(declare unify-type-4)

(defn unify-var [x term theta history]
  (let [xt (apply-unifier theta x)]
    (if (logic-variable? xt)
      (if (logic-variable? term)
        (let [y (apply-unifier theta term)]
          (if (= xt y)
            theta
            (extend-unifier theta xt y history)))
        (extend-unifier theta xt term history))
      (unify-type-4 xt term theta (extend-history history xt term)))))

(defn unify-list [L1 L2 theta history]
  (cond (and (empty? L1) (empty? L2)) theta
        (empty? L1) (failure history "Type check failed!") ; fail
        (empty? L2) (failure history "Type check failed!") ; fail
        :else (let [term1 (first L1)
                    term2 (first L2)
                    rest1 (rest L1)
                    rest2 (rest L2)
                    new-history (extend-history history term1 term2)
                    theta2 (unify-type-4 term1 term2 theta new-history)]
                (recur rest1 rest2 theta2 new-history))))

(defn unify-type-4 [term1 term2 theta history]
  (cond (logic-variable? term1) (unify-var term1 term2 theta history)
        (logic-variable? term2) (unify-var term2 term1 theta history)
        (and (base-type? term1) (base-type? term2))
        (if (= term1 term2)
          theta
          (failure history "Type check failed!")) ; fail
        (and (variable? term1) (variable? term2))
        (if (= term1 term2)
          theta
          (failure history "Type check failed!")) ; fail
        (and (tuple-type? term1) (tuple-type? term2))
        (unify-list (arg1 term1) (arg1 term2) theta history)
        (and (arrow-type? term1) (arrow-type? term2))
        (let [dterm1 (arg1 term1)
              dterm2 (arg1 term2)
              cterm1 (arg2 term1)
              cterm2 (arg2 term2)
              theta2 (unify-type-4 dterm1 dterm2 theta (extend-history history dterm1 dterm2))]
          (unify-type-4 cterm1 cterm2 theta2 (extend-history history cterm1 cterm2)))
        (and (named-type? term1) (named-type? term2))
        (let [id1 (arg1 term1)
              id2 (arg1 term2)
              t1  (arg2 term1)
              t2  (arg2 term2)]
          (if (= id1 id2)
            (unify-type-4 t1 t2 theta (extend-history history t1 t2))
            (failure history "Type check failed!"))) ; fail
        :else (failure history "Type check failed!"))) ; fail

(defn unify-type-3 [term1 term2 theta]
  (unify-type-4 term1 term2 theta (extend-history '() term1 term2)))

(defn unify-type-2 [term1 term2]
  (unify-type-3 term1 term2 theta-identity))
