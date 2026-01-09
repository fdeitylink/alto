;; Author: Eloise Christian (bpc6565)

(ns assign4.genPar
  (:use [assign4.helperFunctions])
  (:use [assign4.lexerStruct :only (token-lexeme token-name token-value)])
  (:use [assign4.lexer :only (make-next)])
  (:use clojure.set))

; author: Arthur C. Nunes

; represent a gammar as follows.
; Terminals are quoted.
; A rule A -> V1 ... Vn is written (A (V1 ... Vn))
; A grammar is a list of rules.

; test grammars

(def test1
  '((S (E 'eof))
    (E (T E2))
    (E2 ('+ T E2))
    (E2 ('- T E2))
    (E2 ())
    (T (F T2))
    (T2 ('* F T2))
    (T2 ('/ F T2))
    (T2 ())
    (F ('n))
    (F ('id))
    (F ('- F))
    (F ('OP E 'CP))))

(def test2
  '((Z ('d))
    (Z (X Y Z))
    (Y ())
    (Y ('c))
    (X (Y Y))
    (X ('a))))

(def test3
  '((E (E '+ T))
    (E (E '- T))
    (E (T))
    (T (T '* F))
    (T (T '/ F))
    (T (F))
    (F ('n))
    (F ('id))
    (F ('- F))
    (F ('OP E 'CP))))

(def test4
  '((S (Z 'eof))
    (Z ('d))
    (Z (X Y Z))
    (Y ())
    (Y ('c))
    (X (Y Y))
    (X ('a))))


(def test45
  '((S (Z 'eof))
    (Z ('d))
    (Z (X Z))
    (Y ())
    (Y ('c))
    (X (Y 'b Y 'b))
    (X ('a))))


(def test5
  '((S (E 'EOF))
    (E (T E2))
    (E2 ('PLUS T E2))
    (E2 ('MINUS T E2))
    (E2 ())
    (T (F T2))
    (T2 ('STAR F T2))
    (T2 ('SLASH F T2))
    (T2 ())
    (F ('INT))
    (F ('ID))
    (F ('MINUS F))
    (F ('OP E 'CP))))


(def action5
  (list (fn [$1 $2] $1)
        (fn [$1 $2] ($2 $1))
        (fn [$1 $2 $3] (fn [T] (list '+ T ($3 $2))))
        (fn [$1 $2 $3] (fn [T] (list '- T ($3 $2))))
        (fn [] (fn [T] T))
        (fn [$1 $2] ($2 $1))
        (fn [$1 $2 $3] (fn [F] (list '* F ($3 $2))))
        (fn [$1 $2 $3] (fn [F] (list '/ F ($3 $2))))
        (fn [] (fn [F] F))
        (fn [$1] $1)
        (fn [$1] $1)
        (fn [$1 $2] (list 'neg $2))
        (fn [$1 $2 $3] $2)))


; seletors and predicates for grammar

(def rule-lhs first)

(def rule-rhs second)

(def variable? symbol?)

(defn terminal? [a] (and (seq? a) (not (empty? a)) (= (first a) 'quote)))



; more grammar functions

(defn naive-apply-grammar [grammar var]
  (into '() (filter (fn [rule] (= (rule-lhs rule) var)) grammar)))

(defn epsilon? [a] (and (seq? a) (empty? a)))

(defn without-empty [s] (difference s #{'()})) ; input and output are sets

(def remove-quote second)

(def vars-from-grammar
   (memoize
     (fn [grammar]
        (let [singletons (for [rule grammar] #{(rule-lhs rule)})]
           (into '() (reduce union #{} singletons))))))

(def terminals-from-grammar
   (memoize
     (fn [grammar]
        (let [uniques (for [rule grammar]
                         (reduce union
                                 #{}
                                 (for [t (filter terminal? (set (rule-rhs rule)))]
                                    #{(remove-quote t)})))]
           (into '() (reduce union #{} uniques))))))

(defn make-apply-grammar [grammar]
  (let [vars (vars-from-grammar grammar)
        var-map (loop [vars vars accum {}]
                   (if (empty? vars)
                       accum
                       (let [var (first vars)]
                         (recur (rest vars) (assoc accum var (naive-apply-grammar grammar var))))))]
     (fn [var] (var-map var))))

(defn contains-empty?
  [set]
  (boolean (some epsilon? set)))

(defn fixpoint
  [f x]
  (reduce
   (fn [x y] (if (= x y) (reduced x) y))
   (iterate f x)))

(defn first-alpha2
  [firstgv alpha]
  (if (epsilon? alpha)
    #{alpha}
    (let [x (first alpha)
          beta (rest alpha)]
      (if (terminal? x)
        #{(remove-quote x)}
        (let [firstgf (firstgv x)]
          (if (contains-empty? firstgf)
            (union
             (without-empty firstgf)
             (first-alpha2 firstgv beta))
            firstgf))))))

(defn build-first-sym-table
  [grammar]
  (fixpoint
   (fn [table]
     (reduce
      (fn [table' [var alpha]]
        (update table' var union (first-alpha2 table alpha)))
      table
      grammar))
   {}))

(defn make-first-alpha
  [grammar]
  (partial first-alpha2 (build-first-sym-table grammar)))

(defn build-follow-sym-table
  [grammar firstg]
  (fixpoint
   (fn [table]
     (reduce
      (fn [table' [var alpha]]
        (let [x (first alpha)
              beta (rest alpha)]
          (cond
           (nil? x) table'
           (terminal? x) (recur table' (list var beta))
           :else (let [follow (firstg beta)
                       follow (if (contains-empty? follow)
                                (union (without-empty follow)
                                       (get table var))
                                follow)]
                   (recur (update table' x union follow) (list var beta))))))
      table
      grammar))
   {}))

(def make-follow-var build-follow-sym-table)

; predictive LL(1) parser

(defn derives-epsilon?
  [firstg alpha]
  (contains-empty? (firstg alpha)))

(defn make-predict
  [grammar]
  (let [firstg (make-first-alpha grammar)
        followg (make-follow-var grammar firstg)]
    (fn [[var alpha]]
      (let [predict (firstg alpha)
            predict (if (derives-epsilon? firstg alpha)
                      (union predict (followg var))
                      predict)]
        (without-empty predict)))))

(defn make-action-sym [n f] (list 'action n f))

(defn action-sym? [a] (and (seq? a) (not (empty? a)) (= (first a) 'action)))

(defn action-sym-count [as] (nth as 1))

(defn action-sym-action [as] (nth as 2))

(defn make-entry
  [grammar actions rule]
  (let [a (second (find-first
                   (fn [[r a]] (= r rule))
                   (map vector grammar actions)))
        alpha (rule-rhs rule)
        as (make-action-sym (count alpha) a)]
    (concat alpha (list as))))

(defn make-oracle
  [grammar actions]
  (let [predict (make-predict grammar)
        table (reduce
               (fn [table rule]
                 (let [var (rule-lhs rule)]
                   (reduce
                    (fn [table terminal]
                      (if (get-in table [var terminal])
                        (throw (Exception. "Grammar is not LL(1)"))
                        (assoc-in table [var terminal] (make-entry grammar actions rule))))
                    table
                    (predict rule))))
               {}
               grammar)]
    (fn [var terminal]
      (get-in table [var terminal]))))

(defn parse
  [oracle peek advance! stack ast-stack]
  (if-let [x (first stack)]
    (cond
      (terminal? x) (let [tok (peek)]
                      (if (= (remove-quote x) (token-name tok))
                        (do (advance!)
                            (recur oracle peek advance!
                                   (rest stack)
                                   (conj ast-stack (token-value tok))))
                        (throw (Exception. (str "Unexpected token: " (token-name tok))))))
      (variable? x) (if-let [alpha (oracle x (token-name (peek)))]
                      (recur oracle peek advance!
                             (concat alpha (rest stack))
                             ast-stack)
                      (throw (Exception. (str "Unexpected token: " (token-name (peek))))))
      :else (let [n (action-sym-count x)
                  a (action-sym-action x)
                  ast (apply a (reverse (take n ast-stack)))]
              (recur oracle peek advance!
                     (rest stack)
                     (conj (drop n ast-stack) ast))))
    (first ast-stack)))

(defn make-parser [grammar actions]
   (or (empty? (intersection (set (vars-from-grammar grammar))
                             (set (terminals-from-grammar grammar))))
       (throw (Exception. (str "Non-empty intersection of terminals and variables."))))
   (let [oracle (make-oracle grammar actions)]
     (fn [next-token]
        (let [tok (atom (next-token))
              advance! (fn [] (reset! tok (next-token)))
              peek (fn [] (deref tok))]
           (parse oracle peek advance! (make-entry grammar actions (first grammar)) '())))))

(defn gen-num-list2 [n a]
   (if (= n 0)
       a
       (recur (- n 1) (conj a n))))

(defn gen-num-list [n] (gen-num-list2 n '()))

(defn gen-args [n] (vec (map (fn [n] (symbol (str "$" n))) (gen-num-list n))))

(defmacro def-parser-rules [parser-name & clauses]
  (let [rs (map first clauses)
        as (map (fn [c] (list 'fn (gen-args (count (second (first c)))) (second c))) clauses)]
      (list 'def
            parser-name
            (list 'assign4.genPar/make-parser
                  (list 'quote rs)
                  (cons 'clojure.core/list as)))))
