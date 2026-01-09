;; Author: Eloise Christian (bpc6565)

(ns alto.genLex
  (:require
   [alto.helperFunctions :refer [find-first]]
   [clojure.set :as set]))

;;; Regular Expressions

;; data structures are "home brewed"

; A regular expression is one of the following.
; * epsilon
; * a character set C
; * an or with parts r1 and r2
;   where r1 and r2 are regular expressions
; * a sequence with parts r1 and r2
;   where r1 and r2 are regular expressions
; * a star with part r
;   where r is a regular expression

; functions associated with each choice: predicate, constructor, selectors.

; epsilon is the Clojure symbol *epsilon*

(defn epsilon? [a] (= a '*epsilon*))

; character set is a Clojure set (of characters)

(defn make-or [e1 e2] (list 'or e1 e2))

(defn or? [a] (and (list? a) (= (first a) 'or)))

(defn make-seqn [e1 e2] (list 'seqn e1 e2))

(defn seqn? [a] (and (list? a) (= (first a) 'seqn)))

(defn make-star [e] (list '* e))

(defn star? [a] (and (list? a) (= (first a) '*)))

(defn arg1 [sp] (nth sp 1))

(defn arg2 [sp] (nth sp 2))

; An extended regular expression is one of the following.
; * epsilon
; * a character c
; * a character set C
; * all characters
; * all-except C
; * range c1 c2
; * a string s
; * an or with parts r1 and r2
;   where r1 and r2 are extended expressions
; * a sequence with parts r1 and r2
;   where r1 and r2 are extended expressions
; * an optional with part r
;   where r is a extended expression
; * a star with part r
;   where r is a extended expression
; * a plus with part r
;   where r is a extended expression

; all is the Clojure symbol *all*

(defn all? [a] (= a '*all*))

(defn make-all-except [cs] (list 'all-except cs))

(defn all-except? [a] (and (list? a) (= (first a) 'all-except)))

(defn make-range [c1 c2] (list 'range c1 c2))

(defn range? [a] (and (list? a) (= (first a) 'range)))

; string is a Clojure string

(defn make-optional [e] (list '? e))

(defn optional? [a] (and (list? a) (= (first a) '?)))

(defn make-plus [e] (list '+ e))

(defn plus? [a] (and (list? a) (= (first a) '+)))

(def ascii-set (into #{} (map char) (range 127)))

(defn str->regexp
  [s]
  (cond
    (empty? s) '*epsilon*
    (= 1 (count s)) #{(first s)}
    :else (make-seqn #{(first s)} (str->regexp (subs s 1)))))

(defn regular-from-extended
  [r]
  (cond
    (char? r) #{r}
    (all? r) ascii-set
    (all-except? r) (set/difference ascii-set (arg1 r))
    (range? r) (into #{}
                     (map char)
                     (range (int (arg1 r))
                            (inc (int (arg2 r)))))
    (string? r) (str->regexp r)
    (or? r) (make-or (regular-from-extended (arg1 r))
                     (regular-from-extended (arg2 r)))
    (seqn? r) (make-seqn (regular-from-extended (arg1 r))
                         (regular-from-extended (arg2 r)))
    (star? r) (make-star (regular-from-extended (arg1 r)))
    (optional? r) (make-or '*epsilon* (regular-from-extended (arg1 r)))
    (plus? r) (let [r' (regular-from-extended (arg1 r))]
                (make-seqn r' (make-star r')))
    :else r))

(defn extended-from-names
  [r bindings]
  (cond
    ;; Note: find-first function added to helperFunctions.clj
    (symbol? r) (second (find-first (comp #{r} first) bindings))
    (or? r) (make-or (extended-from-names (arg1 r) bindings)
                     (extended-from-names (arg2 r) bindings))
    (seqn? r) (make-seqn (extended-from-names (arg1 r) bindings)
                         (extended-from-names (arg2 r) bindings))
    (star? r) (make-star (extended-from-names (arg1 r) bindings))
    (optional? r) (make-optional (extended-from-names (arg1 r) bindings))
    (plus? r) (make-plus (extended-from-names (arg1 r) bindings))
    :else r))

(defn build-env*
  [available remaining]
  (if-let [b (first remaining)]
    (let [[a r] b
          r' (extended-from-names r available)
          b (list a r')]
      (recur (conj available b) (rest remaining)))
    available))

(defn build-env
  [bindings]
  (build-env* (list (first bindings)) (rest bindings)))

;; Convert reg exp to NFA

(def counter (atom 0))

(defn reset-counter [] (reset! counter 0))

(defn gen-state-num [] (dec (swap! counter inc)))

; representation of the delta transition function

; A transition function is one of the following
; * A simple mapping (q, set-sigma_) |-> qs from a
;     concrete state and an set of characters or epsilon to a concrete set of states
; * A compound mapping [d1 d2]
;     where d1 and d2 are transition functions

; represent a simple transition function

(defn make-simple-trans [i-state i-symse out]
  {:i-state i-state :i-symse i-symse :out out})

(defn simple-trans? [a] (map? a))

(defn simple-istate [simp] (get simp :i-state))

(defn simple-isymse [simp] (get simp :i-symse))

(defn simple-out [simp] (get simp :out))

(defn make-compound-trans [t1 t2] [t1 t2])

(defn compound-trans? [a] (vector? a))

(defn compound-fst [comp] (get comp 0))

(defn compound-snd [comp] (get comp 1))

; NFA representation
; NFA has parts transition function, initial state, and final states.
; NFA is represented as a map.

(defn make-nfa [delta q0 final] {:delta delta :q0 q0 :final final})

(defn nfa-delta [nfa] (get nfa :delta))

(defn nfa-q0 [nfa] (get nfa :q0))

(defn nfa-final [nfa] (get nfa :final))

; conversion from regular expression to nfas

(defn transitions->trans
  [t & transitions]
  (if (empty? transitions)
    t
    (make-compound-trans t (apply transitions->trans transitions))))

(defn epsilon-transition
  [start-state final-states]
  (make-simple-trans start-state #{'*epsilon*} final-states))

(defn nfa-from-regexp
  [r]
  (cond
    (epsilon? r) (let [start (gen-state-num)]
                   (make-nfa (make-simple-trans start #{} #{start}) start #{start}))
    (set? r) (let [start (gen-state-num)
                   final (gen-state-num)]
               (make-nfa (make-simple-trans start r #{final}) start #{final}))
    (or? r) (let [start (gen-state-num)
                  final (gen-state-num)
                  nfa1 (nfa-from-regexp (arg1 r))
                  nfa2 (nfa-from-regexp (arg2 r))
                  d1 (nfa-delta nfa1)
                  s1 (nfa-q0 nfa1)
                  f1 (first (nfa-final nfa1))
                  d2 (nfa-delta nfa2)
                  s2 (nfa-q0 nfa2)
                  f2 (first (nfa-final nfa2))]
              (make-nfa
               (transitions->trans
                (epsilon-transition start #{s1 s2})
                d1
                d2
                (epsilon-transition f1 #{final})
                (epsilon-transition f2 #{final}))
               start
               #{final}))
    (seqn? r) (let [start (gen-state-num)
                    final (gen-state-num)
                    nfa1 (nfa-from-regexp (arg1 r))
                    nfa2 (nfa-from-regexp (arg2 r))
                    d1 (nfa-delta nfa1)
                    s1 (nfa-q0 nfa1)
                    f1 (first (nfa-final nfa1))
                    d2 (nfa-delta nfa2)
                    s2 (nfa-q0 nfa2)
                    f2 (first (nfa-final nfa2))]
                (make-nfa
                 (transitions->trans
                  d1
                  (epsilon-transition f1 #{s2})
                  d2)
                 s1
                 #{f2}))
    (star? r) (let [start (gen-state-num)
                    final (gen-state-num)
                    nfa (nfa-from-regexp (arg1 r))
                    d (nfa-delta nfa)
                    s (nfa-q0 nfa)
                    f (first (nfa-final nfa))]
                (make-nfa
                 (transitions->trans
                  (epsilon-transition start #{s final})
                  d
                  (epsilon-transition f #{s final}))
                 start
                 #{final}))))

(defn glue-NFAs
  [nfas]
  (let [start (gen-state-num)
        starts (into #{} (map nfa-q0) nfas)
        deltas (map nfa-delta nfas)
        glue-trans (epsilon-transition start starts)]
    (make-nfa
     (apply transitions->trans glue-trans deltas)
     start
     (transduce (map nfa-final) set/union nfas))))

;; driver construction

(def epsilon-code 127)

(defn int-from-sigma-epsilon [c] (if (epsilon? c) epsilon-code (int c)))

(defn trans-tree->trans-seq
  [trans]
  (if (simple-trans? trans)
    (list trans)
    (concat (trans-tree->trans-seq (compound-fst trans))
            (trans-tree->trans-seq (compound-snd trans)))))

(defn array-from-trans-tree
  [trans]
  (let [table (to-array-2d (repeat @counter (repeat (inc epsilon-code) #{})))]
    (doseq [trans (trans-tree->trans-seq trans)
            :let [s (simple-istate trans)
                  chars (simple-isymse trans)
                  out (simple-out trans)]
            c chars
            :let [c-code (int-from-sigma-epsilon c)]]
      (aset table s c-code (set/union out (aget table s c-code))))
    table))

;; a driver is the form of an nfa that has the array table and the epsilon closure function

(defn make-driver [deltaf epsilonClosure q0 final]
  {:deltaf deltaf :epsilonClosure epsilonClosure :q0 q0 :final final})

(defn driver-deltaf [dr] (get dr :deltaf))

(defn driver-epsilon-closure [dr] (get dr :epsilonClosure))

(defn driver-q0 [dr] (get dr :q0))

(defn driver-final [dr] (get dr :final))

(defn epsilon-closure-helper
  [deltaf-eps states]
  (let [new-states (transduce (map deltaf-eps) set/union states)]
    (if (set/subset? new-states states)
      states
      (recur deltaf-eps (set/union states new-states)))))

(defn driver-from-NFA
  [nfa]
  (let [table (array-from-trans-tree (nfa-delta nfa))
        deltaf (fn [state c] (aget table state (int-from-sigma-epsilon c)))
        deltaf-eps (fn [state] (aget table state epsilon-code))
        eps-closure (memoize (partial epsilon-closure-helper deltaf-eps))]
    (make-driver deltaf eps-closure (nfa-q0 nfa) (nfa-final nfa))))

(defn driver-action-helper*
  [deltaf eps-closure str start curr states stack]
  (if (= curr (count str))
    stack
    (let [c (get str curr)
          states (eps-closure (transduce (map #(deltaf % c)) set/union states))]
      (if (empty? states)
        stack
        (recur deltaf
               eps-closure
               str
               start
               (inc curr)
               states
               (cons (list start curr states) stack))))))

(defn driver-action-helper
  [deltaf eps-closure str start curr states stack]
  (if (= start (count str))
    false
    (driver-action-helper* deltaf eps-closure str start curr states stack)))

(defn identify-lexeme
  [stack str final-states ref bindings]
  (if (empty? stack)
    (throw (Exception. "No lexeme found"))
    (let [[start end states] (first stack)
          intersect (set/intersection states final-states)]
      (if (seq intersect)
        (let [s (apply min intersect)
              f (second (find-first (comp #{s} first) bindings))]
          (reset! ref (inc end))
          (f (subs str start (inc end))))
        (recur (rest stack) str final-states ref bindings)))))

(defn driver-action [driver s eof f-env]
  (let [deltaf (driver-deltaf driver)
        ec     (driver-epsilon-closure driver)
        q0     (driver-q0 driver)
        final-set (driver-final driver)
         ;final-set (set final)
        i0     (atom 0)]
    (fn []
      (let [stack (driver-action-helper deltaf ec s (deref i0) (deref i0) (ec #{q0}) '())]
        (if stack
          (or (identify-lexeme stack s final-set i0 f-env) (recur))
          eof)))))

;; entry procedure

(defn make-lexer4 [eof names patterns actions]
  (let [name-env (build-env (conj names (list 'whitespace (make-range (char 0) (char 32)))))]
    (reset-counter)
    (loop [patterns patterns actions actions nfas '() f-env '()]
      (if (empty? patterns)
        (let [dr (driver-from-NFA (glue-NFAs nfas))]
          ;(println "Number of states generated:" (deref counter))
          (fn [s] (driver-action dr s eof f-env)))
        (let [ne (first patterns)
              f   (first actions)
              nfa (nfa-from-regexp (regular-from-extended (extended-from-names ne name-env)))
              state (first (nfa-final nfa))]
          (recur (rest patterns) (rest actions) (conj nfas nfa) (conj f-env (list state f))))))))

;; entry macro

(defmacro def-lex-rules [lexer-name eof-tok names & pa-clauses]
  (let [rs (map first pa-clauses)
        as (map second pa-clauses)]
    (list 'def
          lexer-name
          (list 'alto.genLex/make-lexer4
                (list 'quote eof-tok)
                (list 'quote names)
                (list 'quote rs)
                (cons 'clojure.core/list as)))))
