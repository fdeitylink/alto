;; Author: Eloise Christian (bpc6565)

(ns alto.genIR
  (:require
   [alto.helperFunctions :refer :all]
   [alto.machineStruct :refer :all]
   [alto.treeStruct :refer :all]))

; generating ids

(defn gen-formal [] (gensym "x*"))

(defn gen-thunk-name [] (gensym "f*"))

(defn gen-lambda-name [] (gensym "anon*"))

(defn gen-label [] (gensym "label*"))

; eliminate case

(def closure-var '*closure-var*)

(def match-operators '(*getTuple* *isEqual* *isUnit* *isEmptyList* *isTupleLike* *getTupleName*))

(declare transform-exp)

(declare match-pattern)

(defn match-components [ps n stexp matching fail]
  (if (empty? ps)
    stexp
    (let [p (first ps)
          thunk-name (gen-thunk-name)
          code (match-components (rest ps) (+ n 1) stexp matching fail)
          y (gen-formal)]
      (make-let1 y (make-call '*getTuple* (make-tuple (list matching n)))
                 (match-pattern p code y fail)))))

(defn match-pattern
  [pat exp match-id fail-id]
  (cond
    (constant-pat? pat) (let [test (cond (unit-pat? pat) (make-call '*isUnit* match-id)
                                         (empty-list-pat? pat) (make-call '*isEmptyList* match-id)
                                         :else (make-call '*isEqual* (make-tuple (list match-id pat))))]
                          (make-if test exp (make-tail-call-thunk fail-id)))
    (variable? pat) (make-let1 pat match-id exp)
    (tuple-pat? pat) (make-if (make-call '*isTupleLike* match-id)
                              (make-if (make-call '*isEqual*
                                                  (make-tuple
                                                   (list "*anonymous*"
                                                         (make-call '*getTupleName* match-id))))
                                       (match-components (arg1 pat) 0 exp match-id fail-id)
                                       (make-tail-call-thunk fail-id))
                              (make-tail-call-thunk fail-id))
    (call-pat? pat) (make-if (make-call '*isTupleLike* match-id)
                             (make-if (make-call '*isEqual*
                                                 (make-tuple
                                                  (list (str (arg1 pat))
                                                        (make-call '*getTupleName* match-id))))
                                      (let [arg-pat (arg2 pat)]
                                        (cond
                                          (unit-pat? arg-pat) exp
                                          (tuple-pat? arg-pat) (match-components (arg1 arg-pat) 0 exp match-id fail-id)
                                          :else (let [x (gen-formal)]
                                                  (make-let1 x (make-call '*getTuple* (make-tuple (list match-id 0)))
                                                             (match-pattern arg-pat exp x fail-id)))))
                                      (make-tail-call-thunk fail-id))
                             (make-tail-call-thunk fail-id))
    :else (throw (Exception. (str "In match-pattern, unexpected pattern: " pat)))))

(defn match-code [x ps+es]
   ;(println (str ps+es))
  (if (empty? ps+es)
    (make-error "No patterns matched.")
    (let [thunk-name (gen-thunk-name)
          fail-code (match-code x (rest ps+es))
          p+e (first ps+es)
          pat (first p+e)
          exp (second p+e)]
      (make-let-thunk thunk-name fail-code (match-pattern pat (transform-exp exp) x thunk-name)))))

(defn transform-gen-case [exp]
  (let [test-exp (arg1 exp)
        ps+es    (arg2 exp)]
    (if (variable? test-exp)
      (match-code test-exp ps+es)
      (let [x (gen-formal)]
        (make-let1 x (transform-exp test-exp) (match-code x ps+es))))))

(defn transform-case
  [exp]
  (let [match-exp (transform-exp (arg1 exp))
        cases (arg2 exp)]
    (cond
      (and (= 2 (count cases))
           (= true (ffirst cases))
           (= false (first (second cases)))) (make-if match-exp
                                                      (transform-exp (second (first cases)))
                                                      (transform-exp (second (second cases))))
      (and (= 2 (count cases))
           (= false (ffirst cases))
           (= true (first (second cases)))) (make-if match-exp
                                                     (transform-exp (second (second cases)))
                                                     (transform-exp (second (first cases))))
      (and (= 1 (count cases))
           (variable? (ffirst cases))) (make-let1 (ffirst cases)
                                                  match-exp
                                                  (transform-exp (second (first cases))))
      :else (transform-gen-case exp))))

(defn transform-exp
  [exp]
  (cond
    (constant? exp) exp
    (variable? exp) exp
    (tuple? exp) (make-tuple (map transform-exp (arg1 exp)))
    (case? exp) (transform-case exp)
    (lambda1? exp) (make-lambda1 (arg1 exp) (transform-exp (arg2 exp)))
    (error? exp) (make-error (transform-exp (arg1 exp)))
    (call? exp) (make-call (arg1 exp) (transform-exp (arg2 exp)))
    :else (throw (Exception. (str "In transform-exp, unexpected expression: " exp)))))

; distinguish global calls
(defn tag-calls
  [exp global-fns]
  (cond
    (constant? exp) exp
    (variable? exp) exp
    (tuple? exp) (make-tuple (map (fn [e] (tag-calls e global-fns)) (arg1 exp)))
    (if? exp) (make-if (tag-calls (arg1 exp) global-fns) (tag-calls (arg2 exp) global-fns) (tag-calls (arg3 exp) global-fns))
    (let1? exp) (make-let1 (arg1 exp) (tag-calls (arg2 exp) global-fns) (tag-calls (arg3 exp) global-fns))
    (let-thunk? exp) (make-let-thunk (arg1 exp) (tag-calls (arg2 exp) global-fns) (tag-calls (arg3 exp) global-fns))
    (tail-call-thunk? exp) exp
    (lambda1? exp) (make-lambda1 (arg1 exp) (tag-calls (arg2 exp) global-fns))
    (error? exp) (make-error (tag-calls (arg1 exp) global-fns))
    (call? exp) (let [arg (tag-calls (arg2 exp) global-fns)]
                  (cond
                    (lambda1? (arg1 exp)) (make-let1 (arg1 (arg1 exp))
                                                     arg
                                                     (tag-calls (arg2 (arg1 exp)) global-fns))
                    (member? (arg1 exp) global-fns) (make-global-call (arg1 exp) arg)
                    :else (make-call (tag-calls (arg1 exp) global-fns) arg)))
    :else (throw (Exception. (str "In transform-exp, unexpected expression: " exp)))))

; extract functions
(defn free-non-global [exp vars]
  (cond (constant? exp) '()
        (variable? exp)
        (if (member? exp vars)
          '()
          (list exp))
        (tail-call-thunk? exp) '()
        (tuple? exp)
        (loop [exps (arg1 exp) free '()]
          (if (empty? exps)
            free
            (recur (rest exps) (unionList (free-non-global (first exps) vars) free))))
        (if? exp)
        (unionList (free-non-global (arg1 exp) vars)
                   (unionList (free-non-global (arg2 exp) vars)
                              (free-non-global (arg3 exp) vars)))
        (lambda1? exp) (recur (arg2 exp) (conj vars (arg1 exp)))
        (closure? exp)
        (loop [exps (arg2 exp) free '()]
          (if (empty? exps)
            free
            (recur (rest exps) (unionList (free-non-global (first exps) vars) free))))
        (let1? exp)
        (unionList (free-non-global (arg2 exp) vars) (free-non-global (arg3 exp) (conj vars (arg1 exp))))
        (let-thunk? exp)
        (unionList (free-non-global (arg2 exp) vars) (free-non-global (arg3 exp) (conj vars (arg1 exp))))
        (error? exp) (recur (arg1 exp) vars)
        (call? exp)
        (unionList (free-non-global (arg1 exp) vars) (free-non-global (arg2 exp) vars))
        (global-call? exp) (recur (arg2 exp) vars)
        :else (throw (Exception. (str "In free-non-global, unexpected form " (str exp))))))

(defn match-closure-var [free n exp]
  (if (empty? free)
    exp
    (let [x (first free)]
      (make-let1 x (make-global-call '*getTuple* (make-tuple (list closure-var n)))
                 (match-closure-var (rest free) (+ n 1) exp)))))

(defn unpack-formals [free e]
  (cond (empty? free) e
        (empty? (rest free)) (make-let1 (first free) closure-var e)
        :else (match-closure-var free 0 e)))

(defn funs-from-exp-top
  [exp lam-id globals]
  (cond
    (constant? exp) [exp '()]
    (variable? exp) [exp '()]
    (tuple? exp) (transduce
                  (map (fn [e] (funs-from-exp-top e (gen-lambda-name) globals)))
                  (fn ([[exps lams]] [(make-tuple exps) lams])
                    ([[exps lams] [exp lams']]
                     [(cons exp exps) (append lams lams')]))
                  [() ()]
                  (reverse (arg1 exp)))
    (if? exp) (let [[test-e lams1] (funs-from-exp-top (arg1 exp) (gen-lambda-name) globals)
                    [then-e lams2] (funs-from-exp-top (arg2 exp) (gen-lambda-name) globals)
                    [else-e lams3] (funs-from-exp-top (arg3 exp) (gen-lambda-name) globals)]
                [(make-if test-e then-e else-e) (append lams1 lams2 lams3)])
    (let1? exp) (let [[e lams1] (funs-from-exp-top (arg2 exp) (gen-lambda-name) globals)
                      [body lams2] (funs-from-exp-top (arg3 exp) (gen-lambda-name) globals)]
                  [(make-let1 (arg1 exp) e body) (append lams1 lams2)])
    (let-thunk? exp) (let [[e lams1] (funs-from-exp-top (arg2 exp) (gen-lambda-name) globals)
                           [body lams2] (funs-from-exp-top (arg3 exp) (gen-lambda-name) globals)]
                       [(make-let-thunk (arg1 exp) e body) (append lams1 lams2)])
    (tail-call-thunk? exp) [exp '()]
    (lambda1? exp) (let [free (free-non-global exp globals)
                         body (unpack-formals free (arg2 exp))
                         [body lams] (funs-from-exp-top body (gen-lambda-name) globals)
                         lam (make-lambda1 (arg1 exp) body)]
                     [(make-closure lam-id free) (cons (list lam-id lam) lams)])
    (error? exp) (let [[arg lams] (funs-from-exp-top (arg1 exp) lam-id globals)]
                   [(make-error arg) lams])
    (call? exp) (let [[arg lams] (funs-from-exp-top (arg2 exp) lam-id globals)]
                  [(make-call (arg1 exp) arg) lams])
    (global-call? exp) (let [[arg lams] (funs-from-exp-top (arg2 exp) lam-id globals)]
                         [(make-global-call (arg1 exp) arg) lams])
    :else (throw (Exception. (str "In funs-from-exp-top, unexpected expression: " exp)))))

(defn transform-5tuple [lst]
  (let [data-decl  (first lst)
        con-types  (second lst)
        con-names  (for [id+ut con-types] (first id+ut))
        prim-types (third lst)
        prim-names (for [id+ut prim-types] (first id+ut))
        dec-types  (fourth lst)
        code       (fifth lst)
        f-names    (for [id+e (filter (fn [id+e] (lambda1? (second id+e))) code)] (first id+e))
        global-fun-names (concat f-names (concat prim-names (concat con-names match-operators)))
        g-names    (for [id+e code] (first id+e))
        globals    (concat g-names (concat prim-names (concat con-names (conj match-operators closure-var))))]
     ;(println (str "globals: " (str (into () globals))))
    (loop [code code named '() anon '()]
      (if (empty? code)
        (list data-decl
              con-types
              prim-types
              dec-types
              named
              anon)
        (let [id+e  (first code)
              id    (first id+e)
              e     (second id+e)
              [new-e fs] (funs-from-exp-top (tag-calls (transform-exp e) global-fun-names) id globals)]
          (recur (rest code) (conj named (list id new-e)) (concat fs anon)))))))

; code generation

(def smallest-var-num 3)

(defn allocate-nums-helper [instrns env]
  (if (empty? instrns)
    '()
    (let [instr (first instrns)]
      (cond (load? (first instrns))
            (let [var     (instr-arg1 instr)
                  new-env (if (lookup-cont var env (fn [x] false))
                            env
                            (conj env (list var (+ smallest-var-num
                                                   (count env)))))
                  num     (if (= var closure-var)
                            closure-var-num
                            (lookup var new-env))]
              (conj (allocate-nums-helper (rest instrns) new-env)
                    (make-load num)))
            (extend? (first instrns))
            (let [var     (instr-arg1 instr)
                  new-env (if (lookup-cont var env (fn [x] false))
                            env
                            (conj env (list var (+ smallest-var-num
                                                   (count env)))))
                  num     (if (= var closure-var)
                            closure-var-num
                            (lookup var new-env))]
              (conj (allocate-nums-helper (rest instrns) new-env)
                    (make-extend num)))
            :else (conj (allocate-nums-helper (rest instrns) env)
                        (first instrns))))))

(defn allocate-nums [instrns] (allocate-nums-helper instrns '()))

(def empty-instrns '())

(def low-level-prims
  '(*gen-unit*
    *gen-empty-list*
    *getTuple*
    *isEqual*
    *isUnit*
    *isEmptyList*
    *isTupleLike*
    *getTupleName*))

(declare gen-code)

(defn gen-code-var [exp global-udefs prims cnstrs instrns]
  (if (or (member? exp global-udefs)
          (member? exp prims)
          (member? exp cnstrs))
    (emit (make-load-global exp) instrns)
    (emit (make-load exp) instrns)))

(defn gen-code-tuple-list-helper [e-list global-udefs prims cnstrs instrns]
  (if (empty? e-list)
    instrns
    (gen-code (first e-list)
              false
              global-udefs
              prims
              cnstrs
              (gen-code-tuple-list-helper (rest e-list) global-udefs prims cnstrs instrns))))

(defn gen-code-tuple-list [e-list global-udefs prims cnstrs instrns]
  (gen-code-tuple-list-helper (reverse e-list) global-udefs prims cnstrs instrns))

(defn gen-code-if [exp tail? global-udefs prims cnstrs instrns]
  (let [else-label (gen-label)
        after-label (gen-label)]
    (gen-code (arg1 exp)
              false
              global-udefs
              prims
              cnstrs
              (emit (make-if-not-goto else-label)
                    (gen-code (arg2 exp)
                              tail?
                              global-udefs
                              prims
                              cnstrs
                              (emit (make-goto after-label)
                                    (emit else-label
                                          (gen-code (arg3 exp)
                                                    tail?
                                                    global-udefs
                                                    prims
                                                    cnstrs
                                                    (emit after-label instrns)))))))))

(defn gen-code-closure [exp global-udefs prims cnstrs instrns]
  (cond (empty? (arg2 exp))
        (emit (make-prim '*gen-unit*) (emit (make-create-closure (arg1 exp)) instrns))
        (empty? (rest (arg2 exp)))
        (gen-code (first (arg2 exp)) false global-udefs prims cnstrs (emit (make-create-closure (arg1 exp)) instrns))
        :else (gen-code-tuple-list (arg2 exp)
                                   global-udefs
                                   prims
                                   cnstrs
                                   (emit (make-create-tuple (count (arg2 exp)))
                                         (emit (make-create-closure (arg1 exp)) instrns)))))

(defn gen-code-let-thunk [exp tail? global-udefs prims cnstrs instrns]
  (let [after-label (gen-label)]
    (gen-code (arg3 exp)
              tail?
              global-udefs
              prims
              cnstrs
              (emit (make-goto after-label)
                    (emit (arg1 exp)
                          (gen-code (arg2 exp)
                                    true
                                    global-udefs
                                    prims
                                    cnstrs
                                    (emit after-label instrns)))))))

(def int-cmp-prim-names '(*==i* *!=i* *<=i* *<i* *>=i* *>i*))

(defn int-comparison?
  [exp]
  (and (global-call? exp)
       (member? (arg1 exp) int-cmp-prim-names)))

(defn gen-code-if-int-comparison
  [exp tail? defs prims ctors instructions]
  (let [test (arg1 exp)
        cmp (arg1 test)
        [a b] (arg1 (arg2 test))
        then (arg2 exp)
        else (arg3 exp)
        before (gen-label)
        after (gen-label)
        if (case cmp
             *==i* (make-if-icmpeq-goto before)
             *!=i* (make-if-icmpne-goto before)
             *<=i* (make-if-icmple-goto before)
             *<i* (make-if-icmplt-goto before)
             *>=i* (make-if-icmpge-goto before)
             *>i* (make-if-icmpgt-goto before))]
    (gen-code b
              false defs prims ctors
              (gen-code a
                        false defs prims ctors
                        (emit if
                              (gen-code else
                                        tail? defs prims ctors
                                        (emit (make-goto after)
                                              (emit before
                                                    (gen-code then
                                                              tail? defs prims ctors
                                                              (emit after
                                                                    instructions))))))))))

(defn gen-code
  [exp tail? defs prims ctors instructions]
  (cond
    (constant? exp) (cond
                      (unit? exp) (emit (make-prim '*gen-unit*) instructions)
                      (empty-list? exp) (emit (make-prim '*gen-empty-list*) instructions)
                      :else (emit (make-ldc exp) instructions))
    (variable? exp) (gen-code-var exp defs prims ctors instructions)
    (tuple? exp) (gen-code-tuple-list (arg1 exp)
                                      defs prims ctors
                                      (emit (make-create-tuple (count (arg1 exp))) instructions))
    (if? exp) (if (int-comparison? (arg1 exp))
                (gen-code-if-int-comparison exp tail? defs prims ctors instructions)
                (gen-code-if exp tail? defs prims ctors instructions))
    (let1? exp) (gen-code (arg2 exp)
                          false defs prims ctors
                          (emit (make-extend (arg1 exp))
                                (gen-code (arg3 exp)
                                          tail? defs prims ctors
                                          instructions)))
    (let-thunk? exp) (gen-code-let-thunk exp tail? defs prims ctors instructions)
    (tail-call-thunk? exp) (emit (make-goto (arg1 exp)) instructions)
    (lambda1? exp) (emit (make-extend (arg1 exp))
                         (gen-code (arg2 exp)
                                   true defs prims ctors
                                   (emit (make-return) instructions)))
    (closure? exp) (gen-code-closure exp defs prims ctors instructions)
    (error? exp) (gen-code (arg1 exp) false defs prims ctors (emit (make-error-instr) instructions))
    (call? exp) (gen-code (arg2 exp)
                          false defs prims ctors
                          (gen-code (arg1 exp)
                                    false defs prims ctors
                                    (emit
                                     (if tail?
                                       (make-tail-invoke-closure)
                                       (make-invoke-closure))
                                     instructions)))
    (global-call? exp) (cond
                         (member? (arg1 exp) defs) (gen-code (arg2 exp)
                                                             false defs prims ctors
                                                             (emit
                                                              (if tail?
                                                                (make-tail-invoke (arg1 exp))
                                                                (make-invoke (arg1 exp)))
                                                              instructions))
                         (member? (arg1 exp) prims) (if (member? (arg1 exp) int-cmp-prim-names)
                                                      (gen-code (make-if exp true false) false defs prims ctors instructions)
                                                      (let [instructions (emit (make-prim (arg1 exp)) instructions)]
                                                        (cond
                                                          (unit? (arg2 exp)) instructions
                                                          (tuple? (arg2 exp)) (gen-code-tuple-list (arg1 (arg2 exp))
                                                                                                   defs prims ctors
                                                                                                   instructions)
                                                          :else (gen-code (arg2 exp)
                                                                          false defs prims ctors
                                                                          instructions))))
                         (member? (arg1 exp) ctors) (let [tup-name (str (arg1 exp))
                                                          instructions (emit (make-tuple-name tup-name)
                                                                             instructions)]
                                                      (cond
                                                        (unit? (arg2 exp)) (emit (make-prim '*gen-unit*) instructions)
                                                        (tuple? (arg2 exp)) (gen-code (arg2 exp)
                                                                                      false defs prims ctors
                                                                                      instructions)
                                                        :else (gen-code (arg2 exp)
                                                                        false defs prims ctors
                                                                        (emit (make-create-tuple 1) instructions)))))
    :else (throw (Exception. (str "In gen-code, unexpected expression: " exp)))))

(defn gen-anon [ns+fs global-udefs prims cnstrs]
  (loop [ns+fs ns+fs label-code-pairs '() main-pair false]
    (if (empty? ns+fs)
      (conj label-code-pairs main-pair)
      (let [n+f   (first ns+fs)
            name  (first n+f)
            f     (second n+f)
            after (gen-label)
            pair  (list name (allocate-nums (gen-code f false global-udefs prims cnstrs empty-instrns)))]
        (if (= name 'main) ; special case
          (recur (rest ns+fs) label-code-pairs pair)
          (recur (rest ns+fs) (conj label-code-pairs pair) main-pair))))))

(defn gen-named [ns+es global-udefs prims cnstrs]
  (loop [ns+es ns+es instrns empty-instrns]
    (if (empty? ns+es)
      (allocate-nums instrns)
      (let [n+e  (first ns+es)
            name (first n+e)
            e    (second n+e)]
        (recur (rest ns+es)
               (gen-code e
                         false
                         global-udefs
                         prims
                         cnstrs
                         (emit (make-store name) instrns)))))))

(defn gen-from-6tuple [lst]
  (let [data-decl  (first lst)
        con-types  (second lst)
        con-names  (for [id+ut con-types] (first id+ut))
        prim-types (third lst)
        prim-names (concat low-level-prims (for [id+ut prim-types] (first id+ut)))
        dec-types  (fourth lst)
        dec-names  (for [id+ut dec-types] (first id+ut))
        code       (fifth lst)
        anon       (sixth lst)]
    (list
     dec-names
     (gen-named code
                dec-names
                prim-names
                con-names)
     (gen-anon anon
               dec-names
               prim-names
               con-names))))
