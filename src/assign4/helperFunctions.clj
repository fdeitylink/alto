;; Author: Eloise Christian (bpc6565)
;; specifically for find-first and reduce-indexed, not the rest of the file
(ns assign4.helperFunctions
  (:use clojure.set))


(defn lookup-cont [x env k]
   (if (empty? env) 
       (k x)
       (let [pair (first env)
             key  (first pair)
             val  (second pair)]
          (if (= x key)
              val
              (recur x (rest env) k)))))

(defn lookup [x env] 
   (lookup-cont x env (fn [x] (throw (Exception. (str "Name " (str x) " is undefined"))))))

(defn lookup-logic-var [x env] (lookup-cont x env (fn [x] nil)))

(defn lookup-gamma [gamma x] 
   (lookup-cont x gamma (fn [x] (throw (Exception. (str "Undeclared name: " (str x)))))))

(defn lookup-gamma-all [gamma1 gamma2 gamma3 x] 
   (lookup-cont x  
                gamma3
                (fn [x] (lookup-cont x
                                     gamma2
                                     (fn [x] (lookup-cont x
                                                          gamma1
                                                          (fn [x] (throw (Exception. (str "Undeclared variable: " (str x)))))))))))



(defn rename-lookup [x env] (lookup-cont x env (fn [x] x)))
  
(defn fill-list [x n]
   (if (= n 0)
       '()
       (conj (fill-list x (- n 1)) x)))

(defn diff-list [L1 L2] (seq (difference (set L1) (set L2))))

(defn append
  ([L1 L2]
   (reverse (into '() (concat L1 L2))))
  ([L1 L2 & Ls]
   (reduce append L1 (cons L2 Ls))))

; for checker.clj

(defn third [lst] (first (rest (rest lst))))

(defn fourth [lst] (first (rest (rest (rest lst)))))

(defn fifth [lst] (first (rest (rest (rest (rest lst))))))

(defn sixth [lst] (first (rest (rest (rest (rest (rest lst)))))))

; for genIR for now

(defn member? [x xs]
  (and (some (fn [y] (= y x)) xs) true))


(defn unionList [L1 L2]
  (cond (empty? L1) L2
        (member? (first L1) L2) (unionList (rest L1) L2)
        :else (conj (unionList (rest L1) L2) (first L1))))

(defn find-first
  "Returns the first item in `coll` satisfying `pred`, else nil."
  [pred coll]
  (reduce
   (fn [_ x]
     (when (pred x)
       (reduced x)))
   nil
   coll))

(defn reduce-indexed
  "Like [[reduce-kv]] but the key is the index of the value in `coll`"
  [f init coll]
  (transduce
   (map-indexed vector)
   (completing (partial apply f))
   init
   coll))
