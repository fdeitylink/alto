(ns assign4.machineAltoRuntime)


; alto data

(defn alto-cons [car cdr] (vector 'tuple-like "*Cons*" car cdr))

(def alto-empty-list (vector 'tuple-like "*EmptyList*"))

(def alto-unit (vector 'tuple-like "*Unit*"))

(defn is-tuple-like [a] (and (vector? a) (= (get a 0) 'tuple-like)))

(defn get-tuple [tl n] (get tl (+ n 2)))

(defn get-tuple-name [tl] (get tl 1))

(defn closure-object? [a] (and (vector? a) (= (get a 0) 'closure)))

(defn closure-label [c] (get c 1))

(defn closure-data [c] (get c 2))

(defn new-closure [label data] ['closure label data])

(defn update-name [tl name] (apply vector (conj (rest (rest (apply list tl))) name (first tl))))

(defn new-tuple [values] (apply vector (conj values "*anonymous*" 'tuple-like)))


  
(declare string-from-alto-data)


(defn string-from-alto-tuple [tl]
  (cond (= (count tl) 2) "" 
        (= (count tl) 3) (string-from-alto-data (get tl 2))
        :else
         (loop [i 2 result ""]
           (if (= i (- (count tl) 2))
               (str result 
                    (string-from-alto-data (get tl i)) ", " 
                    (string-from-alto-data (get tl (+ i 1))))
               (recur (+ i 1) (str result (string-from-alto-data (get tl i)) ", "))))))

(defn string-from-alto-list [al]
   (if (and (is-tuple-like al) (= (get-tuple-name al) "*Cons*"))
        (let [car-string (string-from-alto-data (get al 2))
              cdr (get al 3)]
          (if (= cdr alto-empty-list)
              car-string
              (str car-string ", " (string-from-alto-list cdr))))
       (throw (Exception. (str "In string-from-alto-list, encountered bad list " (str al))))))

(defn string-from-alto-data [data]
  (cond (= data alto-unit) "()"
        (= data alto-empty-list) "[]"
        (number? data) (str data)
        (= data true) "True"
        (= data false) "False"
        (string? data) (str "\"" data "\"")
        (is-tuple-like data) 
         (cond (= (get-tuple-name data) "*Cons*") (str "[" (string-from-alto-list data) "]")
               (= (get-tuple-name data) "*anonymous*") (str "(" (string-from-alto-tuple data) ")")
               :else (str (str (get-tuple-name data)) "(" (string-from-alto-tuple data) ")"))
        (closure-object? data) "<function>"
        :else (throw (Exception. (str "In string-from-alto-data, unexpected data " (str data))))))


(defn alto-print [data] 
  (do (print (string-from-alto-data data))
      alto-unit))

