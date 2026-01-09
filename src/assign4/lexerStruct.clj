(ns assign4.lexerStruct)

(defn make-empty-token [lexeme name] (list 'token lexeme name))

(defn make-value-token [lexeme name f] (list 'token lexeme name (f lexeme)))

(defn make-ignore [lexeme] false)

(defn make-comment [lexeme] false)

(defn make-let-tok [lexeme] (make-empty-token lexeme 'LET))

(defn make-in-tok [lexeme] (make-empty-token lexeme 'IN))

(defn make-case-tok [lexeme] (make-empty-token lexeme 'CASE))

(defn make-of-tok [lexeme] (make-empty-token lexeme 'OF))

(defn make-if-tok [lexeme] (make-empty-token lexeme 'IF))

(defn make-then-tok [lexeme] (make-empty-token lexeme 'THEN))

(defn make-else-tok [lexeme] (make-empty-token lexeme 'ELSE))

(defn make-true-tok [lexeme] (make-value-token lexeme 'BOOL (fn [lexeme] true))) 

(defn make-false-tok [lexeme] (make-value-token lexeme 'BOOL (fn [lexeme] false)))

(defn make-error-tok [lexeme] (make-empty-token lexeme 'ERROR))

(defn make-data-tok [lexeme] (make-empty-token lexeme 'DATA))

(defn make-boolean-tok [lexeme] (make-empty-token lexeme 'boolean))

(defn make-integer-tok [lexeme] (make-empty-token lexeme 'integer))

(defn make-double-tok [lexeme] (make-empty-token lexeme 'double))

(defn make-string-tok [lexeme] (make-empty-token lexeme 'string))

(defn make-equal-tok [lexeme] (make-empty-token lexeme 'EQ))

(defn make-comma-tok [lexeme] (make-empty-token lexeme 'COMMA))

(defn make-plus-tok [lexeme] (make-empty-token lexeme 'PLUS))

(defn make-minus-tok [lexeme] (make-empty-token lexeme 'MINUS))

(defn make-star-tok [lexeme] (make-empty-token lexeme 'STAR))

(defn make-slash-tok [lexeme] (make-empty-token lexeme 'SLASH))

(defn make-equal2-tok [lexeme] (make-empty-token lexeme 'EQ2))

(defn make-notEqual-tok [lexeme] (make-empty-token lexeme 'NEQ))

(defn make-leq-tok [lexeme] (make-empty-token lexeme 'LEQ))

(defn make-less-tok [lexeme] (make-empty-token lexeme 'LESS))

(defn make-geq-tok [lexeme] (make-empty-token lexeme 'GEQ))

(defn make-greater-tok [lexeme] (make-empty-token lexeme 'GREAT))

(defn make-plusDouble-tok [lexeme] (make-empty-token lexeme 'PLUSD))

(defn make-minusDouble-tok [lexeme] (make-empty-token lexeme 'MINUSD))

(defn make-timeDouble-tok [lexeme] (make-empty-token lexeme 'TIMESD))

(defn make-divideDouble-tok [lexeme] (make-empty-token lexeme 'DIVIDED))

(defn make-equal2Double-tok [lexeme] (make-empty-token lexeme 'EQ2D))

(defn make-notEqualDouble-tok [lexeme] (make-empty-token lexeme 'NEQD))

(defn make-leqDouble-tok [lexeme] (make-empty-token lexeme 'LEQD))

(defn make-lessDouble-tok [lexeme] (make-empty-token lexeme 'LESSD))

(defn make-geqDouble-tok [lexeme] (make-empty-token lexeme 'GEQD))

(defn make-greaterDouble-tok [lexeme] (make-empty-token lexeme 'GREATD))

(defn make-lambda-tok [lexeme] (make-empty-token lexeme 'LAM))

(defn make-arrow-tok [lexeme] (make-empty-token lexeme 'ARROW))

(defn make-and1-tok [lexeme] (make-empty-token lexeme 'AND1))

(defn make-or1-tok [lexeme] (make-empty-token lexeme 'OR1))

(defn make-and2-tok [lexeme] (make-empty-token lexeme 'AND2))

(defn make-or2-tok [lexeme] (make-empty-token lexeme 'OR2))

(defn make-op-tok [lexeme] (make-empty-token lexeme 'OP))

(defn make-cp-tok [lexeme] (make-empty-token lexeme 'CP))

(defn make-semi-tok [lexeme] (make-empty-token lexeme 'SEMI))

(defn make-ob-tok [lexeme] (make-empty-token lexeme 'OB))

(defn make-cb-tok [lexeme] (make-empty-token lexeme 'CB))

(defn make-oc-tok [lexeme] (make-empty-token lexeme 'OC))

(defn make-cc-tok [lexeme] (make-empty-token lexeme 'CC))

(defn make-colon2-tok [lexeme] (make-empty-token lexeme 'COLON2))

(defn make-colon-tok [lexeme] (make-empty-token lexeme 'COLON))

(defn make-id-tok [lexeme] (make-value-token lexeme 'ID (fn [lexeme] (symbol lexeme))))

(defn make-intConst-tok [lexeme] (make-value-token lexeme 'INT (fn [lexeme] (read-string lexeme))))

(defn make-strConst-tok [lexeme] (make-value-token lexeme 'STR (fn [lexeme] (subs lexeme 1 (- (count lexeme) 1)))))

(defn make-doubleConst-tok [lexeme] (make-value-token lexeme 'DBL (fn [lexeme] (read-string lexeme))))

; token predicate and selectors

(defn token? [a] (and (list? a) (= (first a) 'token)))

(defn token-lexeme [t] (nth t 1))

(defn token-name [t] (nth t 2))

(def token-value last)

