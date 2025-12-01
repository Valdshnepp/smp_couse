;; 4. ДНФ (Disjunctive Normal Form)
;; По аналогии с задачей дифференцирования реализовать представление символьных булевых
;; выражений с операциями конъюнкции, дизъюнкции отрицания, импликации. Выражения могут
;; включать как булевы константы, так и переменные.
;; Реализовать подстановку значения переменной в выражение с его приведением к ДНФ.
;; Обеспечить расширяемость для новых операций (исключающее ИЛИ, стрелка Пирса и пр.)
;; Код должен быть покрыт тестами, API документирован.

(ns task4
  (:require [clojure.string :as str]))

;; ============================================================================
;; DATA REPRESENTATION
;; ============================================================================

;; Boolean expressions are represented as:
;; - Constants: true, false
;; - Variables: [:var "x"], [:var "y"], etc.
;; - Operations: [:op op-type args...]
;;   - [:op :not expr]
;;   - [:op :and expr1 expr2 ...]
;;   - [:op :or expr1 expr2 ...]
;;   - [:op :impl expr1 expr2]  ; implication: expr1 → expr2
;;   - [:op :xor expr1 expr2]   ; exclusive OR
;;   - [:op :nor expr1 expr2]   ; Pierce arrow (NOR)

;; ============================================================================
;; CONSTRUCTORS
;; ============================================================================

(defn constant
  "Creates a boolean constant expression.
   
   Example:
   (constant true)  => true
   (constant false) => false"
  [value]
  (if (boolean? value)
    value
    (throw (IllegalArgumentException. "Constant must be a boolean"))))

(defn variable
  "Creates a variable expression.
   
   Example:
   (variable 'x') => [:var 'x']"
  [name]
  (if (string? name)
    [:var name]
    (throw (IllegalArgumentException. "Variable name must be a string"))))

(defn not-expr
  "Creates a negation expression (NOT).
   
   Example:
   (not-expr (variable 'x')) => [:op :not [:var 'x']]"
  [expr]
  [:op :not expr])

(defn and-expr
  "Creates a conjunction expression (AND).
   
   Example:
   (and-expr (variable 'x') (variable 'y')) => [:op :and [:var 'x'] [:var 'y']]
  "
  [& exprs]
  (if (empty? exprs)
    true
    [:op :and (vec exprs)]))

(defn or-expr
  "Creates a disjunction expression (OR).
   
   Example:
   (or-expr (variable 'x') (variable 'y')) => [:op :or [:var 'x'] [:var 'y']]
  "
  [& exprs]
  (if (empty? exprs)
    false
    [:op :or (vec exprs)]))

(defn impl-expr
  "Creates an implication expression (IMPLIES).
   
   Example:
   (impl-expr (variable 'x') (variable 'y')) => [:op :impl [:var 'x'] [:var 'y']]"
  [expr1 expr2]
  [:op :impl expr1 expr2])

;; ============================================================================

(defn xor-expr
  "Creates an exclusive OR expression (XOR).
   
   Example:
   (xor-expr (variable 'x') (variable 'y')) => [:op :xor [:var 'x'] [:var 'y']]"
  [expr1 expr2]
  [:op :xor expr1 expr2])

(defn nor-expr
  "Creates a Pierce arrow expression (NOR).
   
   Example:
   (nor-expr (variable 'x') (variable 'y')) => [:op :nor [:var 'x'] [:var 'y']]"
  [expr1 expr2]
  [:op :nor expr1 expr2])

;; ============================================================================
;; EVALUATION
;; ============================================================================

;; Forward declaration for multimethod
(declare evaluate-op)

(defn evaluate
  "Evaluates a boolean expression with given variable bindings.
   
   Parameters:
   - expr: The boolean expression to evaluate
   - bindings: A map of variable names to boolean values
   
   Returns: true or false
   
   Example:
   (evaluate (variable 'x') {'x' true}) => true
   (evaluate (and-expr (variable 'x') (variable 'y')) {'x' true 'y' false}) => false
   "
  [expr bindings]
  (cond
    ;; Constants
    (boolean? expr) expr
    ;; Variables
    (and (vector? expr) (= (first expr) :var))
    (if (contains? bindings (second expr))
      (get bindings (second expr))
      (throw (IllegalArgumentException. (str "Variable " (second expr) " not bound"))))
    ;; Operations
    (and (vector? expr) (= (first expr) :op))
    (let [op-type (second expr)
          args (if (contains? #{:impl :xor :nor} op-type)
                 ;; Binary operations
                 [(nth expr 2) (nth expr 3)]
                 ;; N-ary operations
                 (nth expr 2))]
      (evaluate-op op-type args bindings))
    :else
    (throw (IllegalArgumentException. (str "Invalid expression: " expr)))))

(defmulti evaluate-op
  "Multimethod for evaluating operations."
  (fn [op-type args bindings] op-type))

(defmethod evaluate-op :not [_ args bindings]
  (not (evaluate args bindings)))

(defmethod evaluate-op :and [_ args bindings]
  (if (vector? args)
    (every? true? (map #(evaluate % bindings) args))
    (evaluate args bindings)))

(defmethod evaluate-op :or [_ args bindings]
  (if (vector? args)
    (boolean (some true? (map #(evaluate % bindings) args)))
    (evaluate args bindings)))

(defmethod evaluate-op :impl [_ args bindings]
  (let [expr1 (first args)
        expr2 (second args)]
    (or (not (evaluate expr1 bindings))
        (evaluate expr2 bindings))))

(defmethod evaluate-op :xor [_ args bindings]
  (let [expr1 (first args)
        expr2 (second args)
        val1 (evaluate expr1 bindings)
        val2 (evaluate expr2 bindings)]
    (not= val1 val2)))

(defmethod evaluate-op :nor [_ args bindings]
  (let [expr1 (first args)
        expr2 (second args)
        val1 (evaluate expr1 bindings)
        val2 (evaluate expr2 bindings)]
    (not (or val1 val2))))

(defmethod evaluate-op :default [op-type _args _bindings]
  (throw (IllegalArgumentException. (str "Unknown operation: " op-type))))

;; ============================================================================
;; SUBSTITUTION
;; ============================================================================

(defn substitute
  "Substitutes a variable with a value in an expression.
   
   Parameters:
   - expr: The boolean expression
   - var-name: Name of the variable to substitute
   - value: Boolean value to substitute (true or false)
   
   Returns: Expression with variable substituted
   
   Example:
   (substitute (and-expr (variable 'x') (variable 'y')) 'x' true)
   => (and-expr true (variable 'y'))"
  [expr var-name value]
  (cond
    ;; Constants
    (boolean? expr) expr
    ;; Variables
    (and (vector? expr) (= (first expr) :var))
    (if (= (second expr) var-name)
      value
      expr)
    ;; Operations
    (and (vector? expr) (= (first expr) :op))
    (let [op-type (second expr)]
      (if (contains? #{:impl :xor :nor} op-type)
        ;; Binary operations
        [:op op-type (substitute (nth expr 2) var-name value) (substitute (nth expr 3) var-name value)]
        ;; N-ary operations
        (let [args (nth expr 2)]
          (if (vector? args)
            [:op op-type (vec (map #(substitute % var-name value) args))]
            [:op op-type (substitute args var-name value)]))))
    :else
    (throw (IllegalArgumentException. (str "Invalid expression: " expr)))))

;; ============================================================================
;; CONVERSION TO DNF
;; ============================================================================

;; DNF (Disjunctive Normal Form): A disjunction of conjunctions
;; Example: (x ∧ y) ∨ (¬x ∧ z) ∨ (y ∧ z)

(declare distribute-and)

(defmulti to-dnf
  "Converts a boolean expression to Disjunctive Normal Form.
   
   Returns: Expression in DNF format
   
   Example:
   (to-dnf (impl-expr (variable \"x\") (variable \"y\")))
   => (or-expr (not-expr (variable \"x\")) (variable \"y\"))"
  (fn [expr] (cond
               (boolean? expr) :constant
               (and (vector? expr) (= (first expr) :var)) :variable
               (and (vector? expr) (= (first expr) :op)) (second expr)
               :else :unknown)))

(defmethod to-dnf :constant [expr] expr)

(defmethod to-dnf :variable [expr] expr)

(defmethod to-dnf :not [expr]
  (let [arg (nth expr 2)]
    (cond
      ;; ¬true = false
      (= arg true) false
      ;; ¬false = true
      (= arg false) true
      ;; ¬¬x = x (double negation)
      (and (vector? arg) (= (first arg) :op) (= (second arg) :not))
      (to-dnf (nth arg 2))
      :else expr)))

(defmethod to-dnf :and [expr]
  (let [args (nth expr 2)
        dnf-args (map to-dnf (if (vector? args) args [args]))]
    (if (some false? dnf-args)
      false
      ;; Remove true values from conjunction and deduplicate identical arguments
      (let [filtered-args (remove true? dnf-args)
            ;; remove duplicate arguments
            deduplicated-args (distinct filtered-args)]
        (cond
          (empty? deduplicated-args) true
          (= (count deduplicated-args) 1) (first deduplicated-args)
          ;; If any argument is an OR, apply distribution
          (some #(and (vector? %) (= (first %) :op) (= (second %) :or)) deduplicated-args)
          (distribute-and deduplicated-args)
          :else [:op :and (vec deduplicated-args)])))))

(defmethod to-dnf :or [expr]
  (let [args (nth expr 2)
        dnf-args (map to-dnf (if (vector? args) args [args]))]
    (if (some true? dnf-args)
      true
      (let [filtered-args (remove false? dnf-args)]
        (cond
          (empty? filtered-args) false
          (= (count filtered-args) 1) (first filtered-args)
          :else [:op :or (vec filtered-args)])))))

(defmethod to-dnf :impl [expr]
  ;; Implication: x → y = ¬x ∨ y
  (let [expr1 (nth expr 2)
        expr2 (nth expr 3)]
    (to-dnf (or-expr (not-expr expr1) expr2))))

(defmethod to-dnf :xor [expr]
  ;; XOR: x ⊕ y = (x ∧ ¬y) ∨ (¬x ∧ y)
  (let [expr1 (nth expr 2)
        expr2 (nth expr 3)]
    (to-dnf (or-expr (and-expr expr1 (not-expr expr2))
                     (and-expr (not-expr expr1) expr2)))))

(defmethod to-dnf :nor [expr]
  ;; NOR: x ↓ y = ¬x ∧ ¬y
  (let [expr1 (nth expr 2)
        expr2 (nth expr 3)]
    (to-dnf (and-expr (not-expr expr1) (not-expr expr2)))))

(defmethod to-dnf :unknown [expr]
  (throw (IllegalArgumentException. (str "Unknown expression type: " expr))))

(defn distribute-and
  "Distributes AND over OR in a list of expressions.
   
   Example: (x ∧ (y ∨ z)) = (x ∧ y) ∨ (x ∧ z)"
  [args]
  (let [or-exprs (filter #(and (vector? %) (= (first %) :op) (= (second %) :or)) args)
        and-exprs (remove #(and (vector? %) (= (first %) :op) (= (second %) :or)) args)]
    (if (empty? or-exprs)
      [:op :and (vec args)]
      (let [first-or (first or-exprs)
            or-args (nth first-or 2)
            rest-exprs (concat and-exprs (rest or-exprs))]
        (let [distributed (map (fn [or-arg]
                                 (apply and-expr (concat rest-exprs [or-arg])))
                               or-args)]
          (apply or-expr distributed))))))

;; ============================================================================
;; SUBSTITUTE AND CONVERT TO DNF
;; ============================================================================

(defn substitute-to-dnf
  "Substitutes a variable with a value and converts the result to DNF.
   
   Parameters:
   - expr: The boolean expression
   - var-name: Name of the variable to substitute
   - value: Boolean value to substitute (true or false)
   
   Returns: Expression in DNF after substitution
   
   Example:
   (substitute-to-dnf (impl-expr (variable 'x') (variable 'y')) 'x' true)
   => (variable 'y')"
  [expr var-name value]
  (to-dnf (substitute expr var-name value)))

;; ============================================================================
;; UTILITY FUNCTIONS
;; ============================================================================


(defn expr-to-string
  "Converts a boolean expression to a readable string representation.
   
   Example:
   (expr-to-string (and-expr (variable 'x') (variable 'y'))) => '(x ∧ y)'"
  [expr]
  (cond
    (boolean? expr) (str expr)
    (and (vector? expr) (= (first expr) :var))
    (second expr)
    (and (vector? expr) (= (first expr) :op))
    (let [op-type (second expr)]
      (case op-type
        :not (let [arg (nth expr 2)]
               (str "¬" (expr-to-string arg)))
        :and (let [args (nth expr 2)
                   arg-strs (map expr-to-string args)]
               (str "(" (str/join " ∧ " arg-strs) ")"))
        :or (let [args (nth expr 2)
                  arg-strs (map expr-to-string args)]
              (str "(" (str/join " ∨ " arg-strs) ")"))
        :impl (let [arg1 (nth expr 2)
                    arg2 (nth expr 3)]
                (str "(" (expr-to-string arg1) " → " (expr-to-string arg2) ")"))
        :xor (let [arg1 (nth expr 2)
                   arg2 (nth expr 3)]
               (str "(" (expr-to-string arg1) " ⊕ " (expr-to-string arg2) ")"))
        :nor (let [arg1 (nth expr 2)
                   arg2 (nth expr 3)]
               (str "(" (expr-to-string arg1) " ↓ " (expr-to-string arg2) ")"))
        ;; Default
        (let [args (nth expr 2)
              arg-strs (if (vector? args)
                         (map expr-to-string args)
                         [(expr-to-string args)])]
          (str "[" op-type " " (str/join " " arg-strs) "]"))))
    :else
    (str expr)))

;; ============================================================================
;; EXAMPLES
;; ============================================================================

(comment
  ;; Basic constructors
  (variable "x")
  (constant true)
  (constant false)
  (not-expr (variable "x"))
  (and-expr (variable "x") (variable "y"))
  (or-expr (variable "x") (variable "y"))
  (impl-expr (variable "x") (variable "y"))

  ;; Evaluation
  (evaluate (variable "x") {"x" true})
  (evaluate (and-expr (variable "x") (variable "y")) {"x" true "y" false})
  (evaluate (or-expr (variable "x") (variable "y")) {"x" true "y" false})
  (evaluate (impl-expr (variable "x") (variable "y")) {"x" false "y" true})
  (evaluate (not-expr (variable "x")) {"x" true})

  ;; Substitution
  (substitute (and-expr (variable "x") (variable "y")) "x" true)
  (substitute (or-expr (variable "x") (variable "y")) "x" false)

  ;; DNF conversion
  (to-dnf (impl-expr (variable "x") (variable "y")))
  (expr-to-string (to-dnf (impl-expr (variable "x") (variable "y"))))
  ;; => "(¬x ∨ y)"
  
  (to-dnf (and-expr (variable "x") (or-expr (variable "y") (variable "z"))))
  (expr-to-string (to-dnf (and-expr (variable "x") (or-expr (variable "y") (variable "z")))))
  ;; => "((x ∧ y) ∨ (x ∧ z))"
  
  (to-dnf (xor-expr (variable "x") (variable "y")))
  (expr-to-string (to-dnf (xor-expr (variable "x") (variable "y"))))
  ;; => "((x ∧ ¬y) ∨ (¬x ∧ y))"
  
  (to-dnf (nor-expr (variable "x") (variable "y")))
  (expr-to-string (to-dnf (nor-expr (variable "x") (variable "y"))))
  ;; => "(¬x ∧ ¬y)"
  
  (to-dnf (or-expr (and-expr (variable "x") (variable "y")) (and-expr (not-expr (variable "x")) (variable "z"))))
  (expr-to-string (to-dnf (or-expr (and-expr (variable "x") (variable "y")) (and-expr (not-expr (variable "x")) (variable "z")))))
  ;; => "((x ∧ y) ∨ (¬x ∧ z))"
  
  
  (to-dnf (impl-expr (and-expr (variable "x") (variable "y")) (variable "z")))
  (expr-to-string (to-dnf (impl-expr (and-expr (variable "x") (variable "y")) (variable "z"))))
  ;; => "(¬(x ∧ y) ∨ z)"
  
  (to-dnf (not-expr (and-expr (variable "x") (variable "y"))))
  (expr-to-string (to-dnf (not-expr (and-expr (variable "x") (variable "y")))))
  ;; => "¬(x ∧ y)"

  
  
  (substitute-to-dnf (impl-expr (variable "x") (variable "y")) "x" true)
  (substitute-to-dnf (impl-expr (variable "x") (variable "y")) "x" false)

  (evaluate (xor-expr (variable "x") (variable "y")) {"x" true "y" false})
  (evaluate (nor-expr (variable "x") (variable "y")) {"x" false "y" false})

  ;; Expression to string
  (expr-to-string (and-expr (variable "x") (variable "y")))
  (expr-to-string (or-expr (variable "x") (variable "y")))
  (expr-to-string (impl-expr (variable "x") (variable "y")))
  (expr-to-string (not-expr (variable "x")))

  (to-dnf (and-expr true (variable "x")))
  (to-dnf (or-expr false (variable "x")))
  (to-dnf (and-expr (variable "x") (not-expr (not-expr (variable "x"))))))
