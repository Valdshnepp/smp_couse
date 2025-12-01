(ns task4-test
  (:require [clojure.test :refer :all]
            [task4 :refer :all]))

(deftest test-constructors
  (testing "Variable constructor"
    (is (= [:var "x"] (variable "x")))
    (is (thrown? IllegalArgumentException (variable 123))))
  
  (testing "Constant constructor"
    (is (= true (constant true)))
    (is (= false (constant false)))
    (is (thrown? IllegalArgumentException (constant 1))))
  
  (testing "Not expression"
    (is (= [:op :not [:var "x"]] (not-expr (variable "x")))))
  
  (testing "And expression"
    (is (= [:op :and [[:var "x"] [:var "y"]]] (and-expr (variable "x") (variable "y"))))
    (is (= true (and-expr))))
  
  (testing "Or expression"
    (is (= [:op :or [[:var "x"] [:var "y"]]] (or-expr (variable "x") (variable "y"))))
    (is (= false (or-expr))))
  
  (testing "Implication expression"
    (is (= [:op :impl [:var "x"] [:var "y"]] (impl-expr (variable "x") (variable "y")))))
  
  (testing "XOR expression"
    (is (= [:op :xor [:var "x"] [:var "y"]] (xor-expr (variable "x") (variable "y")))))
  
  (testing "NOR expression"
    (is (= [:op :nor [:var "x"] [:var "y"]] (nor-expr (variable "x") (variable "y"))))))

(deftest test-evaluation
  (testing "Evaluate constants"
    (is (= true (evaluate true {})))
    (is (= false (evaluate false {}))))
  
  (testing "Evaluate variables"
    (is (= true (evaluate (variable "x") {"x" true})))
    (is (= false (evaluate (variable "x") {"x" false})))
    (is (thrown? IllegalArgumentException (evaluate (variable "x") {}))))
  
  (testing "Evaluate NOT"
    (is (= false (evaluate (not-expr (variable "x")) {"x" true})))
    (is (= true (evaluate (not-expr (variable "x")) {"x" false})))
    (is (= true (evaluate (not-expr false) {})))
    (is (= false (evaluate (not-expr true) {}))))
  
  (testing "Evaluate AND"
    (is (= true (evaluate (and-expr (variable "x") (variable "y")) {"x" true "y" true})))
    (is (= false (evaluate (and-expr (variable "x") (variable "y")) {"x" true "y" false})))
    (is (= false (evaluate (and-expr (variable "x") (variable "y")) {"x" false "y" true})))
    (is (= false (evaluate (and-expr (variable "x") (variable "y")) {"x" false "y" false}))))
  
  (testing "Evaluate OR"
    (is (= true (evaluate (or-expr (variable "x") (variable "y")) {"x" true "y" false})))
    (is (= true (evaluate (or-expr (variable "x") (variable "y")) {"x" false "y" true})))
    (is (= true (evaluate (or-expr (variable "x") (variable "y")) {"x" true "y" true})))
    (is (= false (evaluate (or-expr (variable "x") (variable "y")) {"x" false "y" false}))))
  
  (testing "Evaluate implication"
    (is (= true (evaluate (impl-expr (variable "x") (variable "y")) {"x" false "y" true})))
    (is (= true (evaluate (impl-expr (variable "x") (variable "y")) {"x" false "y" false})))
    (is (= true (evaluate (impl-expr (variable "x") (variable "y")) {"x" true "y" true})))
    (is (= false (evaluate (impl-expr (variable "x") (variable "y")) {"x" true "y" false}))))
  
  (testing "Evaluate XOR"
    (is (= true (evaluate (xor-expr (variable "x") (variable "y")) {"x" true "y" false})))
    (is (= true (evaluate (xor-expr (variable "x") (variable "y")) {"x" false "y" true})))
    (is (= false (evaluate (xor-expr (variable "x") (variable "y")) {"x" true "y" true})))
    (is (= false (evaluate (xor-expr (variable "x") (variable "y")) {"x" false "y" false}))))
  
  (testing "Evaluate NOR"
    (is (= true (evaluate (nor-expr (variable "x") (variable "y")) {"x" false "y" false})))
    (is (= false (evaluate (nor-expr (variable "x") (variable "y")) {"x" true "y" false})))
    (is (= false (evaluate (nor-expr (variable "x") (variable "y")) {"x" false "y" true})))
    (is (= false (evaluate (nor-expr (variable "x") (variable "y")) {"x" true "y" true}))))

(deftest test-substitution
  (testing "Substitute variable"
    (is (= true (substitute (variable "x") "x" true)))
    (is (= (variable "y") (substitute (variable "y") "x" true)))
    (is (= [:op :and [true [:var "y"]]] (substitute (and-expr (variable "x") (variable "y")) "x" true)))
    (is (= [:op :or [[:var "x"] false]] (substitute (or-expr (variable "x") (variable "y")) "y" false))))
  
  (testing "Substitute in nested expressions"
    (let [expr (and-expr (variable "x") (or-expr (variable "y") (variable "z")))]
      (is (= [:op :and [true [:op :or [[:var "y"] [:var "z"]]]]]
             (substitute expr "x" true))))))

(deftest test-dnf-conversion
  (testing "Constants in DNF"
    (is (= true (to-dnf true)))
    (is (= false (to-dnf false))))
  
  (testing "Variables in DNF"
    (is (= [:var "x"] (to-dnf (variable "x")))))
  
  (testing "NOT in DNF"
    (is (= false (to-dnf (not-expr true))))
    (is (= true (to-dnf (not-expr false))))
    (is (= [:var "x"] (to-dnf (not-expr (not-expr (variable "x")))))))
    (is (= [:op :not [:var "x"]] (to-dnf (not-expr (variable "x"))))))
  
  (testing "AND in DNF"
    (is (= [:var "x"] (to-dnf (and-expr true (variable "x")))))
    (is (= false (to-dnf (and-expr false (variable "x")))))
    (is (= [:op :and [[:var "x"] [:var "y"]]] (to-dnf (and-expr (variable "x") (variable "y"))))))
  
  (testing "OR in DNF"
    (is (= [:var "x"] (to-dnf (or-expr false (variable "x")))))
    (is (= true (to-dnf (or-expr true (variable "x")))))
    (is (= [:op :or [[:var "x"] [:var "y"]]] (to-dnf (or-expr (variable "x") (variable "y"))))))
  
  (testing "Implication to DNF"
    (let [result (to-dnf (impl-expr (variable "x") (variable "y")))]
      (is (= [:op :or [[:op :not [:var "x"]] [:var "y"]]] result))))
  
  (testing "XOR to DNF"
    (let [result (to-dnf (xor-expr (variable "x") (variable "y")))]
      (is (or (= [:op :or [[:op :and [[:var "x"] [:op :not [:var "y"]]]]
                             [:op :and [[:op :not [:var "x"]] [:var "y"]]]]] result)
              (= [:op :or [[:op :and [[:op :not [:var "x"]] [:var "y"]]]
                             [:op :and [[:var "x"] [:op :not [:var "y"]]]]]] result)))))
  
  (testing "NOR to DNF"
    (let [result (to-dnf (nor-expr (variable "x") (variable "y")))]
      (is (= [:op :and [[:op :not [:var "x"]] [:op :not [:var "y"]]]] result))))
  
  (testing "Distribution: AND over OR"
    (let [result (to-dnf (and-expr (variable "x") (or-expr (variable "y") (variable "z"))))]
      (is (= :or (second result)))
      (let [args (nth result 2)]
        (is (= 2 (count args)))
        (is (every? #(and (vector? %)
                          (= :op (first %))
                          (= :and (second %))) args))))))

(deftest test-substitute-to-dnf
  (testing "Substitute and convert to DNF"
    (let [result (substitute-to-dnf (impl-expr (variable "x") (variable "y")) "x" true)]
      (is (= [:var "y"] result)))
    
    (let [result (substitute-to-dnf (impl-expr (variable "x") (variable "y")) "x" false)]
      (is (= true result))))
  
  (testing "Substitute multiple variables"
    (let [expr (and-expr (variable "x") (variable "y"))
          result1 (substitute-to-dnf expr "x" true)
          result2 (substitute-to-dnf result1 "y" false)]
        (is (= false result2)))))


(deftest test-extensibility
  (testing "New operations can be added"
    (let [xor-expr-val (xor-expr (variable "x") (variable "y"))
          nor-expr-val (nor-expr (variable "x") (variable "y"))]
      (is (not (nil? xor-expr-val)))
      (is (not (nil? nor-expr-val)))
      (is (= true (evaluate xor-expr-val {"x" true "y" false})))
      (is (= true (evaluate nor-expr-val {"x" false "y" false}))))))

(deftest test-correctness
  (testing "DNF correctness: verify by evaluation"
    (let [expr (impl-expr (variable "x") (variable "y"))
          dnf-expr (to-dnf expr)
          test-cases [{"x" true "y" true}
                      {"x" true "y" false}
                      {"x" false "y" true}
                      {"x" false "y" false}]]
      (doseq [bindings test-cases]
        (is (= (evaluate expr bindings)
               (evaluate dnf-expr bindings))
            (str "DNF conversion failed for bindings: " bindings)))))
  
  (testing "Substitute-to-DNF correctness"
    (let [expr (and-expr (variable "x") (or-expr (variable "y") (variable "z")))]
      (let [result (substitute-to-dnf expr "x" true)
            dnf-original (to-dnf expr)]
        (doseq [y-val [true false]
                z-val [true false]]
          (let [bindings {"x" true "y" y-val "z" z-val}]
            (is (= (evaluate dnf-original bindings)
                   (evaluate result {"y" y-val "z" z-val}))
                (str "Substitute-to-DNF failed for y=" y-val ", z=" z-val))))))))

(comment
  (run-tests 'task4-test)
)

