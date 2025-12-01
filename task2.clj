;; 2. Численное интегрирование
;; Общее условие:
;; Реализовать функцию (оператор), принимающую аргументом функцию от одной переменной f и
;; возвращающую функцию одной переменной, вычисляющую (численно) выражение:

;; Можно использовать метод трапеций с постоянным шагом.
;; При оптимизации исходить из того, что полученная первообразная будет использоваться для
;; построения графика (т.е. вызываться многократно в разных точках)

;; 2.1. Оптимизируйте функцию с помощью мемоизации
;; 2.2. Оптимизируйте функцию с помощью бесконечной последовательности частичных решений


(ns main
  (:require [clojure.test :refer [deftest is run-tests testing run-all-tests report]]))

; Base method


(defn trapezoid-integral
  "Возвращает функцию, вычисляющую интеграл от 0 до x методом трапеций."
  [f h]
  (fn [x]
    (let [n (int (/ x h))
          xs (map #(* h %) (range (inc n)))
          ys (map f xs)]
      (* h 0.5 (+ (first ys)
                  (* 2 (reduce + (butlast (rest ys))))
                  (last ys))))))

; Memoization

(defn trap-integral-memo [f h] (memoize (trapezoid-integral f h)))

(def mem (trap-integral-memo identity 0.1))

(time (mem 20))

(def trap (trapezoid-integral #(identity %) 0.1))

(time(trap 20))


(defn memoized-integral
  "Интеграл методом трапеций с мемоизацией."
  [f h]
  (let [step-fn (memoize
                 (fn step [n]
                   (if (zero? n)
                     0.0
                     (+ (step (dec n))
                        (* 0.5 h
                           (+ (f (* h (dec n)))
                              (f (* h n))))))))]
    (fn [x]
      (let [n (int (/ x h))]
        (step-fn n)))))

(def mem2 (memoized-integral identity 0.1))

(time (mem2 20))


;; Lazy sequence

(defn lazy-integral
  [f h]
  (let [areas (map (fn [n]
                     (* 0.5 h (+ (f (* n h)) (f (* (inc n) h)))))
                   (iterate inc 0))]

    (reductions + 0.0 areas)))

(defn lazy-integral-fn

  [f h]
  (let [partials (lazy-integral f h)]
    (fn [x]
      (nth partials (int (/ x h))))))

; _________________________UNIT-TESTS______________________________ ;

(def tolerance 1e-3)

(defn approx=
  "Сравнивает два числа с допустимой погрешностью."
  [a b]
  (< (Math/abs (- a b)) tolerance))

;; Base method

(deftest test-trapezoid-integral
  (testing "Интеграл линейной функции f(x)=x"
    (let [f identity
          h 0.1
          integral (trapezoid-integral f h)]
      (is (approx= (integral 0) 0))
      (is (approx= (integral 1.0) 0.5))
      (is (approx= (integral 2.0) 2.0))
      (is (approx= (integral 3.0) 4.5))))

  (testing "Интеграл квадратичной функции f(x)=x^2"
    (let [f #(* % %)
          h 0.01
          integral (trapezoid-integral f h)]
      (is (approx= (integral 1.0) (/ 1.0 3.0)))
      (is (approx= (integral 2.0) (/ 8.0 3.0))))))

;; Memoized method

(deftest test-memoized-integral
  (testing "Корректность вычислений и кеширование"
    (let [calls (atom 0)
          f (fn [x] (swap! calls inc) x)
          h 0.5
          integral (memoized-integral f h)]
      (is (approx= (integral 2.0) 2.0))
      (let [first-calls @calls]
        (is (approx= (integral 2.0) 2.0))
        (is (= first-calls @calls))
        (integral 3.0)
        (is (> @calls first-calls))))))

;; Lazy sequence

(deftest test-lazy-integral
  (testing "Ленивая последовательность интегралов функции f(x)=x"
    (let [f identity
          h 1.0
          partials (lazy-integral f h)]
      (is (approx= (nth partials 0) 0.0))
      (is (approx= (nth partials 1) 0.5))
      (is (approx= (nth partials 2) 2.0))
      (is (approx= (nth partials 3) 4.5))))

;; Lazy integral fn

(deftest test-lazy-integral-fn
  (testing "Функция возвращает корректные значения для f(x)=x"
    (let [f identity
          h 0.1
          integral (lazy-integral-fn f h)]
      (is (approx= (integral 1.0) 0.5))
      (is (approx= (integral 2.0) 2.0))
      (is (approx= (integral 3.0) 4.5))))

  (testing "lazy-integral-fn эквивалентна base методу"
    (let [f #(* % %)
          h 0.01
          base (trapezoid-integral f h)
          lazy (lazy-integral-fn f h)]
      (doseq [x [0.5 1.0 2.0]]
        (is (approx= (base x) (lazy x)))))))

;; sin()

(deftest test-sin-integral
  (testing "Интеграл sin(x) от 0 до π равен 2"
    (let [f #(Math/sin %)
          h 0.01
          base (trapezoid-integral f h)
          memo (memoized-integral f h)
          lazy (lazy-integral-fn f h)]
      (doseq [integral [base memo lazy]]
        (is (approx= (integral Math/PI) 2.0))))))


(deftest test-performance-comparison
  (testing "Сравнение производительности base, memoized и lazy версий"
    (let [f #(Math/sin %)
          h 0.1
          x-values (map #(* Math/PI (/ % 100.0)) (range 1 101))
          base-integral (trapezoid-integral f h)
          memo-integral (memoized-integral f h)
          lazy-integral (lazy-integral-fn f h)]

      (defn elapsed-ms [f]
        (let [start (System/nanoTime)]
          (doseq [x x-values] (f x))
          (/ (- (System/nanoTime) start) 1e6)))

      ;; Cold run - first pass
      (let [t-base-cold (elapsed-ms base-integral)
            t-memo-cold (elapsed-ms memo-integral)
            t-lazy-cold (elapsed-ms lazy-integral)]

        ;; Warm run - second pass (using cache)
        (let [t-base-warm (elapsed-ms base-integral)
              t-memo-warm (elapsed-ms memo-integral)
              t-lazy-warm (elapsed-ms lazy-integral)]

          (println "\n  Benchmark results (ms):")
          (println "  Cold Run:")
          (println "    Base:      " t-base-cold)
          (println "    Memoized:  " t-memo-cold)
          (println "    Lazy:      " t-lazy-cold)
          (println "  Warm Run (with cache):")
          (println "    Base:      " t-base-warm)
          (println "    Memoized:  " t-memo-warm)
          (println "    Lazy:      " t-lazy-warm)
          (println "  Speedup:")
          (println "    Memoized:  " (format "%.2fx" (/ t-memo-cold t-memo-warm)))
          (println "    Lazy:      " (format "%.2fx" (/ t-lazy-cold t-lazy-warm)))

          ;; Verify memoization works
          (is (> t-memo-cold t-memo-warm))
          (is (> t-lazy-cold t-lazy-warm))
          (is (< t-memo-warm t-base-warm))
          (is (< t-lazy-warm t-base-warm)))))))


(run-tests 'main)
