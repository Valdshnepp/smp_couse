(ns task1)

;; Общее условие:
;; Задан набор символов и число n. Опишите функцию, которая возвращает список всех строк длины n,
;; состоящих из этих символов и не содержащих двух одинаковых символов, идущих подряд.
;; Пример:
;; Для символов 'а', 'b', 'c' и n=2 результат должен быть ("ab" "ac" "ba" "bc" "ca" "cb") с точностью до
;; перестановки.

;;#######################################################################################
;; 1.1. Решите задачу с помощью элементарных операций над последовательностями и рекурсии
;;#######################################################################################


;; task 1.1
(defn gen-str
  [N alph]
  (if (> N 1)
    (mixin alph (gen-str (dec N) alph))
    alph))

(defn mixin
  [alph lst]
  (if (> (count alph) 0)
    (concat (connect-check (first alph) lst) (mixin (rest alph) lst))
    (list)))

(defn connect-check
  [ch lst]
  (if (> (count lst) 0)
    (if (= ch (str (first (str (first lst)))))
      (concat "" (connect-check ch (rest lst)))
      (concat (list (str ch (first lst))) (connect-check ch (rest lst))))
    (list)))


(connect-check "a" (list "b" "c" "a"))

(connect-check "a" (list "ab" "cc" "ba"))

(mixin (list "a" "b") (list "1" "2" "a"))

(gen-str 0 (list "a" "b" "c"))


;;#################################################################################
;; 1.2. Перепишите программу 1.1. так, чтобы все рекурсивные вызовы были хвостовыми
;;#################################################################################

;; task 1.2
(defn gen-str1
  ([N alph] (gen-str1 N alph alph))
  ([N alph res]
   (if (> N 1)
     (recur (dec N) alph (concat (mixin1 alph res)))
     res)))

;; combine all literals with previous N-1 permutations
(defn mixin1
  ([alph lst] (mixin1 alph lst (list)))
  ([alph lst tmp]
   (if (> (count alph) 0)
     (recur (rest alph) lst (concat (connect-check1 (first alph) lst) tmp))
     tmp)))



;; combine specific literal with list of N-1 permutations
(defn connect-check1
  ([ch lst] (connect-check1 ch lst (list)))
  ([ch lst tmp]
   (if (> (count lst) 0)
     (if (= ch (str (first (str (first lst)))))
       (recur ch (rest lst) tmp)
       (recur ch (rest lst) (concat (list (str ch (first lst))) tmp)))
     tmp)))

(connect-check1 "a" (list "b" "c" "a"))

(mixin1 (list "a" "b") (list "1" "2"))

(gen-str1 2 (list "a" "b" "c"))


;;##################################################################################################
;; 1.3. Определить функции my-map и my-filter, аналогичные map (для одного списка) и filter, выразив
;; их через reduce и базовые операции над списками (cons, first, concat и т.п.) || без рекурсии
;;##################################################################################################

;; task 1.3

;;-------map----------
(defn my-map
  [f lst]
  (reduce (fn [res x] (concat res (list (f x)))) '() lst))

(my-map (fn [x] (* x x)) (list 1 2 3))

(map (fn [x] (* x x)) (list 1 2 3))

;test
(reduce (fn [acc x] (concat acc (list x))) (list) (list 1 2 3))

;;-----filter----------
(defn my-filter
  [f lst]
  (reduce (fn [res x] (concat res (if (f x) (list x) '()))) '() lst))

(filter (fn [n] (= 0 (mod n 3))) (range 0 21))
(my-filter (fn [n] (= 0 (mod n 3))) (range 0 21))

;;##################################################################################################
;; 1.4. Решите задачу с помощью элементарных операций над последовательностями и функционалов
;; map/reduce/filter
;;##################################################################################################

;; task 1.4
(defn gen-str2
  [N alph]
  (reduce
   (fn [buf _]
     (apply concat
            (map (fn [y]
                   (filter identity
                     (map (fn [x] (when (not= y (str (first x))) (str y x))) buf)))
                 alph)))
   alph
   (range (dec N))))

(gen-str2 3 (list "a" "b" "c"))