(ns task3-test
  (:require [clojure.test :refer :all]
            [task3 :refer :all]))

(deftest test-split-into-blocks
  (testing "Split into blocks"
    (is (= '((0 1 2) (3 4 5) (6 7 8) (9))
           (split-into-blocks (range 10) 3)))
    (is (= '((0 1) (2 3) (4 5) (6 7) (8 9))
           (split-into-blocks (range 10) 2)))
    (is (= '((0) (1) (2))
           (split-into-blocks (range 3) 1)))
    (is (= '((0 1 2 3 4))
           (split-into-blocks (range 5) 10)))
    (is (= '()
           (split-into-blocks '() 5)))))

(deftest test-parallel-filter-correctness
  (testing "Parallel filter produces same results as regular filter"
    (is (= (filter even? (range 100))
           (parallel-filter even? (range 100) 4)))
    (is (= (filter odd? (range 50))
           (parallel-filter odd? (range 50) 8)))
    (is (= (filter #(> % 10) (range 20))
           (parallel-filter #(> % 10) (range 20) 2))))
  
  (testing "Empty collection"
    (is (= (filter even? [])
           (parallel-filter even? [] 4)))
    (is (= '() (parallel-filter even? '() 4))))
  
  (testing "Single element"
    (is (= (filter even? [2])
           (parallel-filter even? [2] 4)))
    (is (= (filter odd? [1])
           (parallel-filter odd? [1] 4))))
  
  (testing "All elements pass filter"
    (is (= (range 10)
           (parallel-filter (constantly true) (range 10) 4))))
  
  (testing "No elements pass filter"
    (is (= '()
           (parallel-filter (constantly false) (range 10) 4))))
  
  (testing "Different thread counts"
    (let [data (range 100)
          pred even?]
      (is (= (filter pred data)
             (parallel-filter pred data 1)))
      (is (= (filter pred data)
             (parallel-filter pred data 4)))
      (is (= (filter pred data)
             (parallel-filter pred data 16))))))

(deftest test-parallel-filter-edge-cases
  (testing "Thread count larger than collection size"
    (is (= (filter even? (range 5))
           (parallel-filter even? (range 5) 100))))
  
  (testing "Thread count of 1"
    (is (= (filter even? (range 20))
           (parallel-filter even? (range 20) 1))))
  
  (testing "Large collection"
    (let [data (range 1000)
          pred #(zero? (mod % 3))]
      (is (= (filter pred data)
             (parallel-filter pred data 8)))))
  
  (testing "Complex predicate"
    (let [data (range 50)
          pred #(and (even? %) (> % 10) (< % 30))]
      (is (= (filter pred data)
             (parallel-filter pred data 4))))))

(deftest test-lazy-parallel-filter-correctness
  (testing "Lazy parallel filter produces same results as regular filter"
    (is (= (take 50 (filter even? (range 100)))
           (take 50 (lazy-parallel-filter even? (range 100) 4))))
    (is (= (take 20 (filter odd? (range 50)))
           (take 20 (lazy-parallel-filter odd? (range 50) 8)))))
  
  (testing "Infinite streams"
    (is (= (take 20 (filter even? (iterate inc 0)))
           (take 20 (lazy-parallel-filter even? (iterate inc 0) 4))))
    (is (= (take 30 (filter #(zero? (mod % 3)) (iterate inc 1)))
           (take 30 (lazy-parallel-filter #(zero? (mod % 3)) (iterate inc 1) 4)))))
  
  (testing "Empty collection"
    (is (= (take 10 (filter even? []))
           (take 10 (lazy-parallel-filter even? [] 4)))))
  
  (testing "Finite collection with take"
    (is (= (take 5 (filter even? (range 100)))
           (take 5 (lazy-parallel-filter even? (range 100) 4))))))

(deftest test-lazy-parallel-filter-laziness
  (testing "Lazy evaluation - only processes what's consumed"
    (let [call-count (atom 0)
          pred (fn [n]
                 (swap! call-count inc)
                 (even? n))
          result (lazy-parallel-filter pred (range 100) 4 10)]
      (reset! call-count 0)
      (let [first-10 (take 10 result)]
        (is (seq first-10))
        (is (>= @call-count 10))
        (is (<= @call-count 100)))))
  
  (testing "Can take from infinite stream without hanging"
    (let [result (lazy-parallel-filter even? (iterate inc 0) 4)]
      (is (= (take 5 result) [0 2 4 6 8]))
      (is (= (take 10 result) [0 2 4 6 8 10 12 14 16 18])))))

(deftest test-lazy-parallel-filter-custom-block-size
  (testing "Custom block size"
    (is (= (take 20 (filter even? (range 100)))
           (take 20 (lazy-parallel-filter even? (range 100) 4 5))))
    (is (= (take 30 (filter even? (iterate inc 0)))
           (take 30 (lazy-parallel-filter even? (iterate inc 0) 8 10)))))
  
  (testing "Small block size"
    (is (= (take 10 (filter even? (range 50)))
           (take 10 (lazy-parallel-filter even? (range 50) 4 1)))))
  
  (testing "Large block size"
    (is (= (take 20 (filter even? (range 100)))
           (take 20 (lazy-parallel-filter even? (range 100) 4 50))))))

(deftest test-both-filters-comparison
  (testing "Both filters produce same results for finite collections"
    (let [data (range 100)
          pred even?]
      (is (= (parallel-filter pred data 4)
             (doall (take 100 (lazy-parallel-filter pred data 4)))))))
  
  (testing "Both handle same predicates"
    (let [data (range 50)
          pred #(and (even? %) (> % 10))]
      (is (= (parallel-filter pred data 4)
             (doall (take 50 (lazy-parallel-filter pred data 4))))))))

(deftest test-parallel-filter-performance
  (testing "Parallel filter completes (basic smoke test)"
    (let [data (range 100)
          pred even?]
      (time
       (let [result (parallel-filter pred data 4)]
         (is (seq result))
         (is (= (count result) 50)))))))

(deftest test-lazy-parallel-filter-performance
  (testing "Lazy parallel filter completes (basic smoke test)"
    (let [pred even?]
      (time
       (let [result (take 50 (lazy-parallel-filter pred (range 100) 4))]
         (is (seq result))
         (is (= (count result) 50)))))))

(comment
  (run-tests 'task3-test))