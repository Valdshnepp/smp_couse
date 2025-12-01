;; 3. Параллельная обработка последовательностей
;; 3.1. Реализуйте параллельный вариант filter (не обязательно ленивый) с помощью future.
;; Параллельная обработка должна производиться блоками по заданному числу элементов. Размер
;; блоков следует вычислять вручную, без использования готовых функций, таких как partition (для
;; разделения последовательности следует использовать take и drop). Продемонстрируйте прирост
;; производительности в сравнении с обычным фильтром.

(ns task3)

(.availableProcessors (Runtime/getRuntime))

(defn split-into-blocks
  [coll block-size]
  (loop [remaining coll
         blocks '()]
    (if (empty? remaining)
      (reverse blocks)
      (let [block (take block-size remaining)
            rest-coll (drop block-size remaining)]
        (recur rest-coll (cons block blocks))))))

(defn heavy-pred [n]
  (Thread/sleep 10)
  (even? n))

(defn parallel-filter
  [pred coll thread-count]
  (let [coll-size (count coll)
        block-size (max 1 (int (Math/ceil (/ coll-size thread-count))))
        blocks (split-into-blocks coll block-size)
        futures (doall (map (fn [block]
                              (future (doall (filter pred block))))
                            blocks))
        results (doall (map deref futures))]
    (apply concat results)))

(time 
 (let [_ (doall (parallel-filter heavy-pred (doall (range 1 10000)) 10))] nil))


(defn demonstrate-performance
  "Demonstrates performance improvement of parallel-filter vs regular filter."
  []
  (let [test-data (doall (range 1 160))
        predicate heavy-pred
        thread-count 16
        start-regular (System/nanoTime)
        regular-result (doall (filter predicate test-data))
        regular-count (count regular-result)
        elapsed-regular (/ (- (System/nanoTime) start-regular) 1000000.0)

        start-parallel (System/nanoTime)
        parallel-result (parallel-filter predicate test-data thread-count)
        parallel-count (count parallel-result)
        elapsed-parallel (/ (- (System/nanoTime) start-parallel) 1000000.0)

        speedup (/ elapsed-regular elapsed-parallel)
        calculated-block-size (max 1 (int (Math/ceil (/ (double (count test-data)) thread-count))))]

    (println "=== Performance Comparison ===")
    (println "Dataset size:" (count test-data))
    (println "Thread count:" thread-count)
    (println "Calculated block size:" calculated-block-size)
    (println "Results match:" (= regular-count parallel-count))
    (println "Regular filter time:" (format "%.2f ms" elapsed-regular))
    (println "Parallel filter time:" (format "%.2f ms" elapsed-parallel))
    (println "Speedup:" (format "%.2fx" speedup))
    (println "==============================")
    )) 

(demonstrate-performance)

(comment
  (split-into-blocks (range 10) 3)
  (split-into-blocks (range 11) 5)

  (parallel-filter even? (range 20) 4)
  
  (= (filter even? (range 100))
     (parallel-filter even? (range 100) 4))
  
)


;; 3.2. Реализуйте ленивый параллельный filter, который должен работать в
;; том числе с бесконечными потоками.

(defn lazy-parallel-filter
  ([pred coll thread-count]
   (lazy-parallel-filter pred coll thread-count 100))
  ([pred coll thread-count block-size]
   (letfn [(take-n-blocks [s n]
             (loop [remaining s
                    blocks []
                    i 0]
               (if (or (>= i n) (empty? remaining))
                 [blocks remaining]
                 (let [block (take block-size remaining)
                       next-remaining (drop block-size remaining)]
                   (if (seq block)
                     (recur next-remaining (conj blocks block) (inc i))
                     [blocks remaining])))))
           
           (process-blocks-lazy [s prefetched-futures]
             (lazy-seq
              (if (seq prefetched-futures)

                (let [results (deref (first prefetched-futures))]
                  (if (seq results)
                    (concat results (process-blocks-lazy s (rest prefetched-futures)))
                    (process-blocks-lazy s (rest prefetched-futures))))

                (let [[blocks remaining] (take-n-blocks s (inc thread-count))
                      futures (doall (map (fn [block]
                                           (future (doall (filter pred block))))
                                         blocks))]
                  (if (seq futures)
                    (let [first-results (deref (first futures))]
                      (if (seq first-results)
                        (concat first-results 
                                (process-blocks-lazy remaining (rest futures)))
                        (process-blocks-lazy remaining (rest futures))))
                    nil)))))]
     (process-blocks-lazy coll []))))

(comment
  (time (let [_ (take 10 (lazy-parallel-filter heavy-pred (range 100) 1))] nil))
  
  (time (let [_ (take 100 (lazy-parallel-filter heavy-pred (iterate inc 0) 10))] nil))
 
  (time (last (take 100 (lazy-parallel-filter heavy-pred (iterate inc 0) 10 10))))
 
  (take 20 (lazy-parallel-filter even? (iterate inc 0) 4))
  
  (time
   (let [_ (take 100 (lazy-parallel-filter heavy-pred (iterate inc 0) 4 10))] nil))
  
  (= (take 50 (filter even? (iterate inc 0)))
     (take 50 (lazy-parallel-filter even? (iterate inc 0) 4)))
  
  (time
   (let [_ (take 20 (lazy-parallel-filter heavy-pred (range 200) 8))] nil))
)