(ns advent26.day2
  (:require [clojure.math.combinatorics :as c]))


(def example "obbvb")


(defn dist-way [prog]
  (loop [w 1 p 0 c (nth prog p nil)]
    (if c
      (if (= c (nth "roygbv" (mod w 6)))
        (recur (inc w) (inc p) (nth prog (inc p) nil))
        (recur (inc w) p c))
      (dec w))))



(def prog2
  "bgoorobbooorrborgovoroggvvgvrrorbgrrrrrbgbbgovbgrrgrrrrovgbrrorrgbrrbvbogvrorggbbbvbogrggvrogbbgrrvrgbggrbbvrbggbbrbgrvrvbbrbrrvvrbbbrvbrvgrgrrvgbgggrvgorrvorgrorgobgrrbrvbgvvobgorrrbrggbgogvrrbgrogvgvbbrorggrbogbvvrrrvvrbbrgrbrgobvgroggoorvororvbgbgbbobgvbrgbrrvovrrogvvrgrgrborvbrvbgrbggvobrbggvgvvrvgrrrvgvrrrgvgvrggrobvbrororvvbgbbbrrgrrrbgrrrborobrvbrrovrbrgrrborbggvvrrbvrorgobggorgrrvrgvvgoggbggbgobbvrrrbvggvrboborbgoooovbobrrrorgbovogogvvrrvvvrbbgvvvgvrvvgogbggrvrrooovoogvggrvorrbvrvgrrrgbrggrrrrbgovbgvrvvgbbrorbbrbgrggvgrvbvvbrbvrbbrgrgbrbrvvgovvbvvgbgrbrggvrrvrborvgrgggrbgvgvbboborgrogvrvrgooovbovrgvggvrrbbborbrvgbbvbrrbbrbgrbrvbgorgbbovggoggbrovgvbrvvvggrrbbrbrgvgvvobrbgrgrrgbvboorbbobbrvvvrrgrrrrogvvrvvvrvobbogrvboorbrbggvovbbbobbbrrgvvrvbobgorrrorrvrovbggroorrgbrbggggvrbrgvorrogvrbrrrvrvgbvvovgvgrgvrgvrrboobrggvgvroovrobvgbbgrgggrrrbrvrovvbgrgvogvvggvvrrvorvvgrgbvogrgrrvgbrvrrgorgorobrrgbvrgvvvrgvrvvrrrvoobo")



;;; Part 2 is trying to maximize distance by rearranging prog order.
;;; turns out best strategy is to do multiple round trips when possible so frequencies gives
;;; you the count of round trips.  But the first one is from somewhere else so you have to
;;; add that separately.  There's probable a good way to optimize some of this knowing that
;;; you always start at r 0.  I just went with the brute force scoring.  (My buggy attempts
;;; to optimize are elided.)


(def colors "roygbv")

;;; easier to score with numbers instead of color chars
(def cindex (zipmap colors (range)))

;; a and b are color numbers (not chars), wrap around, don't stay in same spot
(defn cndist [a b]
  (let [d (- b a)]
    (if (pos? d)
      d
      (+ 6 d))))

;;; always start on r 0
(defn cscore [fq path]
  (reduce (fn [d [a b]] (+ d (cndist a b) (* 6 (dec (fq b)))))
          0
          (partitionv 2 1 (cons 0 path))))

(defn max-w [prog]
  (let [fqcn (frequencies (mapv cindex prog))
        steps (keys fqcn)
        cands (c/permutations steps)]
    (reduce (fn [mx cand]
              (let [score (cscore fqcn cand)]
                (if (>= mx score)
                  mx
                  score)))
            0
            cands)))


(defn smoke-max-w []
  (assert (= (max-w "rybryb") 32))
  (assert (= (max-w "vrvbvg") 33))
  (assert (= (max-w "groovyyoyo") 55))
  (assert (= (max-w "roygbvroygbvroygbv") 103))
  true)


