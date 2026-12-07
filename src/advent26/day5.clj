(ns advent26.day5
  (:require [clojure.string :as str])
  (:require [clojure.math.combinatorics :as c]))

;;; weird microwave buttons that do math ops

(def example-buttons-string "[9] [*9] [/2] [1->9] [oct] [bksp]")

(def input5 "[*7] [*8] [bksp] [0->1] [1->9] [oct] [8] [/2] [9]")


(defn bnum [x] (fn [disp] (if (zero? disp) x (+ x (* disp 10)))))

(defn bmult [x] (fn [disp] (* disp x)))

(defn bdiv [x] (fn [disp] (quot disp x)))

(defn digit [ch]
  (bit-and 0xF (long ch)))

(defn bswap [a b]
  (fn [disp]
    (->> disp
        str
        (map digit)
        (map (fn [i] (if (= i a) b i)))
        (reduce (fn [r n] (+ (* r 10) n)) 0))))

(defn boct [disp]
  (parse-long (format "%o" disp)))

(defn bksp [disp]
  (quot disp 10))


(defn digit? [ch]
  (<= (long \0) (long ch) (long \9)))

(defn parse-button [buttonstr]
  (assert (and (= (first buttonstr) \[) (= (last buttonstr) \])))
  (cond (= buttonstr "[oct]") boct
        (= buttonstr "[bksp]") bksp
        (str/starts-with? buttonstr "[*")
            (bmult (parse-long (subs buttonstr 2 (dec (count buttonstr)))))
        (str/starts-with? buttonstr "[/")
            (bdiv (parse-long (subs buttonstr 2 (dec (count buttonstr)))))
        (re-matches #"\[\d\]" buttonstr)
            (bnum (parse-long (subs buttonstr 1 (dec (count buttonstr)))))
        :else (if-let [[_ a b] (re-matches #"\[(\d)\->(\d)\]" buttonstr)]
                (bswap (parse-long a) (parse-long b))
                (throw (ex-info (str "Unknown button " buttonstr))))))



(defn parse-button-ops [ops-string]
  (mapv parse-button (str/split ops-string #" ")))


(defn double-first [[op1 op2]]
  [[op1 op1 op2] [op1 op2 op1]])

(defn double-second [[op1 op2]]
  [[op1 op2 op2] [op2 op1 op2]])

;;; Fixed bug: must allow double and triple ops! and repeated ops, [1 2 1] etc.
(defn combo-ops3 [ops]
  (let [permcomb2 (c/permuted-combinations ops 2)]
  (-> [[]]
      (into (mapv vector ops))
      (into permcomb2)
      (into (mapv #(vector % %) ops))
      (into (mapcat double-first permcomb2))
      (into (mapcat double-second permcomb2))
      (into (c/permuted-combinations ops 3))
      (into (mapv #(vector % % %) ops)))))

(defn run-op-seq [op-seq]
  (reduce (fn [r op] (op r))
          0
          op-seq))

(defn sum-ops [ops-string]
  (reduce + (into #{} (map run-op-seq) (combo-ops3 (parse-button-ops ops-string)))))


;; part 1
#_ (sum-ops input5)

;; part 2 -- relaxes contraints.  Display limited to 4 digits.  If op would excess, it
;; becomes no-op.  Now any number of ops is allowed.  Add all the distinct numbers possible
;; to generate with any number of ops.

;; Start generating and keep track of every intermediate result.  Keep set of results.  If
;; all ops result in nothing new, you're done.


(defn run-op4 [op x]
  (let [r (op x)]
    (if (>= r 10000)
      x
      r)))

(defn run-op4-all [op xs]
  (map #(run-op4 op %) xs))

;;; timeout was used for debugging.  Could recode to run without it.
(defn sum-unlim
  ([ops-string] (sum-unlim ops-string 10000))
  ([ops-string timeout]
  (let [ops (parse-button-ops ops-string)]
    (loop [res #{0} tick timeout]
      (if (zero? tick)
        {:timeout timeout :sum (reduce + res) :res res}
      (let [nextr (into res (mapcat #(run-op4-all % res)) ops)]
        (if (> (count nextr) (count res))
          (recur nextr (dec tick))
          (reduce + res))))))))

;;; these are simple ops so not worth memoizing

