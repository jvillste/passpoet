(ns passpoet.core
  (:gen-class)
  (:require
   [clojure.java.io :as io]
   [clojure.set :as set]
   [clojure.string :as string]
   [clojure.test :refer :all]
   [clojure.edn :as edn])
  (:import [java.util.zip ZipInputStream]))

(defn trigram-distribution [probabilities string]
  (reduce (fn [probabilities [c1 c2 c3]]
            (update probabilities
                    [c1 c2 c3]
                    (fnil inc 0)))
          probabilities
          (partition 3 1
                     string)))

(deftest test-trigram-distribution
  (is (= {[\a \b \a] 2, [\b \a \b] 1,}
         (trigram-distribution {} "ababa")))

  (is (= {}
         (trigram-distribution {} "ab"))))

(defn only-alphabets [string]
  (-> string
      (string/replace #"[\n\t ]+"
                      " ")
      (string/replace #"[^a-zåöä ]"
                      "")))

(defn replace-finnish-diacritics [string]
  (-> string
      (string/replace "ä" "a")
      (string/replace "ö" "o")
      (string/replace "å" "a")))

(deftest test-only-alphabets
  (is (= " " (only-alphabets "1 2")))
  (is (= "a b" (only-alphabets "a b")))
  (is (= "a b c" (only-alphabets "a b\n\tc")))
  (is (= "a b" (only-alphabets "a   b"))))

(defn words [text]
  (distinct (remove empty?
                    (string/split (replace-finnish-diacritics (only-alphabets (.toLowerCase text)))
                                  #" |\n"))))

(deftest test-words
  (is (= '("a" "b")
         (words "a\nb")))

  (is (= '("a" "b")
         (words "a b")))

  (is (= '("a" "b")
         (words "a b b"))))



(defn reverse-words [words]
  (map #(apply str %) (map reverse words)))


(defn pick-random [distribution]
  (let [max-sum (* (reduce + (map second distribution))
                   (rand))]
    (loop [sum 0
           distribution distribution]
      (let [propability (first distribution)
            sum (+ sum (second propability))]
        (if (<= sum max-sum)
          (recur sum
                 (rest distribution))
          (first propability))))))

(defn pad [n coll val]
  (take n (concat coll (repeat val))))

(defn fitting-distribution [string distribution]
  (subseq distribution
          >= (vec (pad 3 (take-last 2 string)
                       nil))
          <= (vec (pad 3 (take-last 2 string)
                       \ö))))

(defn next-character [string distribution]
  (let [distribution (fitting-distribution string distribution)]
    (if (empty? distribution)
      nil
      (if (= 1 (count string))
        (second (pick-random distribution))
        (last (pick-random distribution))))))

(defn next-characters [prefix distribution]
  (when-let [next-character (next-character prefix distribution)]
    (lazy-seq (cons next-character
                    (next-characters (str prefix next-character)
                                     distribution)))))

(defn complete-word [prefix maximum-length distribution]
  (apply str prefix
         (take (- maximum-length
                  (count prefix))
               (next-characters prefix distribution))))

(defn completions [prefix maximum-length sample-count distribution]
  (distinct (take sample-count
                  (repeatedly #(complete-word prefix
                                              maximum-length
                                              distribution)))))

(defn generate [distribution length]
  (loop [result (vec (take 1 (pick-random distribution)))]
    (if (< (count result)
           length)
      (if-let [next-character (next-character result distribution)]
        (recur (conj result next-character))
        result)
      result)))

(defn distribution [words]
  (apply sorted-map
         (apply concat (reduce trigram-distribution
                               {}
                               words))))


(defn filter-by-length [comparator length samples]
  (filter (fn [sample]
            (comparator length (count sample)))
          samples))

(defn generate-samples [number-of-samples length distribution]
  (map (fn [characters]
         (apply str characters))
       (take number-of-samples
             (repeatedly #(generate distribution
                                    length)))))

(defn random-split [string]
  (let [position (inc (rand-int (dec (count string))))]
    [(subs string 0 (dec position))
     (subs string (dec position) position)
     (subs string position (count string))]))

(defn capitalize-random-letter [string]
  (let [[prefix character suffix] (random-split string)]
    (if (= " " character)
      (capitalize-random-letter string)
      (str prefix
           (.toUpperCase character)
           suffix))))

(defn capitalize-first-letter [string]
  (str (.toUpperCase (subs string 0 1))
       (subs string 1)))

(deftest test-capitalize-first-letter
  (is (= "Abc"
         (capitalize-first-letter "abc"))))

(defn insert-character-in-random-position [string inserted-character]
  (let [[prefix character suffix] (random-split string)]
    (str prefix
         character
         inserted-character
         suffix)))

(defn add-random-number [string length]
  (apply str
         (concat (repeatedly length #(rand-int 10))
                 [" "
                  string])))

(defn random-special-character []
  (rand-nth ["-" "!" "?"]))

(defn add-complexity [string]
  (-> string
      (capitalize-random-letter)
      (insert-character-in-random-position (+ 2 (rand-int 8)))))

(defn random-words [number-of-words length distribution]
  (take number-of-words
        (into #{} (filter-by-length = length
                                    (generate-samples (* 5 number-of-words)
                                                      length
                                                      distribution)))))

(defn random-passwords [number-of-passwords length distribution]
  (->> (random-words number-of-passwords length distribution)
       (map add-complexity)
       (map #(insert-character-in-random-position % "-"))))


(defn word-combination [word-count words]
  (apply str (interpose " " (repeatedly word-count #(rand-nth words)))))


;; word lists

(defn read-zipped-text-file
  "Reads the first text file from a ZIP archive and returns its content as a string."
  [zip-file-path]
  (with-open [zip (ZipInputStream. (io/input-stream zip-file-path))]
    (loop [entry (.getNextEntry zip)]
      (when entry
        (if (.isDirectory entry)
          (recur (.getNextEntry zip))
          (slurp (io/reader zip)))))))

(defn create-zip-from-string
  "Creates a ZIP file containing a single text file with the given string content."
  [output-zip-path file-name-in-zip content]
  (with-open [zip (java.util.zip.ZipOutputStream. (io/output-stream output-zip-path))]
    (.putNextEntry zip (java.util.zip.ZipEntry. file-name-in-zip))
    (.write zip (.getBytes content "UTF-8"))
    (.closeEntry zip)))

(defonce nykysuomensanalista (-> (io/resource "nykysuomensanalista.txt.zip")
                                 (read-zipped-text-file)
                                 (.getBytes)
                                 (io/reader)
                                 (line-seq)))
(comment
  ;; run this to get nykysuomensanalista2024-vain-sanat.txt from
  ;; nykysuomensanalista2024.txt downloaded from
  ;; https://kotus.fi/sanakirjat/kielitoimiston-sanakirja/nykysuomen-sana-aineistot/nykysuomen-sanalista
  (->> (slurp "nykysuomensanalista2024.txt")
       (.getBytes)
       (io/reader)
       (line-seq)
       (map #(string/split % #"\t"))
       (map first)
       (map string/lower-case)
       (map only-alphabets)
       (map replace-finnish-diacritics)
       (distinct)
       (string/join "\n")
       (create-zip-from-string "resources/nykysuomensanalista.txt.zip"
                               "nykysuomensanalista.txt"))

  )

(defonce nykysuomensanalista-distribution (->> (io/resource "nykysuomensanalista-distribution.edn.zip")
                                               (read-zipped-text-file)
                                               (edn/read-string)
                                               (apply sorted-map)))


(comment

  (create-zip-from-string "resources/nykysuomensanalista-distribution.edn.zip"
                          "nykysuomensanalista-distribution.edn"
                          (pr-str (apply concat (distribution nykysuomensanalista))))
  )


(defonce english-words (->> (io/resource "english-words.txt.zip")
                            (read-zipped-text-file)
                            (.getBytes)
                            (io/reader)
                            (line-seq)))

(comment
  ;; run this to create english-words.txt.zip from master.txt form
  ;; https://github.com/jeremy-rifkin/Wordlist/blob/master/master.txt
  (->> (slurp "master.txt")
       (.getBytes)
       (io/reader)
       (line-seq)
       (map string/lower-case)
       (map only-alphabets)
       (distinct)
       (string/join "\n")
       (create-zip-from-string "english-words.txt.zip"
                               "english-words.txt"))
  )


(defonce english-words-distribution (->> (io/resource "english-words-distribution.edn.zip")
                                         (read-zipped-text-file)
                                         (edn/read-string)
                                         (apply sorted-map)))
(comment
  (create-zip-from-string "resources/english-words-distribution.edn.zip"
                          "english-words-distribution.edn"
                          (pr-str (apply concat (distribution english-words))))

  )


;; UI


(comment

  ;; < 28 bits = Very Weak                ; might keep out family members
  ;; 28 – 35 bits = Weak ; should keep out most people, often good for desktop login passwords
  ;; 36 – 59 bits = Reasonable ; fairly secure passwords for network and company passwords
  ;; 60 – 127 bits = Strong ; can be good for guarding financial information
  ;; 128+ bits = Very Strong               ; often overkill

  ;; entropy in pass phrases

  (/ (Math/log (Math/pow (count nykysuomensanalista)
                         4))
     (Math/log 2))
  ;; => 66.65701129269618

  (/ (Math/log (Math/pow (count english-words)
                         4))
     (Math/log 2))
  ;; => 72.92846559415752

  (/ (Math/log (Math/pow (+ (count english-words)
                            (count nykysuomensanalista))
                         3))
     (Math/log 2))
  ;; => 55.954342997452926

  (/ (Math/log (Math/pow (+ (count english-words)
                            (count nykysuomensanalista))
                         4))
     (Math/log 2))
  ;; => 74.60579066327057


  ;; four words from a 35 000 word vocabulary is enough
  (/ (Math/log (Math/pow 35e3
                         4))
     (Math/log 2))

  ;; how alphabet size and password lenght effect the number of possible passwords

  (- (int \z)
     (int \a)) ;; => 25

  (- (Math/pow 25 11)
     (Math/pow 25 8)) ;; => 2.384033203125E15

  (- (Math/pow 25 15)
     (Math/pow 25 11)) ;; => 9.313201904296876E20


  (- (Math/pow 70 8)
     (Math/pow 25 8)) ;; => 5.76327512109375E14

  (- (Math/pow 70 11)
     (Math/pow 25 11)) ;; => 1.97730290114209E20


  ;; how many bits of enthropy there is in all lower case password?

  (/ (Math/log (Math/pow 25 13))
     (Math/log 2))
  ;; => 60.37013046707143

  ;; downcase, upcase, numbers, 5 special characters
  (/ (Math/log (Math/pow (+ 25 25 10 5) 10))
     (Math/log 2))
  ;; => 60.22367813028455

  ;; downcase, upcase, numbers, all special characters
  (/ (Math/log (Math/pow (+ 25 25 20 20) 9))
     (Math/log 2))
  ;; => 58.426677866967076

  ;; so all lowercase password of length 13 is more secure than 9
  ;; characters from downcase, upcase, numbers, and all special
  ;; characters

  )

(defn prefix-letter [string letter]
  (str letter string))

(defn create-candidates [sample-count]
  (->> [#(word-combination 4 nykysuomensanalista)
        #(word-combination 4 english-words)
        #(word-combination 4 (concat nykysuomensanalista english-words))
        ;; #(word-combination 3 nykysuomensanalista)
        ;; #(-> (word-combination 3 nykysuomensanalista)
        ;;      (add-random-number 3))
        ;; #(-> (word-combination 4 nykysuomensanalista)
        ;;      (capitalize-first-letter)
        ;;      (add-random-number 4)
        ;;      (prefix-letter "?"))
        #(-> (word-combination 4 nykysuomensanalista)
             (capitalize-first-letter)
             (add-random-number 1)
             (prefix-letter "?"))
        #(-> (word-combination 4 nykysuomensanalista)
             (capitalize-first-letter)
             (add-random-number 1)
             (string/replace " " "-"))
        #(-> (random-words 1 15 nykysuomensanalista-distribution)
             (first)
             (capitalize-first-letter)
             (prefix-letter (rand-int 10))
             (prefix-letter "?"))
         #(first (random-passwords 1 15 nykysuomensanalista-distribution))
         #(first (random-passwords 1 15 english-words-distribution))
        ]
       (map (fn [generator]
              (repeatedly sample-count generator)))
       (apply concat)))


(defn -main [& _args]
  (prn (create-candidates 3)))
