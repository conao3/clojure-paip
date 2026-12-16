(ns cljpaip.chapter6.eliza
  (:require
   [clojure.edn :as edn]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [cljpaip.chapter6.pat-match :as pat-match])
  (:import
   (java.io PushbackReader)
   (java.util Locale)))

(def eliza-rules
  ['(((?* ?x) hello (?* ?y))
     (How do you do.  Please state your problem.))
   '(((?* ?x) I want (?* ?y))
     (What would it mean if you got ?y)
     (Why do you want ?y)
     (Suppose you got ?y soon))
   '(((?* ?x) if (?* ?y))
     (Do you really think its likely that ?y)
     (Do you wish that ?y)
     (What do you think about ?y)
     (Really-- if ?y))
   '(((?* ?x) no (?* ?y))
     (Why not?)
     (You are being a bit negative)
     (Are you saying "NO" just to be negative?))
   '(((?* ?x) I was (?* ?y))
     (Were you really?)
     (Perhaps I already knew you were ?y)
     (Why do you tell me you were ?y now?))
   '(((?* ?x) I feel (?* ?y))
     (Do you often feel ?y ?))
   '(((?* ?x) I felt (?* ?y))
     (What other feelings do you have?))])

(defn sublis [m lst]
  (walk/postwalk-replace m lst))

(defn use-eliza-rules
  "Return a response form for an input sequence, or nil if no rule matches."
  [input]
  (when-let [[bindings response]
             (some (fn [[pattern & responses]]
                     (when-let [result (pat-match/pat-match pattern input)]
                       [result (rand-nth responses)]))
                   eliza-rules)]
    (sublis (update-keys bindings #(symbol (str "?" (name %)))) response)))

(defn eliza
  "Run the book's EDN-form interaction until end of input."
  []
  (let [reader (if (instance? PushbackReader *in*) *in* (PushbackReader. *in*))
        eof (Object.)]
    (loop []
      (let [input (edn/read {:eof eof} reader)]
        (when-not (identical? eof input)
          (println (flatten (use-eliza-rules input)))
          (recur))))))

(defn reply
  "Return an ELIZA response to one line of ordinary text."
  [^String text]
  (let [words (re-seq #"[\p{L}\p{N}]+(?:['’][\p{L}\p{N}]+)*"
                      (.toLowerCase text Locale/ROOT))
        input (mapv #(symbol (if (= "i" %) "I" %)) words)]
    (if-let [response (use-eliza-rules input)]
      (str/join " " (flatten response))
      "Please go on.")))

(defn chat
  "Read and reply to plain-text lines until end of input."
  []
  (loop []
    (when-let [line (read-line)]
      (println (reply line))
      (recur))))
