(ns logseq.common.util.date-period
  "A date that is less exact than a day (a year or a month) or a range of dates.
  :date properties store it as an ISO 8601 string, e.g. \"1715\", \"1715-03\",
  \"1715/1720\" or \"1715-03-04/1715-06\". Both ends of a range are inclusive and
  can differ in precision. A single day is not a period: :date properties store
  it as a reference to its journal page, unless the graph is set to store days as
  text e.g. \"1715-03-04\"."
  (:require [clojure.string :as string]
            [logseq.common.util :as common-util]
            [logseq.common.util.date-time :as date-time-util]))

(def ^:private iso-date-re #"([1-9]\d{3})(?:-(\d{1,2})(?:-(\d{1,2}))?)?")

(def ^:private month-names
  ["january" "february" "march" "april" "may" "june" "july" "august"
   "september" "october" "november" "december"])

(defn- days-in-month
  [year month]
  (.getUTCDate (js/Date. (js/Date.UTC year month 0))))

(defn- ->date
  "Returns a map of :year, :month and :day, the last two only when given, or nil
  if there is no such date"
  [year month day]
  (when (and (or (nil? month) (<= 1 month 12))
             (or (nil? day) (<= 1 day (days-in-month year month))))
    (cond-> {:year year}
      month (assoc :month month)
      day (assoc :day day))))

(defn- parse-iso-date
  [s]
  (when-let [[_ year month day] (re-matches iso-date-re s)]
    (->date (parse-long year) (some-> month parse-long) (some-> day parse-long))))

(defn- date->iso
  [{:keys [year month day]}]
  (cond-> (str year)
    month (str "-" (common-util/zero-pad month))
    day (str "-" (common-util/zero-pad day))))

(defn journal-day->iso
  [journal-day]
  (let [[_ year month day] (re-matches #"(\d{4})(\d{2})(\d{2})" (str journal-day))]
    (string/join "-" [year month day])))

(defn- date-start-day
  "The date as a :block/journal-day integer. Missing parts are 0 so that a year
  sorts before its months and a month before its days"
  [{:keys [year month day]}]
  (+ (* 10000 year) (* 100 (or month 0)) (or day 0)))

(defn- date-end-day
  "The last day of the date as a :block/journal-day integer"
  [{:keys [year month day]}]
  (let [month' (or month 12)]
    (+ (* 10000 year) (* 100 month') (or day (days-in-month year month')))))

(defn- build-iso
  "ISO string of a date or range. nil if the range ends before it starts"
  [start end]
  (cond
    (or (nil? end) (= start end))
    (date->iso start)

    (<= (date-start-day start) (date-end-day end))
    (str (date->iso start) "/" (date->iso end))))

(defn parse
  "Parses an ISO string into a map of :start and, for a range, :end. Unlike
  `period?`, it accepts a single day"
  [s]
  (when (string? s)
    (let [[start end :as parts] (string/split s #"/" -1)
          start' (parse-iso-date start)
          end' (some-> end parse-iso-date)]
      (when (and start'
                 (<= (count parts) 2)
                 (or (nil? end) end')
                 ;; Only the canonical form is stored, so that equal values are
                 ;; equal strings
                 (= s (build-iso start' end')))
        (cond-> {:start start'}
          end' (assoc :end end'))))))

(defn iso?
  "Whether the value is any ISO string that a :date property can store, including
  a single day"
  [s]
  (some? (parse s)))

(defn period?
  "Whether the value is a year, a month or a range"
  [s]
  (let [{:keys [start end]} (parse s)]
    (boolean (and start (or end (nil? (:day start)))))))

(defn precision
  "Precision of a single ISO date as :year, :month or :day. nil for a range"
  [s]
  (let [{:keys [start end]} (parse s)]
    (when (and start (nil? end))
      (cond (:day start) :day (:month start) :month :else :year))))

(defn range-iso
  "Joins two ISO dates into an ISO range. nil if it ends before it starts"
  [start-iso end-iso]
  (let [start (parse-iso-date start-iso)
        end (parse-iso-date end-iso)]
    (when (and start end)
      (build-iso start end))))

(defn start-day
  "First day as an integer that is comparable with :block/journal-day"
  [s]
  (some-> (:start (parse s)) date-start-day))

(defn end-day
  "Last day as a :block/journal-day integer"
  [s]
  (when-let [{:keys [start end]} (parse s)]
    (date-end-day (or end start))))

;; Text input
;; ==========

(defn- month-name->int
  "Accepts English names and abbreviations of 3 or more letters"
  [s]
  (let [s' (string/lower-case s)]
    (when (>= (count s') 3)
      (some (fn [[idx month-name]]
              (when (string/starts-with? month-name s')
                (inc idx)))
            (map-indexed vector month-names)))))

(defn- parse-text-date
  [s]
  (or
   (parse-iso-date s)
   ;; March 1715
   (when-let [[_ month year] (re-matches #"([A-Za-z]+)\.?[\s,]+([1-9]\d{3})" s)]
     (when-let [month' (month-name->int month)]
       (->date (parse-long year) month' nil)))
   ;; 4 March 1715
   (when-let [[_ day month year] (re-matches #"(?i)(\d{1,2})(?:st|nd|rd|th)?\s+([a-z]+)\.?[\s,]+([1-9]\d{3})" s)]
     (when-let [month' (month-name->int month)]
       (->date (parse-long year) month' (parse-long day))))
   ;; March 4, 1715
   (when-let [[_ month day year] (re-matches #"(?i)([a-z]+)\.?\s+(\d{1,2})(?:st|nd|rd|th)?[\s,]+([1-9]\d{3})" s)]
     (when-let [month' (month-name->int month)]
       (->date (parse-long year) month' (parse-long day))))))

(defn split-text-range
  "Splits text that has the form of a range, valid or not, into its ends"
  [s]
  (or (next (re-matches #"([1-9]\d{3})-([1-9]\d{3})" s))
      (next (re-matches #"(?i)(.+?)(?:\s*[–—]\s*|\s+-\s*|\s+to\s+)(.+)" s))
      ;; Only years and ISO dates, as 3/4/1715 is a day
      (next (re-matches #"([1-9]\d{3}[\d-]*)\s*/\s*([1-9]\d{3}[\d-]*)" s))))

(defn parse-text
  "Converts text typed by a user to an ISO string of a day, month, year or range.
  A range's start can leave out the year e.g. \"Mar 4 - Jun 1, 1715\".
  nil if the text isn't understood or the range ends before it starts"
  [text]
  (let [text' (string/trim text)]
    (if-let [[start end] (split-text-range text')]
      (when-let [end' (parse-text-date end)]
        (when-let [start' (or (parse-text-date start)
                              (parse-text-date (str start " " (:year end'))))]
          (build-iso start' end')))
      (some-> (parse-text-date text') date->iso))))

;; Display
;; =======

(defn- month-formatter
  "Derives how to display a month from the user's journal title format by removing
  the days from it e.g. \"MMM do, yyyy\" -> \"MMM yyyy\""
  [date-formatter]
  (-> date-formatter
      (string/replace #"E+,?" "")
      (string/replace #"d+o?日?[\s,./_-]*" "")
      (string/replace #"^[\s,./_-]+|[\s,./_-]+$" "")))

(defn- date->title
  [{:keys [month day] :as date} date-formatter]
  (cond
    day (date-time-util/int->journal-title (date-start-day date) date-formatter)
    month (date-time-util/int->journal-title (inc (date-start-day date)) (month-formatter date-formatter))
    :else (str (:year date))))

(defn title
  "Displays an ISO string using the user's journal title format"
  [s date-formatter]
  (when-let [{:keys [start end]} (parse s)]
    (cond-> (date->title start date-formatter)
      end (str " – " (date->title end date-formatter)))))
