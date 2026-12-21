(ns logseq.common.util.date-period-test
  (:require [cljs.test :refer [are deftest is testing]]
            [logseq.common.date :as common-date]
            [logseq.common.util.date-period :as date-period]))

(deftest period?
  (testing "years, months and ranges"
    (are [s] (date-period/period? s)
      "1715" "1715-03" "1715/1720" "1715-03/1716" "1715-03-04/1715-03-09" "1715/1715-06"))
  (testing "a single day is stored as a journal page instead"
    (is (not (date-period/period? "1715-03-04")))
    (is (date-period/iso? "1715-03-04"))
    (is (not (date-period/iso? "1715-02-30"))))
  (testing "invalid or non-canonical values"
    (are [s] (not (date-period/period? s))
      nil "" 1715 "abc" "1715-3" "1715-13" "1715-02-30/1716" "1720/1715" "1715/1715"
      "1715/" "/1715" "1715/1716/1717" "0999")))

(deftest day-bounds
  (are [s start end] (= [start end] [(date-period/start-day s) (date-period/end-day s)])
    "1715" 17150000 17151231
    "1715-03" 17150300 17150331
    "1716-02" 17160200 17160229
    "1715/1720-06" 17150000 17200630
    "1715-03-04/1715-04" 17150304 17150430)
  (testing "a less exact date sorts first"
    (is (apply < (map date-period/start-day ["1714-12" "1715" "1715-01" "1715-01-01" "1715-02/1716"])))))

(deftest range-iso
  (is (= "1715/1720" (date-period/range-iso "1715" "1720")))
  (is (= "1715" (date-period/range-iso "1715" "1715")) "Same start and end isn't a range")
  (is (nil? (date-period/range-iso "1720" "1715"))))

(deftest precision
  (are [s expected] (= expected (date-period/precision s))
    "1715" :year "1715-03" :month "1715-03-04" :day "1715/1720" nil nil nil))

(deftest journal-day->iso
  (is (= "1715-03-04" (date-period/journal-day->iso 17150304))))

(deftest parse-text
  (are [text iso] (= iso (date-period/parse-text text))
    "1715" "1715"
    " 1715-3 " "1715-03"
    "Mar 1715" "1715-03"
    "Sept. 1715" "1715-09"
    "march, 1715" "1715-03"
    "4 March 1715" "1715-03-04"
    "Mar 4th, 1715" "1715-03-04"
    "1715-1720" "1715/1720"
    "1715 – 1720" "1715/1720"
    "1715 to Mar 1716" "1715/1716-03"
    "1715/1720" "1715/1720"
    "1715-03-04/1715-06" "1715-03-04/1715-06"
    "Mar 4 - Jun 1, 1715" "1715-03-04/1715-06-01"
    "Mar – Jun 1715" "1715-03/1715-06"
    "1715-03 - 1715-06" "1715-03/1715-06")
  (testing "text that is left to natural language parsing or is invalid"
    (are [text] (nil? (date-period/parse-text text))
      "" "next week" "May 5" "3/4/1715" "Feb 30, 1715" "1720 - 1715" "1715 -"
      "ma 1715")))

(deftest title
  (are [s date-formatter expected] (= expected (date-period/title s date-formatter))
    "1715" "MMM do, yyyy" "1715"
    "1715-03" "MMM do, yyyy" "Mar 1715"
    "1715-03" "yyyy-MM-dd" "1715-03"
    "1715-03/1720" "MMMM do, yyyy" "March 1715 – 1720"
    "1715-03-04/1715-03-09" "yyyy-MM-dd" "1715-03-04 – 1715-03-09")
  (testing "months for every built-in journal title format"
    (is (= {"do MMM yyyy" "Mar 1715", "do MMMM yyyy" "March 1715"
            "MMM do, yyyy" "Mar 1715", "MMMM do, yyyy" "March 1715"
            "E, dd-MM-yyyy" "03-1715", "E, dd.MM.yyyy" "03.1715"
            "E, MM/dd/yyyy" "03/1715", "E, yyyy/MM/dd" "1715/03"
            "EEE, dd-MM-yyyy" "03-1715", "EEE, dd.MM.yyyy" "03.1715"
            "EEE, MM/dd/yyyy" "03/1715", "EEE, yyyy/MM/dd" "1715/03"
            "EEEE, dd-MM-yyyy" "03-1715", "EEEE, dd.MM.yyyy" "03.1715"
            "EEEE, MM/dd/yyyy" "03/1715", "EEEE, yyyy/MM/dd" "1715/03"
            "dd-MM-yyyy" "03-1715", "MM/dd/yyyy" "03/1715", "MM-dd-yyyy" "03-1715"
            "MM_dd_yyyy" "03_1715", "yyyy/MM/dd" "1715/03", "yyyy-MM-dd" "1715-03"
            "yyyy-MM-dd EEE" "1715-03", "yyyy-MM-dd EEEE" "1715-03"
            "yyyy_MM_dd" "1715_03", "yyyyMMdd" "171503", "yyyy年MM月dd日" "1715年03月"}
           (into {} (map (juxt identity #(date-period/title "1715-03" %)))
                 common-date/built-in-journal-title-formatters)))))
