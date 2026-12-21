(ns frontend.components.property.date-test
  (:require [cljs.test :refer [are deftest is testing]]
            [clojure.string :as string]
            [frontend.components.property.date :as property-date]))

(defn- type-text
  "Types character by character as every prefix changes the picker"
  [state text]
  (reduce #(property-date/enter-text %1 (subs text 0 %2))
          state
          (range 1 (inc (count text)))))

(deftest text->iso
  (testing "Dates without a year are of the current or next one"
    (is (re-matches #"\d{4}-12-01/\d{4}-12-05" (property-date/text->iso "Dec 1 - Dec 5"))))
  (are [text] (nil? (property-date/text->iso text))
    "foo"
    "1720 - 1715"
    "1715 - foo"))

(deftest typed-text-changes-the-picked-date
  (testing "a single date"
    (are [value text iso] (= iso (property-date/picked-date
                                  (type-text (property-date/initial-state value) text)))
      nil "1715" "1715"
      "1712" "Mar 1715" "1715-03"
      "1712" "1715-03-04" "1715-03-04"))

  (testing "a range starts to be picked when one is typed"
    (let [state (type-text (property-date/initial-state "1712") "Mar 1715 - 1720")]
      (is (:range? state))
      (is (= "1715-03/1720" (property-date/picked-date state)))))

  (testing "a range replaces both ends"
    (is (= "1715/1720"
           (-> (property-date/initial-state "1600/1601")
               (type-text "1715 - 1720")
               property-date/picked-date))))

  (testing "a single date only changes the end that is being picked"
    (is (= "1712/1720"
           (-> (property-date/initial-state "1712")
               (property-date/toggle-range true)
               (type-text "1720")
               property-date/picked-date))))

  (testing "text that isn't a date"
    (let [state (type-text (property-date/initial-state "1712") "foo")]
      (is (property-date/invalid-text? state))
      (is (= "1712" (property-date/picked-date state))))))

(deftest pick-date
  (let [state (-> (property-date/initial-state nil)
                  (property-date/toggle-range true)
                  (property-date/pick-date "1715-03"))]
    (is (= :end (:range-end state)) "The end is picked after the start")
    (is (= :end (property-date/next-range-end state)))
    (is (nil? (property-date/picked-date state)) "An incomplete range can't be applied")
    (is (= "1715-03/1720" (property-date/picked-date (property-date/pick-date state "1720"))))
    (is (nil? (property-date/picked-date (property-date/pick-date state "1714"))))
    (is (string/blank? (:text (property-date/pick-date (assoc state :text "17") "1720"))))
    (is (= "1715-03" (property-date/picked-date (property-date/toggle-range state false))))))
