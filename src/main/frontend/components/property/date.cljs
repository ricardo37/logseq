(ns frontend.components.property.date
  "Picks a :date property value: a day, a month, a year or a range of them.
  Dates are ISO strings, see logseq.common.util.date-period"
  (:require [clojure.string :as string]
            [frontend.context.i18n :as i18n :refer [t]]
            [frontend.date :as date]
            [frontend.handler.notification :as notification]
            [frontend.ui :as ui]
            [frontend.util :as util]
            [io.factorhouse.hsx.core :as hsx]
            [logseq.common.util.date-period :as date-period]
            [logseq.common.util.date-time :as date-time-util]
            [logseq.shui.hooks :as hooks]
            [logseq.shui.ui :as shui]))

(defn js-date->iso
  [js-date]
  (date-period/journal-day->iso (date-time-util/date->int js-date)))

(defn iso->js-date
  "Local midnight of an ISO day"
  [iso]
  (date-time-util/int->local-date (date-period/start-day iso)))

(defn- nld->iso
  [text]
  (some-> (date/nld-parse text) js-date->iso))

(defn text->iso
  "Natural language is only a fallback as it reads \"1715\" and \"Mar 1715\" as days"
  [text]
  (or (date-period/parse-text text)
      (if-let [ends (date-period/split-text-range (string/trim text))]
        (let [[start end] (map #(or (date-period/parse-text %) (nld->iso %)) ends)]
          (when (and start end)
            (date-period/range-iso start end)))
        (nld->iso text))))

;; Picker state
;; ============
;; :dates     - picked dates by range end. A date that isn't a range is a :start
;; :range?    - whether a range is being picked
;; :range-end - end of the range being picked, :start or :end
;; :precision - precision of the visible calendar
;; :text      - content of the text input

(defn- switch-range-end
  [{:keys [dates] :as state} range-end]
  (cond-> (assoc state :range-end range-end)
    (get dates range-end)
    (assoc :precision (date-period/precision (get dates range-end)))))

(defn- show-date
  "Shows a stored or typed value, which can be a range"
  [state iso]
  (let [[start end] (some-> iso (string/split #"/"))]
    (switch-range-end (assoc state :dates {:start start :end end} :range? (some? end))
                      :start)))

(defn initial-state
  [value]
  (show-date {:precision :day :text ""} value))

(defn toggle-range
  [{:keys [dates] :as state} range?]
  (-> (cond-> (assoc state :range? range? :text "")
        (not range?) (assoc-in [:dates :end] nil))
      (switch-range-end (if (and range? (:start dates)) :end :start))))

(defn- set-date
  [{:keys [range-end] :as state} iso]
  (-> (assoc-in state [:dates range-end] iso)
      (switch-range-end range-end)))

(defn pick-date
  "Picks an end of a range by a click. The end of a range follows its start"
  [{:keys [range-end] :as state} iso]
  (cond-> (assoc (set-date state iso) :text "")
    (= :start range-end) (switch-range-end :end)))

(defn enter-text
  "Text that is not a date, e.g. as it is still being typed, leaves the dates as is"
  [{:keys [range?] :as state} text]
  (let [state' (assoc state :text text)
        iso (when-not (string/blank? text) (text->iso text))]
    (cond
      (nil? iso) state'
      (and range? (date-period/precision iso)) (set-date state' iso)
      :else (show-date state' iso))))

(defn invalid-text?
  [{:keys [text]}]
  (and (not (string/blank? text)) (nil? (text->iso text))))

(defn picked-date
  "nil if a range is incomplete or ends before it starts"
  [{{:keys [start end]} :dates :keys [range?]}]
  (if range?
    (when (and start end) (date-period/range-iso start end))
    start))

(defn next-range-end
  "The end of a range that isn't picked yet"
  [{:keys [range? dates]}]
  (when range?
    (some #(when-not (get dates %) %) [:start :end])))

;; Components
;; ==========

(defn- iso->year
  [iso]
  (parse-long (subs iso 0 4)))

(hsx/defc year-nav
  [{:keys [year step on-change del-btn? on-delete]}]
  (let [nav-button (fn [icon-name title year']
                     (shui/button
                      {:variant :outline
                       :class "h-8 w-9 bg-transparent !p-0 opacity-80 hover:opacity-100"
                       :aria-label title
                       :disabled (not (<= 1000 year' 9999))
                       :on-click #(on-change year')}
                      (ui/icon icon-name {:size 16})))]
    [:div.flex.items-center.justify-between.gap-1
     (ui/date-year-month-select
      {:name "years"
       :value year
       :onChange (fn [^js e]
                   (let [year' (parse-long (str (.. e -target -value)))]
                     (when (>= year' 1000)
                       (on-change year'))))})
     [:div.flex.items-center.gap-1
      (nav-button "chevron-left" (t :date.picker/previous) (- year step))
      (nav-button "chevron-right" (t :date.picker/next) (+ year step))
      (when del-btn?
        (ui/DelDateButton on-delete))]]))

(defn- date-grid
  [options selected-iso on-select]
  [:div.grid.grid-cols-3.gap-2.mt-3
   (for [{:keys [iso label]} options]
     (shui/button
      {:key iso
       :variant (if (= iso selected-iso) :default :ghost)
       :class "!h-10"
       :aria-pressed (= iso selected-iso)
       :on-click #(on-select iso)}
      label))])

(defn- use-visible-year
  "Follows the picked date as it can also be typed"
  [visible-year]
  (let [[year set-year!] (hooks/use-state visible-year)]
    (hooks/use-effect!
     (fn []
       (set-year! visible-year)
       nil)
     [visible-year])
    [year set-year!]))

(hsx/defc month-picker
  [{:keys [selected visible-year on-select] :as opts}]
  (let [[year set-year!] (use-visible-year visible-year)]
    [:div.p-3
     (year-nav (assoc (select-keys opts [:del-btn? :on-delete])
                      :year year :step 1 :on-change set-year!))
     (date-grid (for [month (range 1 13)]
                  {:iso (str year "-" (util/zero-pad month))
                   :label (i18n/locale-format-date (js/Date. 2000 (dec month) 1) {:month "short"})})
                selected
                on-select)]))

(def ^:private years-per-page 12)

(hsx/defc year-picker
  [{:keys [selected visible-year on-select] :as opts}]
  (let [[year set-year!] (use-visible-year visible-year)
        first-year (- year (mod year years-per-page))]
    [:div.p-3
     (year-nav (assoc (select-keys opts [:del-btn? :on-delete])
                      :year year :step years-per-page :on-change set-year!))
     (date-grid (for [year' (range first-year (+ first-year years-per-page))
                      :when (<= 1000 year' 9999)]
                  {:iso (str year') :label (str year')})
                selected
                on-select)]))

(hsx/defc precision-select
  [{:keys [precision on-change]}]
  [:div.ls-date-precision.flex.gap-1.mx-3.mt-3
   {:role "group"}
   (for [[precision' label] [[:day (t :date.picker/day)]
                             [:month (t :date.picker/month)]
                             [:year (t :date.picker/year)]]]
     (shui/button
      {:key (name precision')
       :size :sm
       :variant (if (= precision' precision) :secondary :ghost)
       :class "flex-1 !h-7"
       :aria-pressed (= precision' precision)
       :on-click #(on-change precision')}
      label))])

(defn- date-box-content
  [label iso invalid?]
  [:span.flex.flex-col.items-start.min-w-0
   [:span.text-xs {:class (if invalid? "text-destructive" "text-muted-foreground")
                   :role (when invalid? "alert")}
    label]
   [:span.truncate.max-w-full.text-sm
    (or (date/period-title iso) "–")]])

(hsx/defc picked-dates
  "Shows the picked date, or both ends of a range and switches which one is being
  picked. It always takes up the same space so that the picker keeps its size"
  [{:keys [state selected on-change]}]
  (let [{:keys [dates range? range-end]} state
        box-class "flex-1 min-w-0 !h-12 !px-2 !py-1 justify-start"
        invalid-range? (and range? (:start dates) (:end dates) (nil? selected))]
    [:div.ls-picked-dates.flex.gap-1.mx-3
     (if range?
       (for [[range-end' label] [[:start (t :date.picker/start)]
                                 [:end (if invalid-range?
                                         (t :date.picker/invalid-range)
                                         (t :date.picker/end))]]]
         (shui/button
          {:key (name range-end')
           :variant :outline
           :class (str box-class (when (= range-end' range-end) " ring-1 ring-ring"))
           :aria-pressed (= range-end' range-end)
           :on-click #(on-change range-end')}
          (date-box-content label (get dates range-end')
                            (and invalid-range? (= :end range-end')))))
       [:div.flex.items-center.border.rounded-md {:class box-class}
        (date-box-content (t :property/type-date) selected false)])]))

(hsx/defc date-text-input
  [{:keys [text invalid? on-change on-enter]}]
  (shui/input
   {:type "text"
    :placeholder (t :date.picker/text-placeholder)
    :class (str "mx-3 mb-3" (when invalid? " !border-destructive"))
    :style {:width "initial"
            :tab-index -1}
    :auto-complete (if (util/chrome?) "chrome-off" "off")
    :value text
    :aria-invalid invalid?
    :on-mouse-down util/stop-propagation
    :on-change #(on-change (util/evalue %))
    :on-key-down (fn [e]
                   (when (and (= "Enter" (util/ekey e))
                              (not (string/blank? text)))
                     (if invalid?
                       (notification/show! (t :date/invalid-date-warning (pr-str text)) :warning)
                       (on-enter))))}))

(hsx/defc period-calendar
  "Grid of days, months or years with the date `visible` in view"
  [{:keys [id precision range-end selected highlighted-day visible focus? on-select del-btn? on-delete]}]
  (let [picker-opts {:selected selected
                     :visible-year (iso->year visible)
                     :on-select on-select
                     :del-btn? del-btn?
                     :on-delete on-delete}]
    [:div.ls-date-period-calendar
     (case precision
       :day
       (let [selected-day (or selected highlighted-day)
             ;; First day of the visible month
             month (iso->js-date (str (subs (str visible "-01") 0 7) "-01"))]
         ^{:key (str (name range-end) (.getTime month))}
         [:<>
          (ui/single-calendar
           {:id id
            :initial-focus focus?
            :selected (when (= :day (date-period/precision selected-day))
                        (iso->js-date selected-day))
            :default-month month
            :del-btn? del-btn?
            :on-delete on-delete
            :on-day-click (fn [^js d]
                            (when d (on-select (js-date->iso d))))})])

       :month
       ^{:key (name range-end)}
       [month-picker picker-opts]

       :year
       ^{:key (name range-end)}
       [year-picker picker-opts])]))

(hsx/defc date-picker
  "Options:
   * :id - id of the day calendar
   * :value - selected date
   * :default-day - day to highlight when there is no value
   * :on-change - called with the date shown as selected or nil
   * :on-select - called with the date the user decides on. Clicking a date is
     enough unless a range is being picked"
  [{:keys [id value default-day on-change on-select del-btn? on-delete]}]
  (let [[state set-state!] (hooks/use-state #(initial-state value))
        {:keys [dates range? range-end precision text]} state
        {:keys [start end]} dates
        selected (or (picked-date state) (when-not range? default-day))
        invalid? (invalid-text? state)]
    (hooks/use-effect!
     (fn []
       (when on-change (on-change selected))
       nil)
     [selected])
    (hooks/use-window-keydown
     (fn [^js e]
       (when (and (= "Enter" (util/ekey e))
                  (not (ui/date-picker-form-target? e)))
         (when selected (on-select selected))
         (util/stop e)))
     [selected on-select])
    [:div.ls-date-period-picker.flex.flex-col.gap-2
     (precision-select {:precision precision
                        :on-change #(set-state! (assoc state :precision %))})
     (picked-dates {:state state
                    :selected selected
                    :on-change #(set-state! (switch-range-end (assoc state :text "") %))})
     (period-calendar {:id id
                       :precision precision
                       :range-end range-end
                       :selected (get dates range-end)
                       :highlighted-day (when-not (or range? start) default-day)
                       :visible (or (get dates range-end) start end default-day
                                    (js-date->iso (js/Date.)))
                       ;; Don't take the focus from the text input
                       :focus? (string/blank? text)
                       :on-select #(if range? (set-state! (pick-date state %)) (on-select %))
                       :del-btn? del-btn?
                       :on-delete on-delete})
     [:div.flex.items-center.justify-between.mx-3.h-7
      [:label.flex.items-center.gap-2.text-sm.cursor-pointer
       (shui/checkbox {:checked range?
                       :on-checked-change #(set-state! (toggle-range state %))})
       (t :date.picker/range)]
      ;; Clicking a date confirms it, but typing one or unchecking a range doesn't
      (when (or range? (not (string/blank? text)) (and start (not= start value)))
        (shui/button
         {:size :sm
          :class "!h-7"
          :disabled (or invalid? (nil? selected))
          :on-click #(on-select selected)}
         (t :ui/apply)))]
     (date-text-input {:text text
                       :invalid? invalid?
                       :on-change #(set-state! (enter-text state %))
                       :on-enter (fn []
                                   (if-let [range-end' (next-range-end state)]
                                     (set-state! (switch-range-end (assoc state :text "") range-end'))
                                     (when selected (on-select selected))))})]))
