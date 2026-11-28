;; Custom Portal viewer for COOL ASTs encoded by Encode.hs + Edn.hs.
;; Evaluated inside the Portal UI (ClojureScript via SCI) by portal.clj,
;; which re-evaluates this file whenever it changes on disk.

(ns cool.viewers
  (:require [portal.ui.api :as p]
            [portal.ui.inspector :as ins]
            [reagent.core :as r]))

;; ---------------------------------------------------------------------------
;; data shape

(defn ast? [v] (and (map? v) (contains? v :cool/tag)))
(defn tag  [v] (:cool/tag v))

(def name-tags '#{Id Ty Me})              ; identifier-like leaves
(def lit-tags  '#{IntLit StrLit BoolLit}) ; literal leaves

(defn leaf? [v]
  (and (ast? v) (or (name-tags (tag v)) (lit-tags (tag v)))))

(defn children
  "Field entries in encoding order, minus bookkeeping keys."
  [v]
  (remove (fn [[k _]] (#{:cool/tag :cool/ann} k)) v))

;; ---------------------------------------------------------------------------
;; styling: edit freely

(def palette
  {:tag     "#c3a6ff"   ; constructor names
   :Id      "#e6e6e6"   ; variables
   :Ty      "#ffcb6b"   ; types
   :Me      "#82aaff"   ; method names
   :int     "#f78c6c"
   :str     "#c3e88d"
   :bool    "#89ddff"
   :field   "#7f8c98"   ; field labels
   :loc     "#5c6773"
   :rail    "#2f3a45"}) ; indentation rail

(def mono {:font-family "monospace" :font-size "13px" :line-height "1.6"})

;; ---------------------------------------------------------------------------
;; expand / collapse-all: bumping the generation remounts every node with
;; the new default

(defonce ui (r/atom {:gen 0 :open? true :max-depth 8}))

(defn set-all! [open?]
  (swap! ui #(-> % (assoc :open? open?) (update :gen inc))))

;; ---------------------------------------------------------------------------
;; rendering

(defn loc-str [ann]
  (when (and (map? ann) (:line ann))
    (str (:line ann) ":" (:col ann))))

(defn render-leaf [v]
  (let [t (tag v) x (:value v)]
    (cond
      (= t 'Id)     [:span {:style {:color (:Id palette)}} x]
      (= t 'Ty)     [:span {:style {:color (:Ty palette)}} x]
      (= t 'Me)     [:span {:style {:color (:Me palette)}} x]
      (= t 'IntLit) [:span {:style {:color (:int palette)}} (str x)]
      (= t 'StrLit) [:span {:style {:color (:str palette)}} (pr-str x)]
      :else         [:span {:style {:color (:bool palette)}} (str x)])))

(declare render-value)

(defn inline?
  "Small nodes whose children are all leaves render on one line: Var x, New Int."
  [v]
  (let [cs (map second (children v))]
    (and (<= (count cs) 3)
         (every? #(or (leaf? %) (nil? %) (keyword? %) (symbol? %) (string? %)) cs))))

(defn render-inline [v]
  (into [:span [:span {:style {:color (:tag palette)}} (str (tag v))]]
        (for [[_ c] (children v) :when (some? c)]
          [:span " " (render-value c 0)])))

(defn header [v open? toggle]
  [:div {:style {:cursor "pointer" :user-select "none"} :on-click toggle}
   [:span {:style {:color (:field palette) :display "inline-block" :width "1em"}}
    (if open? "▾" "▸")]
   [:span {:style {:color (:tag palette) :font-weight "bold"}} (str (tag v))]
   (when-let [l (loc-str (:cool/ann v))]
     [:span {:style {:color (:loc palette) :margin-left "0.6em"}} l])])

(defn node [_v depth]
  (let [{:keys [open? max-depth]} @ui
        open (r/atom (and open? (< depth max-depth)))]
    (fn [v _depth]
      [:div
       [header v @open #(swap! open not)]
       (when @open
         [:div {:style {:margin-left "0.45em" :padding-left "0.9em"
                        :border-left (str "1px solid " (:rail palette))}}
          (for [[k c] (children v)]
            ^{:key (str k)}
            [:div
             (when-not (#{:value :args} k)
               [:span {:style {:color (:field palette) :margin-right "0.5em"}} (name k)])
             [render-value c (inc depth)]])])])))

(defn render-value [v depth]
  (cond
    (leaf? v)    [render-leaf v]
    (and (ast? v) (inline? v)) [render-inline v]
    (ast? v)     [node v depth]
    (nil? v)     [:span {:style {:color (:loc palette)}} "∅"]
    (vector? v)  (if (empty? v)
                   [:span {:style {:color (:loc palette)}} "[]"]
                   (into [:div] (map-indexed (fn [i c] ^{:key i} [render-value c depth]) v)))
    (symbol? v)  [:span {:style {:color (:tag palette)}} (str v)]
    :else        [ins/inspector v]))     ; anything unknown: Portal's own viewer

(defn ast-viewer [v]
  (let [{:keys [gen]} @ui]
    [:div {:style (merge mono {:padding "0.5em"})}
     [:div {:style {:margin-bottom "0.5em"}}
      [:button {:on-click #(set-all! true)} "expand all"] " "
      [:button {:on-click #(set-all! false)} "collapse all"]]
     ^{:key gen} [render-value v 0]]))

(p/register-viewer!
 {:name      :cool/ast
  :predicate ast?
  :component ast-viewer})
