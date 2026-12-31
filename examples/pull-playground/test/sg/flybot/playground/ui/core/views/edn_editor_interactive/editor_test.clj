(ns sg.flybot.playground.ui.core.views.edn-editor-interactive.editor-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.playground.ui.core.views.edn-editor-interactive.editor
             :as editor :refer [highlight-edn keys-at-path lookup-field-doc]]))

(deftest highlight-edn-test
  ;; highlight-edn returns hiccup
  (is (= :span.edn-highlighted (first (highlight-edn "{:a 1}")))))

(deftest lookup-field-doc-test
  ;; lookup-field-doc finds top-level fields in Malli hiccup format
  (is (= "User name"
         (let [schema [:map
                       [:name {:doc "User name" :example "Alice"} :string]]]
           (:doc (lookup-field-doc schema :name)))))
  ;; lookup-field-doc finds nested fields recursively
  (is (= "Email address"
         (let [schema [:map
                       [:user {:doc "User info"}
                        [:map [:email {:doc "Email address"} :string]]]]]
           (:doc (lookup-field-doc schema :email)))))
  ;; lookup-field-doc finds fields inside vectors
  (is (= "User ID"
         (let [schema [:map
                       [:users {:doc "User list"}
                        [:vector
                         [:map [:id {:doc "User ID" :example 1} :int]]]]]]
           (:doc (lookup-field-doc schema :id)))))
  ;; lookup-field-doc returns nil for unknown fields
  (is (nil? (let [schema [:map [:name {:doc "Name"} :string]]]
              (lookup-field-doc schema :unknown))))
  ;; lookup-field-doc returns nil when no doc properties
  (is (nil? (let [schema [:map [:name :string]]]
              (lookup-field-doc schema :name))))
  ;; lookup-field-doc finds fields inside vectors with props map
  (is (= "User ID"
         (let [schema [:map
                       [:users {:doc "User list"}
                        [:vector {:min 1}
                         [:map [:id {:doc "User ID" :example 1} :int]]]]]]
           (:doc (lookup-field-doc schema :id)))))
  ;; lookup-field-doc finds fields in an :or and in the values of a :map-of
  (is (= "User ID"
         (let [schema [:map
                       [:users
                        [:or [:vector :int]
                         [:map-of [:map [:id :int]]
                          [:map [:id {:doc "User ID"} :int]]]]]]]
           (:doc (lookup-field-doc schema :id))))))

(deftest keys-at-path-test
  ;; through a :maybe, a list and the values of a :map-of
  (let [api [:map
             [:guest
              [:map
               [:posts
                [:or {:doc "Posts"} [:vector [:map [:id :int]]]
                 [:map-of :any :any]]]]]
             [:member {:doc "Member"}
              [:maybe
               [:map [:history [:map-of :any [:vector [:map [:tx :int]]]]]]]]]]
    (is (= [#{:guest :member} #{:id} #{:history} #{:tx} #{} #{}]
           (map #(keys-at-path api %)
             [[] [:guest :posts] [:member] [:member :history] [:member :nope]
              [:guest :posts :id]])))
    (is (= #{} (keys-at-path nil [:a])))
    ;; in each branch
    (is (= [[#{:a :b} #{:c :d} #{:e :f}] ["B" "D" "F"]]
           (let [schema
                   [:map
                    [:orn
                     [:orn {:doc "d"} [:x [:map [:a :int]]]
                      [:y [:map [:b {:doc "B"} :int]]]]]
                    [:multi
                     [:multi {:dispatch :t} [:x [:map [:k [:map [:c :int]]]]]
                      [:y {:doc "d"} [:map [:k [:map [:d {:doc "D"} :int]]]]]]]
                    [:and
                     [:and [:map [:e :int]] [:fn 'fn]
                      [:map [:f {:doc "F"} :int]]]]]]
             [(map #(keys-at-path schema %) [[:orn] [:multi :k] [:and]])
              (map #(:doc (lookup-field-doc schema %)) [:b :d :f])])))
    ;; a bare key
    (is (= [#{::editor/id :name} "Name"]
           (let [schema [:map {:registry {::editor/id :int}} ::editor/id
                         [:name {:doc "Name"} :string]]]
             [(keys-at-path schema [])
              (:doc (lookup-field-doc schema :name))])))))
