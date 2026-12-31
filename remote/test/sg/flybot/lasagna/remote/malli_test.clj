(ns sg.flybot.lasagna.remote.malli-test
  (:require [clojure.test :refer [deftest is]]
            [malli.core :as m]
            [malli.util :as mu]
            [sg.flybot.lasagna.pattern.malli :as pm]
            [sg.flybot.lasagna.remote.malli :as malli :refer [scan]]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(deftest scan-test
  (let [by-id [:map {:closed true} [:id :int]]
        input [:map {:closed true} [:title :string]]
        post [:map [:id :int] [:title :string] [:tags [:vector :string]]]
        posts (fn posts [k]
                [:map [:posts [:or [:vector post] [:map-of k post]]]])
        found (fn found [s]
                (map (juxt :path :form) (:warnings (scan (pm/schema s)))))]
    ;; a list and its keys, and each list in an item
    (is (= {:allowed {[:posts] #{:list :read :create}
                      [:posts :* :tags] #{:list}
                      [:users] #{:list}
                      [:users :* :tags] #{:list}}
            :warnings []}
           (scan (pm/schema (conj (posts [:or by-id [:tuple :nil input]])
                                  [:users [:vector post]])))))
    ;; an open item is apart from its collection, and nothing under a list takes a write
    (is (= {[:a] #{:read}
            [:a :*] #{:read :create :update :delete}
            [:b] #{:list}
            [:b :* :c] #{:list :read}}
           (:allowed (scan (pm/schema [:map [:a [:map-of by-id :map]]
                                       [:b [:vector [:map [:c :any]]]]])))))
    ;; a write goes below the key of a read only, each position of a tuple is an item
    (is (= {[:a] #{:delete}
            [:a :* :b] #{:read}
            [:a :* :b :* :tags] #{:list}
            [:t] #{:list}
            [:t :*] #{:list}}
           (:allowed (scan (pm/schema [:map
                                       [:a
                                        [:map-of [:tuple by-id :nil]
                                         [:map [:b [:map-of :any post]]]]]
                                       [:t [:tuple :int [:vector :int]]]])))))
    ;; a list in a list, not one list
    (is (= {[] #{:list} [:*] #{:list} [:* :*] #{:read}}
           (:allowed (scan (pm/schema [:*
                                       [:schema
                                        [:cat :int [:map-of by-id :int]]]])))))
    ;; the fields of each map of a :merge, and a recursive one
    (is (=
          {[:a] #{:read} [:kids] #{:delete}}
          (:allowed
            (scan (pm/schema
                    (m/schema
                      [:schema
                       {:registry {::malli/node
                                     [:merge [:map [:a [:map-of by-id :int]]]
                                      [:map
                                       [:kids
                                        [:map-of [:tuple by-id :nil]
                                         [:ref ::malli/node]]]]]}} ::malli/node]
                      {:registry (merge (m/default-schemas) (mu/schemas))}))))))
    ;; a key that two schemas refuse in turn: another key may pass both
    (is (= {[] #{:read}}
           (:allowed (scan (pm/schema [:and [:map-of [:tuple :int :int] :int]
                                       [:map-of [:vector :any] :int]])))))
    ;; the other keys of a map are at its path, and an :andn is an :and
    (is (= {[:a] #{:read} [:a :n] #{:list} [:a :* :tags] #{:list} [:b] #{:read}}
           (:allowed (scan (pm/schema [:map
                                       [:a
                                        [:map [:n [:vector :int]]
                                         [::m/default [:map-of by-id post]]]]
                                       [:b
                                        [:andn
                                         [:x [:map-of [:andn [:k by-id]] :int]]
                                         [:y :map]]]])))))
    ;; a write runs under a key that the map declares, not under one that a :multi does
    (is (= [{[:a] #{:create}} {[:a] #{:create}} {}]
           (let [others [::m/default
                         [:multi {:dispatch :type}
                          [:org
                           [:map [:b [:map-of [:tuple :nil input] :int]]]]]]
                 api [:map [:a [:map-of [:tuple :nil input] :int]] others]]
             (map (comp :allowed scan pm/schema)
               [api [:maybe api] [:multi {:dispatch :type} [:org api]]]))))
    ;; nil is a key too
    (is (= {[nil] #{:list}}
           (:allowed (scan (pm/schema [:map [nil [:vector :int]]])))))
    ;; what a key schema takes, whatever its form
    (is (= [#{:create :update :delete} #{:read :create}
            #{:read :create :update :delete} #{:read} #{:update} #{:delete}
            #{:read}]
           (map #(get-in (scan (pm/schema [:map-of % post])) [:allowed []])
             [[:vector [:maybe by-id]] [:enum [nil {:title "a"}] {:id 1}]
              [:not :int] [:tuple :int :int]
              [:and [:tuple by-id [:multi {:dispatch :title} ["a" input]]]
               [:fn some?]]
              [:schema {:registry {::malli/id by-id}}
               [:tuple [:ref ::malli/id] :nil]] 'pos?])))
    ;; a recursive schema
    (is (= {:allowed {[:kids] #{:read}} :warnings []}
           (scan (pm/schema
                   [:schema
                    {:registry
                       {::malli/node
                          [:map [:kids [:map-of by-id [:ref ::malli/node]]]]}}
                    ::malli/node]))))
    ;; one that goes on where another branch has the same path
    (is (= {[] #{:read :delete} [:*] #{:read :delete} [:* :*] #{:read :delete}}
           (:allowed (scan (pm/schema
                             [:schema
                              {:registry
                                 {::malli/node
                                    [:or
                                     [:map-of [:or by-id [:tuple by-id :nil]]
                                      [:ref ::malli/node]]
                                     [:map-of by-id [:map-of by-id :int]]]}}
                              ::malli/node])))))
    ;; every field passes
    (is (= '[[[:a] :map] [[:b] any?] [[:c] :map] [[:d] vector?] [[:h] :any]]
           (found [:map [:a [:or :map post]] [:b [:maybe 'any?]]
                   [:c [:and :map [:fn map?]]] [:d 'vector?]
                   [:e [:and post [:fn map?]]] [:f [:map {:closed true}]]
                   [:g [:andn [:x post] [:y [:fn map?]]]]
                   [:h [:map [:id :int] [::m/default :any]]]])))
    ;; a sent map that is not closed, when the item hides nothing
    (is (= [[[:map] [[:map [:id :int]] :map]
             [[:map {:close true} [:title :string]] :map] [:map]] [[] [] [] []]]
           (for [item [:map post]]
             (map #(map second (found [:map-of % item]))
               [by-id [:map [:id :int]]
                [:tuple :nil [:map {:close true} [:title :string]]]
                [:map [:id :int] [::m/default by-id]]]))))
    ;; a check of no field, a map of any key, at any depth
    (is (= [[] [:any [:map-of :keyword :string]] [:map]]
           (map (comp #(map second %) found posts)
             [[:tuple by-id [:and input [:fn some?]]]
              [:tuple :nil
               [:map {:closed true} [:meta [:vector :any]]
                [:extra [:map-of :keyword :string]]]]
              [:map {:closed true} [:id :int] [::m/default :map]]])))
    ;; a :map-of in a :multi, when another branch has something else there
    (let [org (fn org [b]
                [:map
                 [:org
                  [:multi {:dispatch :type}
                   [:a [:map [:posts [:map-of by-id post]]]] [:b b]]]])]
      (is (= [[[:org :posts]] [[:org :posts]] [] []]
             (map (comp #(map first %) found org)
               [[:map [:posts [:map-of by-id input]]]
                [:map [:posts [:vector input]]]
                [:map [:posts [:map-of by-id post]]] [:map [:n :int]]])))
      ;; a :form is plain data
      (is (= [:orn]
             (map (comp first second)
               (found [:map
                       [:org
                        [:multi {:dispatch #(:type %)}
                         [:a [:map [:posts [:map-of by-id post]]]]
                         [:b [:map [:posts [:map-of by-id input]]]]]]]))))
      (is (like? {:error/message #"scan takes one pm/schema.*"}
                 (thrown (fn [] (scan {:posts (pm/schema (posts by-id))}))))))))
