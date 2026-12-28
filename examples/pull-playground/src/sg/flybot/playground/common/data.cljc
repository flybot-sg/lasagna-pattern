(ns sg.flybot.playground.common.data
  "Sample data and schema shared between sandbox and remote modes.")

(def default-data
  {:users [{:id 1 :name "Alice" :email "alice@example.com" :role :admin}
           {:id 2 :name "Bob" :email "bob@example.com" :role :user}
           {:id 3 :name "Carol" :email "carol@example.com" :role :user}]
   :posts [{:id 1 :title "Hello World" :author "Alice" :tags ["intro" "welcome"]}
           {:id 2 :title "Pattern Matching" :author "Bob" :tags ["tutorial" "patterns"]}
           {:id 3 :title "Advanced Topics" :author "Alice" :tags ["advanced"]}]
   :config {:version "1.0.0"
            :features {:dark-mode true :notifications false}}})

(def ^:private by-id [:map [:id :int]])

(def ^:private user
  [:map
   [:id {:doc "Unique identifier" :example 1} :int]
   [:name {:doc "Display name" :example "Alice"} :string]
   [:email {:doc "Email address" :example "alice@example.com"} :string]
   [:role {:doc "User role" :example :admin} :keyword]])

(def ^:private user-keys
  [:orn
   [:read by-id]
   [:create [:tuple :nil [:map {:closed true} [:name :string] [:email :string] [:role :keyword]]]]
   [:update [:tuple by-id [:map {:closed true}
                           [:name {:optional true} :string]
                           [:email {:optional true} :string]
                           [:role {:optional true} :keyword]]]]
   [:delete [:tuple by-id :nil]]])

(def ^:private post
  [:map
   [:id {:doc "Post identifier" :example 1} :int]
   [:title {:doc "Post title" :example "Hello World"} :string]
   [:author {:doc "Author name" :example "Alice"} :string]
   [:tags {:doc "Post tags" :example ["intro" "welcome"]} [:vector :string]]])

(def ^:private post-keys
  [:orn
   [:read by-id]
   [:create [:tuple :nil [:map {:closed true} [:title :string] [:author :string] [:tags {:optional true} [:vector :string]]]]]
   [:update [:tuple by-id [:map {:closed true}
                           [:title {:optional true} :string]
                           [:author {:optional true} :string]
                           [:tags {:optional true} [:vector :string]]]]]
   [:delete [:tuple by-id :nil]]])

(def default-schema
  "Malli hiccup form."
  [:map {:version "1.0.0"
         :doc "Sample API for Lasagna Pattern Playground"}
   [:users {:doc "User accounts"}
    [:or [:vector user] [:map-of user-keys user]]]
   [:posts {:doc "Blog posts"}
    [:or [:vector post] [:map-of post-keys post]]]
   [:config {:doc "Application configuration"}
    [:map
     [:version {:doc "App version"} :string]
     [:features {:doc "Feature flags"}
      [:map
       [:dark-mode {:doc "Dark mode enabled"} :boolean]
       [:notifications {:doc "Notifications enabled"} :boolean]]]
     [:debug {:optional true :doc "Debug mode"} :boolean]]]])
