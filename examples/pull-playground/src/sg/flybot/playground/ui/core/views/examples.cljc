(ns sg.flybot.playground.ui.core.views.examples
  "Pre-built example patterns for the playground.")

(def sandbox-examples
  [;; --- Basics: binding variables from plain maps ---
   {:name "Bind a value"
    :description "Bind an entire map to a single variable"
    :pattern "{:config ?cfg}"}

   {:name "Nested binding"
    :description "Extract a value from inside a nested map"
    :pattern "{:config {:features ?f}}"}

   {:name "Deep nesting"
    :description "Extract multiple values from deeply nested maps"
    :pattern "{:config {:features {:dark-mode ?dm :notifications ?n}}}"}

   ;; --- Collections: ILookup-based data sources ---
   {:name "List collection"
    :description "Read all items from a collection"
    :pattern "{:users ?all}"}

   {:name "Lookup by ID"
    :description "Find a specific item using indexed lookup"
    :pattern "{:users {{:id 2} ?user}}"}

   {:name "Select fields"
    :description "Extract only specific fields from a lookup"
    :pattern "{:users {{:id 1} {:name ?name :role ?role}}}"}

   ;; --- Modifiers: refine what variables match ---
   {:name "Wildcard (?_)"
    :description "Match name without binding — only extract email"
    :pattern "{:users {{:id 1} {:name ?_ :email ?email}}}"}

   {:name "Default value"
    :description "Provide a fallback when a key is missing"
    :pattern "{:config {:debug (?d :default false)}}"}

   {:name "Constraint (:when)"
    :description "Match only if the value passes a predicate"
    :pattern "{:posts {{:id 1} {:title (?t :when string?)}}}"}

   ;; --- Sequences: match vectors positionally ---
   {:name "Sequence [a b]"
    :description "Bind vector elements by position"
    :pattern "{:posts {{:id 1} {:tags [?first ?second]}}}"}

   {:name "Head + rest [a b*]"
    :description "First element + collect remaining with ?rest*"
    :pattern "{:posts {{:id 2} {:tags [?first ?rest*]}}}"}

   {:name "One or more [a+]"
    :description "Collect all elements — fails if vector is empty"
    :pattern "{:posts {{:id 1} {:tags [?t+]}}}"}

   {:name "Optional [a b?]"
    :description "?second? binds only when a second tag exists (post 3 has one tag)"
    :pattern "{:posts {{:id 3} {:tags [?first ?second?]}}}"}

   {:name "Test each element"
    :description "Every tag must pass :when. With keyword?, it fails"
    :pattern "{:posts {{:id 1} {:tags [(?tags* :when string?)]}}}"}

   {:name "Skip and take"
    :description "Skip one tag, take up to one. ?_* matches the tags left"
    :pattern "{:posts {{:id 1} {:tags [(?_ :skip 1) (?page* :take 1) ?_*]}}}"}

   ;; --- Core forms: (? :type ...), a plain value or a pattern in each place ---
   {:name "One of (:or)"
    :description "Match only if the role is one of these values. With {:id 2}, a :user, it fails"
    :pattern "{:users {{:id 1} {:name ?name :role (? :or :admin :owner)}}}"}

   {:name "Bind one of (:var + :or)"
    :description "Same test, and ?role binds the value that matched"
    :pattern "{:users {{:id 1} {:name ?name :role (? :var ?role (? :or :admin :owner))}}}"}

   {:name "Anything but (:not)"
    :description "Match only if the author is not Alice. With {:id 1}, a post by Alice, it fails"
    :pattern "{:posts {{:id 2} {:title ?title :author (? :not \"Alice\")}}}"}

   {:name "Which case (:case)"
    :description "?access binds the name of the first case that matches: :limited for a :user"
    :pattern "{:users {{:id 2} {:name ?name :role (? :case ?access :full :admin :limited :user)}}}"}

   ;; --- Composition: combine features ---
   {:name "Cross-collection"
    :description "Query users and posts in a single pattern"
    :pattern "{:users {{:id 1} {:name ?user}} :posts {{:id 1} {:title ?title}}}"}

   {:name "Multiple lookups"
    :description "Fetch two posts at once by ID in a single pattern"
    :pattern "{:posts {{:id 1} {:title ?t1} {:id 2} {:title ?t2}}}"}

   {:name "Mixed features"
    :description "Selective fields + sequence destructure in one lookup"
    :pattern "{:posts {{:id 2} {:title ?title :tags [?first ?rest*]}}}"}

   ;; --- Writes: a [query value] key writes, its value pattern binds the result ---
   {:name "Partial success"
    :description ":config is read, :admin is forbidden: the result shows both"
    :pattern "{:config {:version ?v} :admin {:stats ?s}}"}

   {:name "Fallback past an error"
    :description ":admin is forbidden, so :or takes the next alternative"
    :pattern "(? :or {:admin {:stats ?s}} {:config {:version ?v}})"}

   {:name "Condition on an error"
    :description ":admin is forbidden, so the :role test cannot be checked: 403, and ?c binds nothing"
    :pattern "{:admin {:role :owner} :config ?c}"}

   {:name "Create"
    :description "[nil data] key = create, the value pattern binds fields of the new user"
    :pattern "{:users {[nil {:name \"Dave\" :email \"dave@example.com\" :role :user}] {:id ?id :name ?name}}}"}

   {:name "Update"
    :description "[query data] key = update, the value pattern binds fields of the updated post"
    :pattern "{:posts {[{:id 1} {:title \"Hello Patterns!\"}] {:title ?t :author ?a}}}"}

   {:name "Create + read"
    :description "Create a post and read the config in one pattern: the write runs first, then the read"
    :pattern "{:posts {[nil {:title \"Draft\" :author \"Carol\" :tags [\"draft\"]}] {:id ?id}} :config {:version ?v}}"}

   {:name "Read and write one key"
    :description "A write key is the only key of its map, so :posts is not also read: 422, and nothing runs"
    :pattern "{:posts {{:id 1} ?old [{:id 1} {:title \"New\"}] ?new}}"}

   {:name "Write next to an error"
    :description ":admin is forbidden, and the post is still created: the result shows both"
    :pattern "{:posts {[nil {:title \"Draft\" :author \"Carol\"}] {:id ?id}} :admin {:stats ?s}}"}

   {:name "Two writes"
    :description "Create a user and retitle a post, on two paths, in one pattern"
    :pattern "{:users {[nil {:name \"Erin\" :email \"erin@example.com\" :role :user}] {:id ?uid}} :posts {[{:id 2} {:title \"Retitled\"}] {:title ?t}}}"}

   {:name "Delete"
    :description "[query nil] key = delete. Use Reset in the Data panel to restore"
    :pattern "{:users {[{:id 2} nil] ?deleted}}"}

   {:name "Refused write"
    :description "The schema's write policy has no :admin? field: 403, and the user is not created"
    :pattern "{:users {[nil {:name \"Eve\" :email \"eve@example.com\" :role :user :admin? true}] ?u}}"}

   {:name "Read-back fails"
    :description "The update runs, but its read-back wants another title: the write's path holds the failure"
    :pattern "{:posts {[{:id 1} {:title \"Retitled\"}] {:title \"Other\"}}}"}

   {:name "Wrong value"
    :description "The write policy wants a string title: 422, and the post is not changed"
    :pattern "{:posts {[{:id 1} {:title 42}] ?p}}"}])

(def remote-examples
  [;; --- Basics: role-as-top-level API ---
   {:name "List all posts"
    :description "Read all blog posts as a guest (no auth needed)"
    :pattern "{:guest {:posts ?all}}"}

   {:name "Lookup by ID"
    :description "Find a specific post by its ID"
    :pattern "{:guest {:posts {{:post/id 2} ?post}}}"}

   {:name "Select fields"
    :description "Extract only title, author and tags from a post"
    :pattern "{:guest {:posts {{:post/id 4} {:post/title ?t :post/author ?a :post/tags ?tags}}}}"}

   {:name "Multiple posts"
    :description "Fetch two posts at once by ID"
    :pattern "{:guest {:posts {{:post/id 2} {:post/title ?t1} {:post/id 4} {:post/title ?t2}}}}"}

   ;; --- Sequences ---
   {:name "First tag"
    :description "Bind the first tag of a post"
    :pattern "{:guest {:posts {{:post/id 2} {:post/tags [?first ?rest*]}}}}"}

   {:name "All tags [?t+]"
    :description "Collect all tags — fails if vector is empty"
    :pattern "{:guest {:posts {{:post/id 2} {:post/tags [?t+]}}}}"}

   ;; --- Modifiers ---
   {:name "Wildcard (?_)"
    :description "Skip title, only extract tags"
    :pattern "{:guest {:posts {{:post/id 2} {:post/title ?_ :post/tags ?tags}}}}"}

   {:name "Default value"
    :description "Provide a fallback when a field is missing"
    :pattern "{:guest {:posts {{:post/id 2} {:post/featured? (?f :default false)}}}}"}

   {:name "Constraint (:when)"
    :description "Match only if the value passes a predicate"
    :pattern "{:guest {:posts {{:post/id 2} {:post/title (?t :when string?)}}}}"}

   ;; --- Auth-gated role ---
   {:name "Member without login"
    :description "Member requires login: an anonymous request gets 403 :forbidden"
    :pattern "{:member ?m}"}

   {:name "Guest write"
    :description "The schema declares no write for :guest: 403, and the post is not changed"
    :pattern "{:guest {:posts {[{:post/id 2} {:post/title \"Hacked\"}] ?p}}}"}

   {:name "Partial success"
    :description "Guest succeeds, member fails — response has both data and :errors"
    :pattern "{:guest {:posts {{:post/id 2} {:post/title ?t}}} :member {:me ?user}}"}

   ;; --- Schema validation ---
   {:name "Schema error"
    :description "Invalid key — server validates patterns against the schema"
    :pattern "{:guest {:posts2 ?all}}"}])

(defn examples-for-mode [mode]
  (case mode
    :remote remote-examples
    sandbox-examples))

(def syntax-reference
  [{:syntax "?x" :description "Bind value to x"}
   {:syntax "?_" :description "Wildcard (match any)"}
   {:syntax "?x?" :description "Optional (0-1)"}
   {:syntax "?x*" :description "Zero or more"}
   {:syntax "?x+" :description "One or more"}
   {:syntax "{}" :description "Map pattern"}
   {:syntax "[]" :description "Sequence pattern"}
   {:syntax ":when" :description "Predicate constraint"}
   {:syntax ":default" :description "Fallback value"}
   {:syntax "(?x* :take n)" :description "Up to n elements"}
   {:syntax "(?_ :skip n)" :description "Skip n elements"}
   {:syntax "(? :or a b)" :description "First that matches"}
   {:syntax "(? :not a)" :description "Anything but a"}
   {:syntax "(? :case ?k :k1 a)" :description "Name of the case"}
   {:syntax "(? :var ?x a)" :description "Match a, bind to x"}
   {:syntax "{[nil data] ?e}" :description "Create entity"}
   {:syntax "{[{:id 1} data] ?e}" :description "Update entity"}
   {:syntax "{[{:id 1} nil] ?ok}" :description "Delete entity"}])
