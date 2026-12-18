(ns hello.init
  (:require [wow.unit :as unit]
            [wow.chat :as chat]
            [fe.editor :as ed]))

;; Change false to true and press C-x C-e after the form to greet new targets.
(def greet-targets false)

(defvar greeted 0 "Number of greetings this session.")
(defvar visible false "Whether the target badge is visible.")

(defn greet [who]
  "Count a greeting and return its text."
  (set greeted (+ greeted 1))
  (.. "Hello, " who "!"))

(defslash say-hello "/hello" [msg]
  (chat.print (greet (if (= msg "") (unit.name :player) msg))))

(defevent greet-target :PLAYER_TARGET_CHANGED []
  (let [name (and greet-targets (unit.name :target))]
    (when name (chat.print (greet name)))))

(defsignal target [:PLAYER_TARGET_CHANGED :UNIT_HEALTH]
  (unit.snapshot :target))

(defview badge [:target]
  [:panel {:width 160 :offset [0 -40] :shown visible}
   [:text {:key :name} (or (?. target :name) "No target")]
   [:bar {:key :health :value (?. target :health) :max (?. target :max-health)}]])

(defcommand hello-badge [b]
  "Show or hide the hello package's target badge."
  (set visible (not visible))
  (badge)
  (ed.message (.. "Greeted " greeted " so far")))

(defkey toggle-badge "C-c b" :hello-badge)
