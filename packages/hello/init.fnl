(import-macros {: defmodule : defcommand} :fe.macros)
(local package (require :fe.package))
(local editor (require :fe.editor))
(local pkg (package.context :hello))
(defmodule hello :hello.init {:greeted 0})

(fn hello.greet [who]
  (set hello.greeted (+ hello.greeted 1))
  (.. "Hello, " who "!"))

(pkg:slash "/hello"
           (fn [msg]
             (print (hello.greet (if (= msg "") (UnitName :player) msg)))))

(pkg:on :PLAYER_TARGET_CHANGED
        (fn []
          (let [target (UnitName :target)]
            (when target (print (hello.greet target))))))

(local badge (pkg:frame :badge))
(when (not badge.label)
  (badge:SetSize 160 24)
  (badge:SetPoint :TOP 0 -40)
  (set badge.label (badge:CreateFontString nil :OVERLAY :GameFontNormal))
  (badge.label:SetAllPoints))
(badge.label:SetText "hello, from a package")
(badge:Hide)

(defcommand hello-badge [b]
  "Show or hide the hello package's badge at the top of the screen."
  (if (badge:IsShown) (badge:Hide) (badge:Show))
  (editor.message (.. "Greeted " hello.greeted " so far")))

(pkg:bind editor.global "C-c b" :hello-badge)

hello
