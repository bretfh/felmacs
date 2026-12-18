(import-macros {: defmodule} :fe.macros)
(local editor (require :fe.editor))
(defmodule event :wow.event {:listeners {}})
(set event.frame (or event.frame (CreateFrame :Frame)))

(fn event.dispatch [name ...]
  (let [listeners (. event.listeners name)
        entries (icollect [key f (pairs (or listeners {}))] [key f])]
    (each [_ [key f] (ipairs entries)]
      (when (= f (. listeners key))
        (let [(ok err) (pcall f ...)]
          (when (not ok) (editor.log (.. key " " name ": " (tostring err)))))))))

(event.frame:SetScript :OnEvent (fn [_ name ...] (event.dispatch name ...)))

(fn event.on [name key f]
  "Subscribe by name and key. Returns an unsubscribe function."
  (when (not (. event.listeners name))
    (event.frame:RegisterEvent name)
    (tset event.listeners name {}))
  (let [listeners (. event.listeners name)]
    (tset listeners key f)
    (fn []
      (when (= f (. listeners key))
        (tset listeners key nil)
        (when (not (next listeners))
          (event.frame:UnregisterEvent name)
          (tset event.listeners name nil))))))

event
