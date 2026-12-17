(local (addon ns) ...)

(local core [:fs :load :buffer :keymap :mode :editor :syntax :commands :help :repl :view
             :desktop :main])

(fn complain [what err]
  (print (.. "|cffff6060FennelEdit " what ": " (tostring err) "|r")))

(fn load-core [name]
  (let [path (.. "/lisp/" name ".fnl")
        mine (. ns.db.files path)]
    (if mine
        (let [(ok err) (pcall ns.fennel.eval mine.text {:env ns.env :filename path} addon ns)]
          (when (not ok)
            (complain path err)
            (complain path "yours failed, running the shipped one")
            ((. ns.compiled name) addon ns)))
        ((. ns.compiled name) addon ns))
    (when ns.modules (tset ns.modules (.. "lisp." name) true))))

(fn boot []
  (set _G.FennelEditDB (or _G.FennelEditDB {}))
  (set ns.db _G.FennelEditDB)
  (set ns.db.files (or ns.db.files {}))
  (each [_ name (ipairs core)]
    (let [(ok err) (pcall load-core name)]
      (when (not ok) (complain (.. "/lisp/" name ".fnl") err))))
  (ns.start)
  (print "|cff88ccff/fnl|r FennelEdit ready: /fe opens it, C-h ? for help"))

(fn try [what f ...]
  (let [(ok err) (pcall f ...)]
    (when (not ok) (complain what err))))

(local frame (CreateFrame :Frame))
(frame:RegisterEvent :ADDON_LOADED)
(frame:RegisterEvent :PLAYER_LOGIN)
(frame:RegisterEvent :PLAYER_LOGOUT)
(frame:SetScript :OnEvent
                 (fn [self event name]
                   (case event
                     :ADDON_LOADED (when (= name addon)
                                     (self:UnregisterEvent :ADDON_LOADED)
                                     (try "boot" boot))
                     :PLAYER_LOGIN (try "desktop" ns.desktop.restore)
                     :PLAYER_LOGOUT (try "desktop" ns.desktop.save))))
