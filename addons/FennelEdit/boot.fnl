(local (name ns) ...)

(fn complain [what err]
  (print (.. "|cffff6060FennelEdit " what ": " (tostring err) "|r")))

(fn loader [addon]
  (let [path "/lisp/fe/load.fnl"
        mine (. addon.db.files path)
        shipped (. ns.compiled :fe.load)]
    (setfenv shipped addon.env)
    (if (not mine)
        (shipped :fe.load addon)
        (let [(ok value) (pcall ns.fennel.eval mine.text {:env addon.env :filename path} :fe.load addon)]
          (if ok value
              (do (complain path value)
                  (complain path "yours failed, running the shipped one")
                  (shipped :fe.load addon)))))))

(fn boot []
  (set _G.FennelEditDB (or _G.FennelEditDB {}))
  (let [addon {: name :db _G.FennelEditDB :fennel ns.fennel :shipped ns.shipped
               :compiled ns.compiled :tables {} :env (setmetatable {} {:__index _G})}]
    (set addon.db.files (or addon.db.files {}))
    (set ns.addon addon)
    (let [load (loader addon)
          startup (load.require :fe.startup)]
      (startup.run)
      (print "|cff88ccff/fnl|r FennelEdit ready: /fe opens it, C-h ? for help"))))

(fn try [what f]
  (let [(ok err) (pcall f)]
    (when (not ok) (complain what err))))

(fn desktop [verb]
  (fn [] ((. (ns.addon.env.require :fe.desktop) verb))))

(local frame (CreateFrame :Frame))
(frame:RegisterEvent :ADDON_LOADED)
(frame:RegisterEvent :PLAYER_LOGIN)
(frame:RegisterEvent :PLAYER_LOGOUT)
(frame:SetScript :OnEvent
                 (fn [self event loaded]
                   (case event
                     :ADDON_LOADED (when (= loaded name)
                                     (self:UnregisterEvent :ADDON_LOADED)
                                     (try "boot" boot))
                     :PLAYER_LOGIN (when ns.addon (try "desktop" (desktop :restore)))
                     :PLAYER_LOGOUT (when ns.addon (try "desktop" (desktop :save))))))
