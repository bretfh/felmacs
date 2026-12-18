(local (name ns) ...)

(fn complain [what err]
  (print (.. "|cffff6060Felmacs " what ": " (tostring err) "|r")))

(set ns.pending [])

(fn merge [p]
  (let [addon ns.addon
        pkg p.manifest.name]
    (each [path text (pairs p.shipped)] (tset addon.shipped path text))
    (each [module f (pairs p.compiled)] (tset addon.compiled module f))
    (set addon.registered (or addon.registered {}))
    (tset addon.registered pkg {:manifest p.manifest})))

(set _G.Felmacs
     {:register (fn [manifest shipped compiled]
                  (let [p {: manifest : shipped : compiled}]
                    (if ns.started
                        (do (merge p)
                            (let [package (ns.addon.env.require :fe.package)]
                              (when (package.wanted? manifest.name)
                                (package.try manifest.name))))
                        (table.insert ns.pending p))))})

(fn loader [addon]
  (let [path "/lisp/fe/load.fnl"
        mine (. addon.db.files path)
        code (. ns.compiled :fe.load)
        shipped (if (= :string (type code)) (assert (loadstring code (.. "@" path))) code)]
    (setfenv shipped addon.env)
    (if (not mine)
        (shipped :fe.load addon)
        (let [(ok value) (pcall ns.fennel.eval mine.text {:env addon.env :filename path} :fe.load addon)]
          (if ok value
              (do (complain path value)
                  (complain path "yours failed, running the shipped one")
                  (shipped :fe.load addon)))))))

(fn boot []
  (set _G.FelmacsDB (or _G.FelmacsDB {}))
  (let [addon {: name :db _G.FelmacsDB :fennel ns.fennel :shipped ns.shipped
               :compiled ns.compiled :tables {} :env (setmetatable {} {:__index _G})}]
    (set addon.db.files (or addon.db.files {}))
    (set ns.addon addon)
    (let [load (loader addon)
          startup (load.require :fe.startup)]
      (startup.run)
      (print "|cff88ccff/fnl|r Felmacs ready: /fe opens it, C-h ? for help"))))

(fn login []
  (each [_ p (ipairs ns.pending)] (merge p))
  (set ns.pending [])
  (set ns.started true)
  ((. (ns.addon.env.require :fe.package) :start))
  ((. (ns.addon.env.require :fe.desktop) :restore)))

(fn try [what f]
  (let [(ok err) (pcall f)]
    (when (not ok) (complain what err))))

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
                     :PLAYER_LOGIN (when ns.addon (try "login" login))
                     :PLAYER_LOGOUT (when ns.addon
                                      (try "desktop" (fn [] ((. (ns.addon.env.require :fe.desktop) :save))))))))
