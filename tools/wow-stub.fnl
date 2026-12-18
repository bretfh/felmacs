(local open io.open)

(fn read [path]
  (let [f (assert (open path))
        text (f:read "*a")]
    (f:close)
    text))

(fn toc-files [dir name]
  (icollect [line (string.gmatch (read (.. dir "/" name ".toc")) "[^\r\n]+")]
    (when (and (not= "#" (line:sub 1 1)) (line:match "%S"))
      line)))

(fn install [build ?compiler]
  (let [w {:frames [] :printed [] :named {} :timers [] :cancelled [] :hooked {}
           :reloads 0 :ctrl false :alt false :shift false :width 720 :height 480
           :real-print print : read}]
    (fn stub []
      (let [o {:events {} :scripts {} :text "" :shown true :height w.height :width w.width}]
        (fn o.RegisterEvent [self event] (tset self.events event true))
        (fn o.UnregisterEvent [self event] (tset self.events event nil))
        (fn o.RegisterAllEvents [self] (set self.all-events true))
        (fn o.UnregisterAllEvents [self] (set self.events {}) (set self.all-events false))
        (fn o.SetScript [self what handler] (tset self.scripts what handler))
        (fn o.HookScript [self what handler]
          (let [prev (. self.scripts what)]
            (self:SetScript what (fn [...] (when prev (prev ...)) (handler ...)))))
        (fn o.GetScript [self what] (. self.scripts what))
        (fn o.SetText [self text] (set self.text text))
        (fn o.GetText [self] self.text)
        (fn o.CreateFontString [self] (stub))
        (fn o.CreateTexture [self] (stub))
        (fn o.Show [self] (set self.shown true))
        (fn o.Hide [self] (set self.shown false))
        (fn o.IsShown [self] self.shown)
        (fn o.SetSize [self width height] (set self.width width) (set self.height height))
        (fn o.SetPoint [self anchor parent relative x y]
          (when (and (= anchor :CENTER) (= relative :CENTER))
            (set self.anchor-x x)
            (set self.anchor-y y))
          (when (and (= anchor :TOPLEFT) (= relative :TOPLEFT))
            (set self.offset-y (- y))))
        (fn o.GetHeight [self] self.height)
        (fn o.GetWidth [self] self.width)
        (fn o.SetFocus [self] (set self.focus true))
        (fn o.ClearFocus [self] (set self.focus false))
        (fn o.HasFocus [self] self.focus)
        (fn o.GetStringWidth [self] (* 7.8 (length self.text)))
        (setmetatable o {:__index (fn [_ k] (when (and (= :string (type k)) (k:match "^%u")) (fn [])))})))
    (set w.stub stub)
    (set _G.CreateFrame (fn [kind name parent]
                          (let [f (stub)]
                            (set f.parent parent)
                            (set f.GetName (fn [] name))
                            (set f.GetObjectType (fn [] kind))
                            (set f.GetChildren (fn [] ((or table.unpack _G.unpack)
                                                     (icollect [_ child (ipairs w.frames)]
                                                       (when (= child.parent f) child)))))
                            (table.insert w.frames f)
                            (when name (tset _G name f) (tset w.named name true))
                            f)))
    (set _G.SlashCmdList {})
    (set _G.UIParent (_G.CreateFrame :Frame :UIParent))
    (set _G.GetMouseFocus (fn [] (or _G.FelmacsWindow _G.UIParent)))
    (set _G.ChatFontNormal {})
    (set _G.IsControlKeyDown (fn [] w.ctrl))
    (set _G.IsAltKeyDown (fn [] w.alt))
    (set _G.IsShiftKeyDown (fn [] w.shift))
    (set _G.time os.time)
    (set _G.InCombatLockdown (fn [] false))
    (set _G.debugstack (fn [] "[stack]"))
    (set _G.ReloadUI (fn [] (set w.reloads (+ w.reloads 1))))
    (set w.now 0)
    (set w.scheduled {})
    (fn schedule [seconds f repeat?]
      (assert (< 0 seconds) "timer interval must be positive")
      (let [h {:at (+ w.now seconds) : seconds : f : repeat?}]
        (fn h.Cancel []
          (tset w.scheduled h nil)
          (table.insert w.cancelled h))
        (tset w.scheduled h true)
        h))
    (fn w.advance [seconds]
      (let [until-time (+ w.now seconds)]
        (var running true)
        (while running
          (let [next-h (accumulate [best nil h (pairs w.scheduled)]
                         (if (and (<= h.at until-time) (or (not best) (< h.at best.at))) h best))]
            (if next-h
                (do (set w.now next-h.at)
                    (if next-h.repeat? (set next-h.at (+ w.now next-h.seconds))
                        (tset w.scheduled next-h nil))
                    (next-h.f next-h))
                (set running false))))
        (set w.now until-time)))
    (set _G.C_Timer {:After (fn [_ f] (table.insert w.timers f))
                     :NewTimer (fn [s f] (schedule s f false))
                     :NewTicker (fn [s f] (schedule s f true))})
    (set _G.hooksecurefunc (fn [name f]
                             (tset w.hooked name (+ 1 (or (. w.hooked name) 0)))
                             (let [orig (. _G name)]
                               (tset _G name (fn [...] (let [r (orig ...)] (f ...) r))))))
    (set w.units {:player {:name "Me" :health 100 :max-health 100 :level 60}
                  :target {:name "Target" :health 75 :max-health 100 :level 12 :hostile true}})
    (set _G.UnitExists (fn [id] (not= nil (. w.units id))))
    (set _G.UnitName (fn [id] (?. w.units id :name)))
    (set _G.UnitHealth (fn [id] (?. w.units id :health)))
    (set _G.UnitHealthMax (fn [id] (?. w.units id :max-health)))
    (set _G.UnitLevel (fn [id] (?. w.units id :level)))
    (set _G.UnitIsDeadOrGhost (fn [id] (?. w.units id :dead)))
    (set _G.UnitCanAttack (fn [_ id] (?. w.units id :hostile)))
    (fn w.target [snapshot]
      (tset w.units :target snapshot)
      (w.fire :PLAYER_TARGET_CHANGED))
    (fn w.run-timers []
      (let [now (icollect [_ f (ipairs w.timers)] f)]
        (each [i (ipairs w.timers)] (tset w.timers i nil))
        (each [_ f (ipairs now)] (f))))
    (fn w.quiet []
      (set _G.print (fn [...] (table.insert w.printed (table.concat (icollect [_ v (ipairs [...])] (tostring v)) " ")))))
    (set _G.print (fn [...] (let [line (table.concat (icollect [_ v (ipairs [...])] (tostring v)) " ")]
                              (table.insert w.printed line)
                              (w.real-print line))))
    (fn w.load-addon [name]
      (let [dir (.. build "/" name)
            ns {}]
        (each [_ file (ipairs (toc-files dir name))]
          (let [chunk (assert (loadstring (read (.. dir "/" file)) (.. "@" name "/" file)))]
            (chunk name ns)))
        (each [_ frame (ipairs w.frames)]
          (when (. frame.events :ADDON_LOADED)
            ((. frame.scripts :OnEvent) frame :ADDON_LOADED name)))
        ns))
    (fn w.fire [event ...]
      (each [_ frame (ipairs w.frames)]
        (when (or frame.all-events (. frame.events event))
          ((. frame.scripts :OnEvent) frame event ...))))
    (fn w.addons []
      (let [p (io.popen (.. "ls '" build "'"))
            names (icollect [n (p:lines)] (when (n:match "^Felmacs%-") n))]
        (p:close)
        names))
    (when ?compiler ((?compiler.dofile "tools/source.fnl") w ?compiler read))
    w))

{: install : read}
