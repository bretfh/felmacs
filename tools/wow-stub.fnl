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

(fn install [build]
  (let [w {:frames [] :printed [] :named {} :timers [] :cancelled [] :hooked {}
           :reloads 0 :ctrl false :alt false :shift false :width 720 :height 480
           :real-print print : read}]
    (fn stub []
      (let [o {:events {} :scripts {} :text "" :shown true :height w.height :width w.width}]
        (fn o.RegisterEvent [self event] (tset self.events event true))
        (fn o.UnregisterEvent [self event] (tset self.events event nil))
        (fn o.UnregisterAllEvents [self] (set self.events {}))
        (fn o.SetScript [self what handler] (tset self.scripts what handler))
        (fn o.GetScript [self what] (. self.scripts what))
        (fn o.SetText [self text] (set self.text text))
        (fn o.GetText [self] self.text)
        (fn o.CreateFontString [self] (stub))
        (fn o.CreateTexture [self] (stub))
        (fn o.Show [self] (set self.shown true))
        (fn o.Hide [self] (set self.shown false))
        (fn o.IsShown [self] self.shown)
        (fn o.GetHeight [self] self.height)
        (fn o.GetWidth [self] self.width)
        (fn o.SetFocus [self] (set self.focus true))
        (fn o.ClearFocus [self] (set self.focus false))
        (fn o.HasFocus [self] self.focus)
        (fn o.GetStringWidth [self] (* 7.8 (length self.text)))
        (setmetatable o {:__index (fn [_ k] (when (and (= :string (type k)) (k:match "^%u")) (fn [])))})))
    (set w.stub stub)
    (set _G.CreateFrame (fn [kind name]
                          (let [f (stub)]
                            (table.insert w.frames f)
                            (when name (tset _G name f) (tset w.named name true))
                            f)))
    (set _G.SlashCmdList {})
    (set _G.UIParent (stub))
    (set _G.ChatFontNormal {})
    (set _G.IsControlKeyDown (fn [] w.ctrl))
    (set _G.IsAltKeyDown (fn [] w.alt))
    (set _G.IsShiftKeyDown (fn [] w.shift))
    (set _G.time os.time)
    (set _G.InCombatLockdown (fn [] false))
    (set _G.debugstack (fn [] "[stack]"))
    (set _G.ReloadUI (fn [] (set w.reloads (+ w.reloads 1))))
    (fn timer-handle [] (let [h {}] (fn h.Cancel [] (table.insert w.cancelled h)) h))
    (set _G.C_Timer {:After (fn [_ f] (table.insert w.timers f))
                     :NewTimer (fn [] (timer-handle))
                     :NewTicker (fn [] (timer-handle))})
    (set _G.hooksecurefunc (fn [name f]
                             (tset w.hooked name (+ 1 (or (. w.hooked name) 0)))
                             (let [orig (. _G name)]
                               (tset _G name (fn [...] (let [r (orig ...)] (f ...) r))))))
    (set _G.UnitName (fn [unit] (if (= unit :player) "Me" "Target")))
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
        (when (. frame.events event)
          ((. frame.scripts :OnEvent) frame event ...))))
    (fn w.addons []
      (let [p (io.popen (.. "ls '" build "'"))
            names (icollect [n (p:lines)] (when (n:match "^Felmacs%-") n))]
        (p:close)
        names))
    w))

{: install : read}
