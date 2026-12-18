(local open io.open)
(local exit os.exit)
(local [build sv-file & tests] arg)

(fn read [path]
  (let [f (assert (open path))
        text (f:read "*a")]
    (f:close)
    text))

(fn toc-files [dir name]
  (icollect [line (string.gmatch (read (.. dir "/" name ".toc")) "[^\r\n]+")]
    (when (and (not= "#" (line:sub 1 1)) (line:match "%S"))
      line)))

(local frames [])
(local printed [])

(fn stub []
  (let [o {:events {} :scripts {} :text "" :shown true :height 480}]
    (fn o.RegisterEvent [self event] (tset self.events event true))
    (fn o.UnregisterEvent [self event] (tset self.events event nil))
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
    (fn o.SetFocus [self] (set self.focus true))
    (fn o.ClearFocus [self] (set self.focus false))
    (fn o.HasFocus [self] self.focus)
    (fn o.GetStringWidth [self] (* 7.8 (length self.text)))
    (setmetatable o {:__index (fn [_ k] (when (and (= :string (type k)) (k:match "^%u")) (fn [])))})))

(local named {})
(set _G.CreateFrame (fn [kind name]
                      (let [f (stub)]
                        (table.insert frames f)
                        (when name (tset _G name f) (tset named name true))
                        f)))
(set _G.SlashCmdList {})
(set _G.UIParent (stub))
(set _G.ChatFontNormal {})
(var ctrl false)
(var alt false)
(set _G.IsControlKeyDown (fn [] ctrl))
(set _G.IsAltKeyDown (fn [] alt))
(set _G.IsShiftKeyDown (fn [] false))
(set _G.time os.time)
(set _G.InCombatLockdown (fn [] false))
(set _G.debugstack (fn [] "[stack]"))
(var reloads 0)
(set _G.ReloadUI (fn [] (set reloads (+ reloads 1))))
(local timers [])
(local cancelled [])
(fn timer-handle [] (let [h {}] (fn h.Cancel [] (table.insert cancelled h)) h))
(set _G.C_Timer {:After (fn [_ f] (table.insert timers f))
                 :NewTimer (fn [] (timer-handle))
                 :NewTicker (fn [] (timer-handle))})
(local hooked {})
(set _G.hooksecurefunc (fn [name f]
                         (tset hooked name (+ 1 (or (. hooked name) 0)))
                         (let [orig (. _G name)]
                           (tset _G name (fn [...] (let [r (orig ...)] (f ...) r))))))
(set _G.UnitName (fn [unit] (if (= unit :player) "Me" "Target")))
(fn run-timers []
  (let [now (icollect [_ f (ipairs timers)] f)]
    (each [i (ipairs timers)] (tset timers i nil))
    (each [_ f (ipairs now)] (f))))
(local real-print print)
(set _G.print (fn [...] (let [line (table.concat (icollect [_ v (ipairs [...])] (tostring v)) " ")]
                          (table.insert printed line)
                          (real-print line))))

(when sv-file
  ((assert (loadstring (read sv-file)))))

(local wow-os {:time os.time :date os.date :clock os.clock :difftime os.difftime})
(each [_ name (ipairs [:io :package :require :debug :dofile :loadfile :module])]
  (tset _G name nil))
(set _G.os wow-os)

(local before (collect [k (pairs _G)] k true))

(fn load-addon [name]
  (let [dir (.. build "/" name)
        ns {}]
    (each [_ file (ipairs (toc-files dir name))]
      (let [chunk (assert (loadstring (read (.. dir "/" file)) (.. "@" name "/" file)))]
        (chunk name ns)))
    (each [_ frame (ipairs frames)]
      (when (. frame.events :ADDON_LOADED)
        ((. frame.scripts :OnEvent) frame :ADDON_LOADED name)))
    ns))

(local suites (icollect [_ name (ipairs tests)]
                (assert (loadstring (read (.. build "/tools/" name ".lua")) name))))

(load-addon :FennelHello)
(local edit (load-addon :FennelEdit))
(load-addon :FE-hello)

(fn fire [event]
  (each [_ frame (ipairs frames)]
    (when (. frame.events event)
      ((. frame.scripts :OnEvent) frame event))))

(fire :PLAYER_LOGIN)

(local results [])
(fn check [what ok]
  (real-print (.. (if ok "ok   " "FAIL ") what))
  (table.insert results (not (not ok))))

(fn printed? [pattern]
  (accumulate [found false _ line (ipairs printed)]
    (or found (not= nil (line:find pattern)))))

(fn key [k ?mods]
  (set ctrl (= ?mods :C))
  (set alt (= ?mods :M))
  (let [box _G.FennelEditInput]
    (box.scripts.OnKeyDown box k)
    (set ctrl false)
    (set alt false)))

(fn typed [text]
  (let [box _G.FennelEditInput]
    (each [c (text:gmatch ".")]
      (box.scripts.OnKeyDown box (if (c:match "%a") (c:upper) (= c " ") :SPACE c))
      (set box.text c)
      (box.scripts.OnTextChanged box true)
      (run-timers))))

(local t {: check : printed? : fire : run-timers : key : typed : cancelled : hooked
          :addon edit.addon :req edit.addon.env.require
          :reloads (fn [] reloads)})

(each [_ suite (ipairs suites)]
  (let [(ok err) (pcall (suite) t)]
    (when (not ok) (check (.. "suite raised: " (tostring err)) false))))

(local leaked (icollect [k (pairs _G)]
                (when (and (not (. before k)) (not (. named k)) (not (k:match "^SLASH_")) (not= k "FennelEdit"))
                  k)))
(real-print (.. "globals leaked: " (if (= 0 (length leaked)) "none" (table.concat leaked ", "))))
(each [_ ok (ipairs results)]
  (when (not ok) (exit 1)))
(when (< 0 (length leaked)) (exit 1))
