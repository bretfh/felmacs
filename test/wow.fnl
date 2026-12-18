(local exit os.exit)
(local [build sv-file & tests] arg)
(local stub-chunk (assert (loadfile (.. build "/tools/wow-stub.lua"))))
(local {: install : read} (stub-chunk))
(local w (install build))
(local real-print w.real-print)

(when sv-file
  ((assert (loadstring (read sv-file)))))

(local host-debug debug)
(local suites (icollect [_ name (ipairs tests)]
                (assert (loadstring (read (.. build "/tools/" name ".lua")) name))))

(local wow-os {:time os.time :date os.date :clock os.clock :difftime os.difftime})
(each [_ name (ipairs [:io :package :require :debug :dofile :loadfile :module])]
  (tset _G name nil))
(set _G.os wow-os)

;; The terminal also uses the stub, but only the game has a minimap.
(set _G.Minimap (w.stub))
(_G.Minimap:SetSize 140 140)
(set _G.Minimap.GetFrameLevel (fn [] 2))
(set _G.Minimap.GetEffectiveScale (fn [] 0.75))
(set _G.Minimap.GetCenter (fn [] (values 200 100)))
(set _G.GetCursorPosition (fn [] (values 240 75)))
(set _G.GameTooltip (w.stub))

(local before (collect [k (pairs _G)] k true))

(w.load-addon :FennelHello)
(local edit (w.load-addon :Felmacs))
(w.load-addon :Felmacs-hello)
(w.fire :PLAYER_LOGIN)

(local results [])
(fn check [what ok]
  (real-print (.. (if ok "ok   " "FAIL ") what))
  (table.insert results (not (not ok))))

(fn printed? [pattern]
  (accumulate [found false _ line (ipairs w.printed)]
    (or found (not= nil (line:find pattern)))))

(fn key [k ?mods]
  (set w.ctrl (= ?mods :C))
  (set w.alt (= ?mods :M))
  (let [box _G.FelmacsInput]
    (box.scripts.OnKeyDown box k)
    (set w.ctrl false)
    (set w.alt false)))

(fn typed [text]
  (let [box _G.FelmacsInput]
    (each [c (text:gmatch ".")]
      (box.scripts.OnKeyDown box (if (c:match "%a") (c:upper) (= c " ") :SPACE c))
      (set box.text c)
      (box.scripts.OnTextChanged box true)
      (w.run-timers))))

(local t {: check : printed? :fire w.fire :advance w.advance :target w.target :units w.units :run-timers w.run-timers : key : typed
          :cancelled w.cancelled :hooked w.hooked
          :addon edit.addon :req edit.addon.env.require
          :reloads (fn [] w.reloads) : host-debug})

(each [_ suite (ipairs suites)]
  (let [(ok err) (pcall (suite) t)]
    (when (not ok) (check (.. "suite raised: " (tostring err)) false))))

(local leaked (icollect [k (pairs _G)]
                (when (and (not (. before k)) (not (. w.named k)) (not (k:match "^SLASH_")) (not= k "Felmacs"))
                  k)))
(real-print (.. "globals leaked: " (if (= 0 (length leaked)) "none" (table.concat leaked ", "))))
(each [_ ok (ipairs results)]
  (when (not ok) (exit 1)))
(when (< 0 (length leaked)) (exit 1))
