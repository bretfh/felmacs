(import-macros {: defmodule : defcommand} :fe.macros)
(local fennel (require :fennel))
(local load (require :fe.load))
(local fs (require :fe.fs))
(local view (require :fe.view))
(defmodule game :fe.game)

(fn game.say [text]
  (print (.. "|cff88ccff/fnl|r " text)))

(fn report [ok ...]
  (if (not ok) (game.say (.. "|cffff6060" (tostring ...) "|r"))
      (= 0 (select "#" ...)) (game.say "ok")
      (for [i 1 (select "#" ...)]
        (let [value (select i ...)]
          (game.say (fennel.view value))))))

(fn game.eval [code]
  (report (pcall fennel.eval code (load.options "/fnl"))))

(fn game.fe [msg]
  (let [(verb arg) (msg:match "^%s*(%S*)%s*(.-)%s*$")]
    (case verb
      "" (view.toggle)
      "ls" (each [_ name (ipairs (fs.list (if (= arg "") "/" arg)))] (game.say name))
      _ (view.open verb))))

(defcommand reload-ui [b]
  "Reload the whole WoW UI; this also writes the fs to disk."
  (ReloadUI))

(set _G.SLASH_FNL1 "/fnl")
(tset SlashCmdList :FNL (fn [code] (game.eval code)))
(set _G.SLASH_FENNELEDIT1 "/fe")
(tset SlashCmdList :FENNELEDIT
      (fn [msg]
        (let [(ok err) (pcall game.fe msg)]
          (when (not ok) (game.say (.. "|cffff6060/fe: " (tostring err) "|r"))))))

game
