(local (addon ns) ...)
(local fennel ns.fennel)

(fn ns.say [text]
  (print (.. "|cff88ccff/fnl|r " text)))

(fn report [ok ...]
  (if (not ok) (ns.say (.. "|cffff6060" (tostring ...) "|r"))
      (= 0 (select "#" ...)) (ns.say "ok")
      (for [i 1 (select "#" ...)]
        (let [value (select i ...)]
          (ns.say (fennel.view value))))))

(fn ns.eval [code]
  (report (pcall fennel.eval code (ns.options "/fnl") addon ns)))

(set _G.SLASH_FNL1 "/fnl")
(tset SlashCmdList :FNL ns.eval)
