(local (addon ns) ...)

(local frame (CreateFrame :Frame))
(frame:RegisterEvent :PLAYER_LOGIN)
(frame:SetScript :OnEvent
                 (fn []
                   (print (.. "|cff88ccff" addon "|r: compiled Fennel is running on " _VERSION))))

(set _G.SLASH_FENNELHELLO1 "/hello")
(tset SlashCmdList :FENNELHELLO
      (fn [msg] (print (.. "hello from compiled Fennel: " msg))))
