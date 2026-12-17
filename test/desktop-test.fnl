(fn [{: check : req : fire : run-timers : addon : reloads}]
  (local e (req :fe.editor))
  (local mode (req :fe.mode))
  (let [b (e.create "keep" "kept text")]
    (set b.point 4)
    (mode.set-major b :fennel)
    (e.switch b)
    (fire :PLAYER_LOGOUT)
    (check "logout saves the desktop" (= addon.db.desktop.current "keep"))
    (set b.text "lost")
    (set e.current (e.get "*scratch*"))
    (fire :PLAYER_LOGIN)
    (run-timers)
    (check "the desktop survives a reload"
           (and (= b.text "kept text") (= b.point 4) (= b.mode :fennel) (= e.current b)
                (= (reloads) 0)))))
