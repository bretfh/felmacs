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
                (= (reloads) 0))))
  (let [fs (req :fe.fs)
        desktop (req :fe.desktop)
        path "/pkg/hello/init.fnl"
        live (fs.read path)
        d ((. (req :fe.dired) :open) "/pkg/hello")
        b (e.visit path)
        edits "*edits /pkg/hello/init.fnl*"]
    (set b.text "unsaved old source")
    (set b.modified true)
    (set b.point 5)
    (set d.text "  /pkg/hello:\n  s old.fnl")
    (set d.point 0)
    (desktop.save)
    (e.kill b)
    (e.kill d)
    (desktop.restore)
    (check "restored Dired rebuilds the listing and its entries"
           (and (e.current.text:find "s init.fnl") (= e.current.dired-dir "/pkg/hello")))
    (e.keys-in "n RET")
    (check "Dired RET preserves an unsaved buffer across an addon update"
           (and (= e.current.file path) (= e.current.text "unsaved old source") e.current.modified))
    (e.run :revert-buffer)
    (check "revert suggests keeping edits" (and e.current.modified (e.echo:find "stash%-and%-revert")))
    (e.run :stash-and-revert)
    (check "stash-and-revert shows updated source without writing a file"
           (and (= e.current.text live) (not e.current.modified) (not (fs.mine? path))))
    (set e.current.text "second edit")
    (set e.current.modified true)
    (e.run :stash-and-revert)
    (desktop.save)
    (e.kill (e.get edits))
    (desktop.restore)
    (let [copy (e.get edits)]
      (check "stashed edits survive another login and a second stash"
             (and (= copy.text "unsaved old source") (= copy.point 5) copy.modified (not copy.file)
                  (= (. (e.get (.. edits "<2>")) :text) "second edit"))))))
