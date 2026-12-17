(local (addon ns) ...)

(local init-text
       ";; /init.fnl runs at every login, like an Emacs init file.
;; Change it, C-x C-s, then M-x load-init (or /reload).
")

(local scratch-text
       ";; *scratch*: Fennel you can evaluate. C-x C-e after a form runs it.
;;
;; C-x C-f  find a file      C-x C-s  save        C-x b  switch buffer
;; C-x C-b  list buffers     C-x k    close       M-x    run a command
;; C-SPC    mark   C-w kill  M-w copy  C-y yank   C-/    undo
;; C-g      cancel           Esc      give the keys back to the game
;;
;; Help: C-h ? lists it all. C-h k a key, C-h f a command, C-h m this mode.
;;
;; Reload: C-c C-r reloads the module in this file without a UI reload,
;; M-x load-init reruns /init.fnl, M-x reload-ui (or /reload) reloads it all.
;; The editor itself is Fennel under /lisp: open /lisp/commands.fnl, change it,
;; C-c C-r, and it is live. Delete your copy to go back to the shipped one.

(+ 1 2)
")

(fn ns.start []
  (set ns.db.autoload (or ns.db.autoload []))
  (when (not (ns.fs.exists? "/init.fnl"))
    (ns.fs.write "/init.fnl" init-text))
  (let [scratch (ns.editor.create "*scratch*" scratch-text)]
    (set scratch.point (length scratch-text))
    (ns.mode.set-major scratch :fennel)
    (set ns.editor.current scratch))
  (set ns.env.editor ns.editor)
  (each [_ path (ipairs ["/init.fnl"])]
    (let [(ok err) (pcall ns.run path)]
      (when (not ok) (ns.say (.. "|cffff6060" path ": " (tostring err) "|r")))))
  (each [_ name (ipairs ns.db.autoload)]
    (let [(ok err) (pcall ns.env.require name)]
      (when (not ok) (ns.say (.. "|cffff6060" name ": " (tostring err) "|r"))))))

(fn command [msg]
  (let [(verb arg) (msg:match "^%s*(%S*)%s*(.-)%s*$")]
    (case verb
      "" (ns.toggle)
      "ls" (each [_ name (ipairs (ns.fs.list (if (= arg "") "/" arg)))] (ns.say name))
      _ (ns.open verb))))

(set _G.SLASH_FENNELEDIT1 "/fe")
(tset SlashCmdList :FENNELEDIT
      (fn [msg]
        (let [(ok err) (pcall command msg)]
          (when (not ok) (ns.say (.. "|cffff6060/fe: " (tostring err) "|r"))))))

