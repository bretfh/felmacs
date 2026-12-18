(import-macros {: defmodule : defcommand} :fe.macros)
(local addon (require :fe.addon))
(local load (require :fe.load))
(local fs (require :fe.fs))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(defmodule startup :fe.startup)

(each [_ name (ipairs [:fe.minibuffer :fe.simple :fe.sexp :fe.indent :fe.files :fe.buffers :fe.help
                       :fe.isearch :fe.replace :fe.fennel-mode :fe.suggest :fe.repl :fe.xref :fe.dired :fe.kmacro :fe.condition :fe.debugger :fe.advice :fe.inspector :fe.package :fe.theme :fe.window :fe.view :fe.game :fe.minimap :fe.desktop :fe.explore :fe.tools :fe.notes])]
  (require name))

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
;; C-c C-z opens the REPL. Try (in-ns :hello.init) then (unit.snapshot :target).
;; M-x list-namespaces shows live code. M-x trace-events records game events.
;;
;; Help: C-h ? lists it all. C-h k a key, C-h f a command, C-h m this mode.
;;
;; Reload: C-c C-r reloads the module in this file without a UI reload,
;; M-x load-init reruns /init.fnl, M-x reload-ui (or /reload) reloads it all.
;; The editor itself is Fennel under /lisp/fe: open /lisp/fe/simple.fnl, change
;; a command, C-c C-r, and it is live. Delete your copy for the shipped one.
;; C-h f on any command says where it is defined.

(+ 1 2)
")

(fn report [what ok err]
  (when (not ok)
    (let [text (.. what ": " (tostring err))]
      (editor.log text)
      (print (.. "|cffff6060Felmacs " text "|r")))))

(defcommand load-init [b]
  "Run /init.fnl again."
  (load.run "/init.fnl")
  (editor.message "Ran /init.fnl"))

(fn startup.run []
  (set addon.db.autoload (or addon.db.autoload []))
  (when (not (fs.exists? "/init.fnl"))
    (fs.write "/init.fnl" init-text))
  (let [scratch (editor.create "*scratch*" scratch-text)]
    (set scratch.point (length scratch-text))
    (mode.set-major scratch :fennel)
    (set editor.current scratch))
  (each [k v (pairs {:editor editor :fs fs :mode mode :fennel (require :fennel)
                     :buffer (require :fe.buffer) :keymap (require :fe.keymap)
                     :command (require :fe.command)})]
    (tset load.env k v))
  (report "/init.fnl" (pcall load.run "/init.fnl"))
  (each [_ name (ipairs addon.db.autoload)]
    (report name (pcall load.require name))))

startup
