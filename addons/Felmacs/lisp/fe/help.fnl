(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local keymap (require :fe.keymap))
(local mode (require :fe.mode))
(local command (require :fe.command))
(local custom (require :fe.custom))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(defmodule help :fe.help)

(fn describe [found]
  (if (= :string (type found))
      (let [c (command.get found)]
        (.. found (if (and c c.doc) (.. ": " c.doc) "")))
      (= :function (type found)) "an anonymous function"
      "nothing"))

(fn flatten [map prefix out]
  (each [k v (pairs map.bindings)]
    (let [keys (if prefix (.. prefix " " k) k)]
      (if (keymap.keymap? v)
          (flatten v keys out)
          (table.insert out [keys v]))))
  out)

(fn sorted-bindings [map]
  (doto (flatten map nil []) (table.sort (fn [a b] (< (. a 1) (. b 1))))))

(fn binding-lines [map seen]
  (icollect [_ [keys found] (ipairs (sorted-bindings map))]
    (when (not (. seen keys))
      (tset seen keys true)
      (string.format "  %-14s %s" keys (if (= :string (type found)) found "(function)")))))

(fn help.where-is [name]
  (let [out []]
    (each [_ m (ipairs (editor.active-maps (or editor.previous editor.current)))]
      (each [_ [keys found] (ipairs (sorted-bindings m))]
        (when (= found name) (table.insert out keys))))
    out))

(fn defined-in [x]
  (if x.file (.. "Defined in " x.file (if x.line (.. " line " x.line) "") ".\n") ""))

(fn help.describe-command [name]
  (let [c (command.get name)]
    (if (not c)
        (editor.message (.. "No command " name))
        (let [keys (help.where-is name)]
          (editor.show "*Help*"
                       (.. name " is a command.\n\n"
                           (or c.doc "Not documented.") "\n\n"
                           (if (< 0 (length keys))
                               (.. "It is bound to " (table.concat keys ", ") ".")
                               (.. "It is not bound to a key; run it with M-x " name "."))
                           "\n"
                           (let [advised ((. (require :fe.advice) :of) name)]
                             (if (< 0 (length advised)) (.. "Advice: " (table.concat advised ", ") ".\n") ""))
                           (defined-in c)))))))

(fn help.describe-variable [name]
  (let [v (. custom.vars name)]
    (if (not v)
        (editor.message (.. "No variable " name))
        (editor.show "*Help*"
                     (.. name " is a" (if v.custom "n option" " variable")
                         (if v.type (.. " of type " v.type) "") ".\n\n"
                         "Its value is " (tostring (custom.get name)) ".\n\n"
                         (or v.doc "Not documented.") "\n\n"
                         (if v.custom "Change it with M-x set-variable; the change is kept.\n" "")
                         (defined-in v))))))

(defcommand describe-key [b]
  "Read a key sequence and say what it runs."
  (editor.message "Describe key: ")
  (set editor.describing
       (fn [keys found]
         (if (= :string (type found))
             (help.describe-command found)
             (editor.message (.. keys " runs "
                                 (if (and (= nil found) (= 1 (length keys))) "self-insert" (describe found))))))))

(defcommand describe-function [b]
  "Read a command name and show its documentation and where it is defined."
  (minibuffer.read "Describe command: " help.describe-command command.names {:require true :history :command}))

(defcommand describe-variable [b]
  "Read a variable name and show its value and documentation."
  (minibuffer.read "Describe variable: " help.describe-variable custom.names {:require true :history :variable}))

(defcommand set-variable [b]
  "Set a variable. An option keeps its new value across logins."
  (minibuffer.read "Set variable: "
                   (fn [name]
                     (minibuffer.read (.. "Set " name " to (Fennel): ")
                                      (fn [text]
                                        (let [fennel (require :fennel)
                                              value (fennel.eval text {:env (. (require :fe.load) :env)})]
                                          (custom.set name value)
                                          (editor.message (.. name " is " (fennel.view value)))))))
                   custom.names {:require true :history :variable}))

(defcommand where-is [b]
  "Read a command name and list the keys that run it."
  (minibuffer.read "Where is command: "
                   (fn [name]
                     (let [keys (help.where-is name)]
                       (editor.message (if (< 0 (length keys))
                                           (.. name " is on " (table.concat keys ", "))
                                           (.. name " is not on any key")))))
                   command.names {:require true :history :command}))

(defcommand apropos-command [b]
  "List the commands whose name or documentation contains a word."
  (minibuffer.read "Apropos command: "
                   (fn [word]
                     (editor.show "*Apropos*"
                                  (table.concat
                                   (icollect [_ name (ipairs (command.names))]
                                     (let [c (command.get name)]
                                       (when (or (name:find word 1 true)
                                                 (and c.doc (: (c.doc:lower) :find (word:lower) 1 true)))
                                         (string.format "%-26s %s" name (or c.doc "")))))
                                   "\n")))))

(defcommand describe-mode [b]
  "Show the current major mode, its parents, minor modes and their keys."
  (let [seen {}
        parts []]
    (each [name on (pairs b.minor)]
      (let [m (. mode.minors name)]
        (when (and on m)
          (table.insert parts (.. m.name " minor mode: " (or m.doc "") "\n"
                                  (table.concat (binding-lines m.keymap seen) "\n"))))))
    (let [chain (mode.chain b.mode)]
      (for [i (length chain) 1 -1]
        (let [m (. chain i)]
          (table.insert parts (.. m.name " mode" (if (= i (length chain)) "" " (parent)") ": "
                                  (or m.doc "") "\n"
                                  (table.concat (binding-lines m.keymap seen) "\n"))))))
    (editor.show "*Help*" (table.concat parts "\n\n"))))

(defcommand describe-bindings [b]
  "List every key active in this buffer, nearest map first."
  (let [seen {}]
    (editor.show "*Help*"
                 (table.concat (icollect [_ m (ipairs (editor.active-maps b))]
                                 (table.concat (binding-lines m seen) "\n"))
                               "\n"))))

(defcommand view-lossage [b]
  "Show the last keys pressed; * marks keys the input box handled."
  (editor.show "*Help*" (table.concat editor.lossage " ")))

(defcommand view-echo-area-messages [b]
  "Show *Messages*: every message so far, with the full text of errors."
  (editor.switch (or (editor.get "*Messages*") (do (editor.log "") (editor.get "*Messages*")))))

(defcommand help-for-help [b]
  "Show the help keys."
  (editor.show "*Help*"
               "Help keys (C-h then):

  k   describe-key        what does a key run?
  f   describe-function   what does a command do, where is it bound and defined?
  v   describe-variable   a variable's value and documentation
  m   describe-mode       the modes of this buffer and their keys
  b   describe-bindings   every key active here
  w   where-is            which key runs a command?
  o   describe-symbol     a command, variable or function: docs and where it is defined
  a   apropos-command     find commands by a word
  l   view-lossage        the last keys pressed
  e   view-echo-area-messages   *Messages*, errors in full
  ?   help-for-help       this list

The editor is Fennel under /lisp/fe: C-x C-f /lisp/fe/simple.fnl.
"))

(defkeys editor.global
  "C-h k" :describe-key "C-h f" :describe-function "C-h v" :describe-variable
  "C-h w" :where-is "C-h a" :apropos-command
  "C-h m" :describe-mode "C-h b" :describe-bindings
  "C-h l" :view-lossage "C-h e" :view-echo-area-messages
  "C-h ?" :help-for-help "C-h C-h" :help-for-help)

help
