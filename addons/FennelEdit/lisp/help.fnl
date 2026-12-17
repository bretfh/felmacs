(local (addon ns) ...)
(local {: keymap : mode : editor} ns)

(fn def [name doc f] (editor.defcommand name f doc))

(fn describe [found]
  (if (= :string (type found))
      (let [c (. editor.commands found)]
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
  (let [out (flatten map nil [])]
    (table.sort out (fn [a b] (< (. a 1) (. b 1))))
    out))

(fn binding-lines [map seen]
  (icollect [_ [keys found] (ipairs (sorted-bindings map))]
    (when (not (. seen keys))
      (tset seen keys true)
      (string.format "  %-14s %s" keys (if (= :string (type found)) found "(function)")))))

(fn where-is [name]
  (let [out []]
    (each [_ m (ipairs (let [ms (mode.keymaps (or editor.previous editor.current))]
                         (table.insert ms editor.global)
                         ms))]
      (each [_ [keys found] (ipairs (sorted-bindings m))]
        (when (= found name) (table.insert out keys))))
    out))

(fn command-names []
  (let [names (icollect [name (pairs editor.commands)] name)]
    (table.sort names)
    names))

(fn describe-command [name]
  (let [c (. editor.commands name)]
    (if (not c)
        (editor.message (.. "No command " name))
        (let [keys (where-is name)]
          (editor.show "*Help*"
                       (.. name " is a command.\n\n"
                           (or c.doc "Not documented.") "\n\n"
                           (if (< 0 (length keys))
                               (.. "It is bound to " (table.concat keys ", ") ".")
                               (.. "It is not bound to a key; run it with M-x " name "."))
                           "\n"))))))

(def :describe-key "Read a key sequence and say what it runs."
  (fn [b]
    (editor.message "Describe key: ")
    (set editor.describing
         (fn [keys found]
           (if (= :string (type found))
               (describe-command found)
               (editor.message (.. keys " runs "
                                   (if (and (= nil found) (= 1 (length keys))) "self-insert" (describe found)))))))))

(def :describe-function "Read a command name and show its documentation."
  (fn [b] (editor.read "Describe command: " describe-command command-names)))

(def :where-is "Read a command name and list the keys that run it."
  (fn [b] (editor.read "Where is command: "
                       (fn [name]
                         (let [keys (where-is name)]
                           (editor.message (if (< 0 (length keys))
                                               (.. name " is on " (table.concat keys ", "))
                                               (.. name " is not on any key")))))
                       command-names)))

(def :apropos-command "List the commands whose name or documentation contains a word."
  (fn [b] (editor.read "Apropos command: "
                       (fn [word]
                         (editor.show "*Apropos*"
                                      (table.concat
                                       (icollect [_ name (ipairs (command-names))]
                                         (let [c (. editor.commands name)]
                                           (when (or (name:find word 1 true)
                                                     (and c.doc (: (c.doc:lower) :find (word:lower) 1 true)))
                                             (string.format "%-26s %s" name (or c.doc "")))))
                                       "\n"))))))

(def :describe-mode "Show the current major mode, its parents, minor modes and their keys."
  (fn [b]
    (let [seen {}
          minors (icollect [name on (pairs b.minor)] (when on (. mode.minors name)))
          parts []]
      (each [_ m (ipairs minors)]
        (table.insert parts (.. m.name " minor mode: " (or m.doc "") "\n"
                                (table.concat (binding-lines m.keymap seen) "\n"))))
      (let [chain (mode.chain b.mode)]
        (for [i (length chain) 1 -1]
          (let [m (. chain i)]
            (table.insert parts (.. m.name " mode" (if (= i (length chain)) "" " (parent)") ": "
                                    (or m.doc "") "\n"
                                    (table.concat (binding-lines m.keymap seen) "\n"))))))
      (editor.show "*Help*" (table.concat parts "\n\n")))))

(def :describe-bindings "List every key active in this buffer, nearest map first."
  (fn [b]
    (let [seen {}
          maps (mode.keymaps b)]
      (table.insert maps editor.global)
      (editor.show "*Help*"
                   (table.concat (icollect [_ m (ipairs maps)]
                                   (table.concat (binding-lines m seen) "\n"))
                                 "\n")))))

(def :help-for-help "Show the help keys."
  (fn [b]
    (editor.show "*Help*"
                 "Help keys (C-h then):

  k   describe-key        what does a key run?
  f   describe-function   what does a command do, and where is it bound?
  m   describe-mode       the modes of this buffer and their keys
  b   describe-bindings   every key active here
  w   where-is            which key runs a command?
  a   apropos-command     find commands by a word
  l   view-lossage        the last keys pressed
  ?   help-for-help       this list

Everything here is Fennel you can change: M-x find-file /init.fnl.
")))

(each [keys command (pairs {"C-h k" :describe-key "C-h f" :describe-function
                            "C-h w" :where-is "C-h a" :apropos-command
                            "C-h m" :describe-mode "C-h b" :describe-bindings
                            "C-h ?" :help-for-help "C-h C-h" :help-for-help})]
  (keymap.bind editor.global keys command))
