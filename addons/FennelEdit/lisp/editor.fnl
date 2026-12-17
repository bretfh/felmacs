(local (addon ns) ...)
(local {: buffer : keymap : mode} ns)

(local editor (or ns.editor {}))
(each [k v (pairs {:buffers {} :order [] :keys [] :kill-ring [] :echo "" :commands {}
                  :global (keymap.new) :listeners {}})]
  (when (= nil (. editor k)) (tset editor k v)))

(fn editor.message [text]
  (set editor.echo text)
  (each [_ f (pairs editor.listeners)] (f :message text)))

(fn editor.changed []
  (each [_ f (pairs editor.listeners)] (f :changed)))

(fn editor.defcommand [name f ?doc]
  (tset editor.commands name {: name : f :doc ?doc}))

(fn editor.get [name] (. editor.buffers name))

(fn editor.create [name ?text]
  (or (. editor.buffers name)
      (let [b (buffer.new name ?text)]
        (tset editor.buffers name b)
        (table.insert editor.order name)
        (mode.set-major b :fundamental)
        b)))

(fn editor.switch [b]
  (when (and editor.current (not editor.current.minibuffer?))
    (set editor.previous editor.current))
  (set editor.current b)
  (editor.changed)
  b)

(fn editor.kill [b]
  (tset editor.buffers b.name nil)
  (set editor.order (icollect [_ n (ipairs editor.order)] (when (not= n b.name) n)))
  (when (= b editor.current)
    (editor.switch (or (editor.get (. editor.order (length editor.order)))
                       (editor.create "*scratch*")))))

(fn editor.visit [path]
  (let [name (path:match "[^/]*$")
        existing (accumulate [found nil _ n (ipairs editor.order)]
                   (or found (let [b (. editor.buffers n)] (when (= b.file path) b))))]
    (or existing
        (let [unique (if (editor.get name) (.. name "<" path ">") name)
              b (editor.create unique (or (ns.fs.read path) ""))]
          (set b.file path)
          (set b.modified false)
          (set b.undo [])
          (mode.set-major b (mode.for-file path))
          b))))

(fn editor.save [b]
  (when b.file
    (ns.fs.write b.file b.text)
    (set b.modified false)
    (editor.message (.. "Wrote " b.file))))

(fn editor.run [name ...]
  (let [c (. editor.commands name)]
    (if (not c)
        (editor.message (.. "No command " (tostring name)))
        (let [(ok err) (pcall c.f editor.current ...)]
          (set editor.last-command name)
          (when (not ok) (editor.message (.. "|cffff6060" (tostring err) "|r")))))))

(fn editor.read [prompt done ?complete]
  (let [mini (buffer.new "*minibuffer*" "")]
    (set mini.minibuffer? true)
    (set mini.prompt prompt)
    (set mini.done done)
    (set mini.complete ?complete)
    (set mini.return editor.current)
    (mode.set-major mini :minibuffer)
    (set editor.minibuffer mini)
    (editor.switch mini)))

(fn editor.exit-minibuffer [?value]
  (let [mini editor.minibuffer]
    (when mini
      (set editor.minibuffer nil)
      (set editor.current mini.return)
      (editor.changed)
      (when (not= nil ?value) (mini.done ?value)))))

(fn printable? [chord]
  (or (= chord "SPC") (and (= 1 (length chord)) (not (chord:match "%c")))))

(fn active-maps [b]
  (let [maps (mode.keymaps b)]
    (table.insert maps editor.global)
    maps))

(fn editor.binding [chord]
  (let [hits (icollect [_ m (ipairs (or editor.prefix (active-maps editor.current)))]
               (keymap.lookup m chord))]
    (. hits 1)))

(fn editor.key [chord]
  (let [b editor.current
        _ (table.insert editor.keys chord)
        _ (when editor.lossage
            (table.insert editor.lossage chord)
            (when (< 40 (length editor.lossage)) (table.remove editor.lossage 1)))
        hits (icollect [_ m (ipairs (or editor.prefix (active-maps b)))]
               (keymap.lookup m chord))
        found (. hits 1)
        keys (table.concat editor.keys " ")]
    (if (keymap.keymap? found)
        (do (set editor.prefix (icollect [_ h (ipairs hits)] (when (keymap.keymap? h) h)))
            (editor.message (.. keys "-")))
        (do (set editor.prefix nil)
            (set editor.keys [])
            (if editor.describing
                (let [k editor.describing]
                  (set editor.describing nil)
                  (k keys found))
                (= :string (type found)) (editor.run found)
                (= :function (type found)) (found b)
                (= chord "C-g") (editor.run :keyboard-quit)
                (and (printable? chord) (= keys chord)) (editor.run :self-insert (if (= chord "SPC") " " chord))
                (editor.message (.. keys " is undefined")))
            (when (and (not= editor.last-command :next-line)
                       (not= editor.last-command :previous-line))
              (set editor.current.goal-col nil))))
    (editor.changed)))

(fn editor.keys-in [keys]
  (each [_ k (ipairs (keymap.keys keys))]
    (editor.key k)))

(set ns.editor editor)

(fn editor.show [name text ?mode]
  (let [b (editor.create name)]
    (set b.read-only false)
    (set b.text text)
    (set b.point 0)
    (set b.top 1)
    (set b.modified false)
    (set b.undo [])
    (mode.set-major b (or ?mode :help))
    (set b.read-only true)
    (editor.switch b)
    b))

(fn editor.quit-window []
  (editor.switch (or editor.previous (editor.create "*scratch*"))))
