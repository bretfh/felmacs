(import-macros {: defmodule : defvar} :fe.macros)
(local buffer (require :fe.buffer))
(local keymap (require :fe.keymap))
(local mode (require :fe.mode))
(local command (require :fe.command))
(local hook (require :fe.hook))
(defmodule editor :fe.editor {:buffers {} :order [] :keys [] :kill-ring [] :lossage []
                              :echo "" :global (keymap.new)})

(defvar editor.message-log-max 400 "Lines kept in *Messages*.")
(defvar editor.lossage-size 100 "Keys kept for C-h l.")
(defvar editor.amalgamate 20 "Characters typed in a row that undo as one change.")

(local unpack (or table.unpack _G.unpack))

(fn editor.changed []
  (hook.run :changed))

(fn editor.get [name] (. editor.buffers name))

(fn editor.create [name ?text]
  (or (. editor.buffers name)
      (let [b (buffer.new name ?text)]
        (tset editor.buffers name b)
        (table.insert editor.order name)
        (mode.set-major b :fundamental)
        b)))

(fn editor.log [text]
  (let [b (or (editor.get "*Messages*")
              (doto (editor.create "*Messages*") (mode.set-major :messages)))
        lines (icollect [l (string.gmatch (.. b.text text "\n") "([^\n]*)\n")] l)
        drop (math.max 0 (- (length lines) editor.message-log-max))]
    (set b.read-only false)
    (buffer.reset b (.. (table.concat lines "\n" (+ drop 1)) "\n"))
    (set b.point (length b.text))
    (set b.read-only true)))

(fn editor.message [text]
  (set editor.echo text)
  (editor.log text)
  (hook.run :message text))

(fn editor.error [err]
  (let [rec? (and (= :table (type err)) err.failure)
        text (if rec? err.message (tostring err))]
    (editor.log text)
    (when rec?
      (each [_ f (ipairs err.frames)]
        (editor.log (.. "  " (if f.source (.. f.source ":" (or f.line "?") " " (or f.name "")) (or f.text ""))))))
    (set editor.echo (.. "|cffff6060" (or (text:match "^[^\n]*") text) "|r"))
    (hook.run :message editor.echo)
    (when (and rec? editor.on-error) (editor.on-error err))))

(fn editor.switch [b]
  (when (and editor.current (not editor.current.minibuffer?))
    (set editor.previous editor.current))
  (set editor.current b)
  (hook.run :switch-buffer b)
  (editor.changed)
  b)

(fn editor.kill [b]
  (hook.run :kill-buffer b)
  (tset editor.buffers b.name nil)
  (set editor.order (icollect [_ n (ipairs editor.order)] (when (not= n b.name) n)))
  (when (= b editor.previous) (set editor.previous nil))
  (when (= b editor.current)
    (editor.switch (or (editor.get (. editor.order (length editor.order)))
                       (editor.create "*scratch*")))))

(fn editor.visit [path]
  (let [name (path:match "[^/]*$")
        existing (accumulate [found nil _ n (ipairs editor.order)]
                   (or found (let [b (. editor.buffers n)] (when (= b.file path) b))))]
    (or existing
        (let [fs (require :fe.fs)
              unique (if (editor.get name) (.. name "<" path ">") name)
              b (editor.create unique (or (fs.read path) ""))]
          (set b.file path)
          (set b.modified false)
          (mode.set-major b (mode.for-file path))
          (hook.run :find-file b)
          b))))

(fn editor.save [b]
  (when b.file
    (hook.run :before-save b)
    ((. (require :fe.fs) :write) b.file b.text)
    (set b.modified false)
    (editor.message (.. "Wrote " b.file (if b.save-warning (.. "; " b.save-warning) "")))
    (set b.save-warning nil)
    (hook.run :after-save b)))

(fn trace [err]
  (if editor.handler
      (editor.handler err)
      (.. (tostring err) (if _G.debugstack (.. "\n" (_G.debugstack 3)) ""))))

(fn editor.numeric [raw]
  (case raw
    nil 1
    :- -1
    [k] k
    n n))

(fn boundary [b name]
  (if (and (= name :self-insert) (= editor.last-command :self-insert)
           (< (or editor.typed 0) editor.amalgamate))
      (set editor.typed (+ (or editor.typed 0) 1))
      (do (set editor.typed 1)
          (buffer.boundary b))))

(fn editor.run [name ...]
  (let [c (command.get name)
        b editor.current
        raw (?. editor.arg :raw)
        n (editor.numeric raw)
        args (doto [...] (tset :n (select "#" ...)))]
    (set editor.arg nil)
    (set editor.raw-arg raw)
    (if (not c)
        (editor.message (.. "No command " (tostring name)))
        (do (when b (boundary b name))
            (set editor.killing false)
            (let [(ok err) (xpcall (fn [] (c.f b n (unpack args 1 args.n))) trace)]
              (set editor.last-command name)
              (set editor.last-killed editor.killing)
              (when (not ok)
                (when (= :table (type err)) (set err.command name))
                (editor.error err)))))))

(fn arg-digit [chord]
  (chord:match "^[CM]?%-?(%d)$"))

(fn extend-arg [chord]
  (let [arg editor.arg
        digit (arg-digit chord)
        d (and digit (tonumber digit))]
    (if (and (= chord "-") (= :table (type arg.raw)))
        (set arg.raw :-)
        (set arg.raw (case arg.raw
                       :- (- d)
                       (where n (= :number (type n))) (if (< n 0) (- (* n 10) d) (+ (* n 10) d))
                       _ (tonumber d))))
    (table.insert arg.keys chord)
    (set editor.echo (.. (table.concat arg.keys " ") "-"))))

(fn printable? [chord]
  (or (= chord "SPC") (and (= 1 (length chord)) (not (chord:match "%c")))))

(fn editor.active-maps [b]
  (doto (mode.keymaps b) (table.insert editor.global)))

(fn editor.binding [chord]
  (let [hits (icollect [_ m (ipairs (or editor.prefix (editor.active-maps editor.current)))]
               (keymap.lookup m chord))]
    (. hits 1)))

(fn editor.note [chord]
  (table.insert editor.lossage chord)
  (when (< editor.lossage-size (length editor.lossage)) (table.remove editor.lossage 1)))

(fn editor.key [chord]
  (set editor.echo-before editor.echo)
  (editor.note chord)
  (hook.run :key chord)
  (set editor.last-chord chord)
  (if (and editor.arg (not editor.prefix) (not editor.describing)
           (or (arg-digit chord) (and (= chord "-") (= :table (type editor.arg.raw)))))
      (extend-arg chord)
      (editor.dispatch chord))
  (editor.changed))

(fn overridden [chord]
  (let [o editor.overriding]
    (when (and o (not editor.prefix) (not editor.describing))
      (let [found (keymap.lookup o.keymap chord)]
        (if (= :string (type found)) (do (editor.run found) true)
            (o.default chord) true
            (do (set editor.overriding nil)
                (when o.exit (o.exit))
                false))))))

(fn editor.dispatch [chord]
  (if (overridden chord)
      (hook.run :post-command)
      (editor.dispatch-normal chord)))

(fn editor.dispatch-normal [chord]
  (table.insert editor.keys chord)
  (let [b editor.current
        hits (icollect [_ m (ipairs (or editor.prefix (editor.active-maps b)))]
               (keymap.lookup m chord))
        found (. hits 1)
        keys (table.concat editor.keys " ")]
    (if (keymap.keymap? found)
        (do (set editor.prefix (icollect [_ h (ipairs hits)] (when (keymap.keymap? h) h)))
            (set editor.echo (.. keys "-"))
            (set editor.echo-prefix editor.echo))
        (do (set editor.prefix nil)
            (when (and editor.echo-prefix (= editor.echo editor.echo-prefix)) (set editor.echo ""))
            (set editor.echo-prefix nil)
            (set editor.keys [])
            (if editor.describing
                (let [k editor.describing]
                  (set editor.describing nil)
                  (k keys found))
                (= :string (type found)) (editor.run found)
                (= :function (type found))
                (let [n (editor.numeric (?. editor.arg :raw))
                      _ (set editor.arg nil)
                      _ (buffer.boundary b)
                      (ok err) (xpcall (fn [] (found b n)) trace)]
                  (when (not ok) (editor.error err)))
                (= chord "C-g") (editor.run :keyboard-quit)
                (and (printable? chord) (= keys chord)) (editor.run :self-insert (if (= chord "SPC") " " chord))
                (editor.message (.. keys " is undefined")))
            (when (and (not= editor.last-command :next-line)
                       (not= editor.last-command :previous-line)
                       editor.current)
              (set editor.current.goal-col nil))
            (hook.run :post-command)))))

(fn editor.keys-in [keys]
  (each [_ k (ipairs (keymap.keys keys))]
    (editor.key k)))

(fn editor.show [name text ?mode]
  (let [b (editor.create name)]
    (set b.read-only false)
    (set b.point 0)
    (buffer.reset b text)
    (set b.top 1)
    (set b.modified false)
    (set b.undo [[]])
    (mode.set-major b (or ?mode :help))
    (set b.read-only true)
    (editor.switch b)
    b))

(fn editor.quit-window []
  (editor.switch (or editor.previous (editor.create "*scratch*"))))

editor
