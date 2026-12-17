(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(defmodule minibuffer :fe.minibuffer)

(define-major-mode minibuffer {:doc "Reading an answer: RET accepts, TAB completes, C-g quits."})

(fn minibuffer.read [prompt done ?complete]
  (let [mini (buffer.new "*minibuffer*" "")]
    (set mini.minibuffer? true)
    (set mini.prompt prompt)
    (set mini.done done)
    (set mini.complete ?complete)
    (set mini.return editor.current)
    (mode.set-major mini :minibuffer)
    (set editor.minibuffer mini)
    (editor.switch mini)))

(fn minibuffer.exit [?value]
  (let [mini editor.minibuffer]
    (when mini
      (set editor.minibuffer nil)
      (set editor.current mini.return)
      (editor.changed)
      (when (not= nil ?value) (mini.done ?value)))))

(fn common-prefix [words]
  (var prefix (. words 1))
  (each [_ w (ipairs words)]
    (while (not= prefix (w:sub 1 (length prefix)))
      (set prefix (prefix:sub 1 -2))))
  prefix)

(defcommand minibuffer-complete [b]
  "Complete the minibuffer text; show the choices."
  (when b.complete
    (let [hits (doto (icollect [_ c (ipairs (b.complete))]
                       (when (= b.text (c:sub 1 (length b.text))) c))
                 table.sort)]
      (if (= 1 (length hits))
          (do (set b.text (. hits 1)) (buffer.goto b (length b.text)))
          (< 1 (length hits))
          (do (set b.text (common-prefix hits))
              (buffer.goto b (length b.text))
              (editor.message (table.concat hits "  ")))
          (editor.message "No match")))))

(defcommand exit-minibuffer [b]
  "Accept the minibuffer text."
  (minibuffer.exit b.text))

(defkeys (. mode.majors :minibuffer :keymap)
  "RET" :exit-minibuffer
  "TAB" :minibuffer-complete)

minibuffer
