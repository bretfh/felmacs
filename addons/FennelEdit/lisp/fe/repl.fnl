(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local fennel (require :fennel))
(local load (require :fe.load))
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local sexp (require :fe.sexp))
(defmodule repl :fe.repl {:history []})

(define-major-mode fennel-repl
  {:parent :fennel
   :doc "A Fennel REPL: RET sends a complete form, M-p/M-n go through what you sent. Output goes in the buffer."})

(local banner ";; Fennel REPL in the game. RET sends a form; M-p/M-n for history.\n")

(fn prompt [b]
  (let [at (buffer.size b)]
    (buffer.insert-at b at ">> ")
    (set b.input-start (buffer.marker b (buffer.size b)))
    (set b.point (buffer.size b))))

(fn repl.buffer []
  (or (editor.get "*fennel-repl*")
      (let [b (editor.create "*fennel-repl*" banner)]
        (mode.set-major b :fennel-repl)
        (prompt b)
        (set b.modified false)
        b)))

(fn repl.complete? [text]
  (let [p (sexp.parse (buffer.new "input" text))
        open (accumulate [n nil _ o (ipairs p.opens)] (or n (when (not (. p.match o)) o)))]
    (and (not open) (not p.unterminated) (not= nil (text:match "%S")))))

(fn line [...]
  (table.concat (fcollect [i 1 (select "#" ...)] (let [v (select i ...)] (tostring v))) "\t"))

(fn repl.eval [code]
  (let [out []
        env load.env
        print-was (rawget env :print)]
    (set env.print (fn [...] (table.insert out (line ...))))
    (let [result (doto [(pcall fennel.eval code (load.options "*fennel-repl*"))]
                   (tset :n 0))]
      (set env.print print-was)
      (let [[ok & vals] result]
        (if ok
            (each [_ v (ipairs vals)] (table.insert out (fennel.view v)))
            (table.insert out (.. ";; " (pick-values 1 (: (tostring (. vals 1)) :gsub "|c%x%x%x%x%x%x%x%x" ""))))))
      out)))

(defcommand fennel-repl [b]
  "Go to the Fennel REPL buffer, in the other window."
  (let [window (require :fe.window)
        r (repl.buffer)]
    (when (not= b r)
      (when (= 1 (length (window.leaves))) (window.split :below))
      (window.select (window.other 1))
      (editor.switch r))))

(defcommand repl-send [b]
  "Send the form after the prompt; with an unfinished form, start a new line instead."
  (when (not b.input-start) (set b.input-start (buffer.marker b (buffer.size b))))
  (let [start b.input-start.pos
        input (b.text:sub (+ start 1))]
    (if (not (repl.complete? input))
        (editor.run :newline-and-indent)
        (let [results (repl.eval input)]
          (table.insert repl.history 1 input)
          (set b.history-at 0)
          (buffer.insert-at b (buffer.size b)
                            (.. "\n" (table.concat results "\n") (if (< 0 (length results)) "\n" "")))
          (prompt b)))))

(fn history-step [b n]
  (let [at (math.max 0 (math.min (+ (or b.history-at 0) n) (length repl.history)))
        start b.input-start.pos]
    (set b.history-at at)
    (buffer.delete-region b start (buffer.size b))
    (buffer.insert-at b start (if (= at 0) "" (. repl.history at)))
    (set b.point (buffer.size b))))

(defcommand repl-previous-input [b n]
  "Replace the input with the form sent before it."
  (history-step b n))

(defcommand repl-next-input [b n]
  "Replace the input with the next form sent."
  (history-step b (- n)))

(defkeys (. mode.majors :fennel-repl :keymap)
  "RET" :repl-send "M-p" :repl-previous-input "M-n" :repl-next-input)

(defkeys (. mode.majors :fennel :keymap)
  "C-c C-z" :fennel-repl)

repl
