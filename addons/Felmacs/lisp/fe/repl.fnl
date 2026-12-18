(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local fennel (require :fennel))
(local load (require :fe.load))
(local ns (require :fe.ns))
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local sexp (require :fe.sexp))
(defmodule repl :fe.repl {:history []})

(define-major-mode fennel-repl
  {:parent :fennel
   :doc "A Fennel REPL: RET sends a complete form, M-p/M-n go through what you sent. Output goes in the buffer."})

(local banner ";; Fennel REPL in the game. RET sends or inspects, M-r searches history, *1 is the last value.\n")

(fn prompt [b]
  (let [at (buffer.size b)]
    (buffer.insert-at b at (if (= :user (ns.context b)) ">> " (.. (ns.context b) "> ")))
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

(fn pack [...] (doto [...] (tset :n (select "#" ...))))

(fn repl.eval [code ?b]
  (let [out []
        refs {}
        env load.env
        print-was (rawget env :print)]
    (set env.print (fn [...] (table.insert out (line ...))))
    (let [result (pack (pcall ns.eval code "*fennel-repl*" (or ?b (repl.buffer))))]
      (set env.print print-was)
      (if (. result 1)
          (do
            (when (> result.n 1)
              (tset env "*3" (. env "*2"))
              (tset env "*2" (. env "*1"))
              (tset env "*1" (. result 2)))
            (for [i 2 result.n]
              (table.insert out (fennel.view (. result i)))
              (tset refs (length out) [(. result i)])))
          (table.insert out (.. ";; " (pick-values 1 (: (tostring (. result 2)) :gsub "|c%x%x%x%x%x%x%x%x" "")))))
      (values out refs))))

(defcommand fennel-repl [b]
  "Go to the Fennel REPL buffer, in the other window."
  (let [window (require :fe.window)
        r (repl.buffer)]
    (when (not= b r)
      (when (and (not= :user (ns.context b)) (not= (ns.context b) (ns.context r))
                 (or (not r.input-start) (= r.input-start.pos (buffer.size r))))
        (set r.namespace (ns.context b))
        (buffer.insert-at r (buffer.size r) "\n")
        (prompt r))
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
        (let [(results refs) (repl.eval input b)]
          (table.insert repl.history 1 input)
          (set b.history-at 0)
          (set b.results (or b.results []))
          (buffer.insert-at b (buffer.size b) "\n")
          (each [i text (ipairs results)]
            (let [start (buffer.size b)]
              (buffer.insert-at b start (.. text "\n"))
              (when (. refs i)
                (table.insert b.results {:start (buffer.marker b start) :end (buffer.marker b (buffer.size b))
                                         :value (. refs i 1)})
                (when (> (length b.results) 100) (table.remove b.results 1)))))
          (prompt b)))))

(defcommand repl-return [b]
  "Inspect a previous result or send the current input."
  (if (and b.input-start (< b.point b.input-start.pos))
      (let [entry (accumulate [found nil _ v (ipairs (or b.results []))]
                    (or found (when (and (<= v.start.pos b.point) (< b.point v.end.pos)) v)))]
        (if entry ((. (require :fe.inspector) :open) entry.value)
            (buffer.goto b (buffer.size b))))
      (editor.run :repl-send)))

(defcommand repl-search-history [b]
  "Search earlier inputs and insert one at the prompt."
  ((. (require :fe.minibuffer) :read) "History: "
   (fn [s]
     (let [start (or (?. b.input-start :pos) (buffer.size b))]
       (buffer.delete-region b start (buffer.size b))
       (buffer.insert-at b start s)
       (buffer.goto b (buffer.size b))))
   (fn [] repl.history) {:require true}))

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
  "RET" :repl-return "M-r" :repl-search-history "M-p" :repl-previous-input "M-n" :repl-next-input)

(defkeys (. mode.majors :fennel :keymap)
  "C-c C-z" :fennel-repl)

repl
