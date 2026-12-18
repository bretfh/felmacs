(import-macros {: defmodule : defcommand : defkeys : define-minor-mode} :fe.macros)
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local fm (require :fe.fennel-mode))
(local hook (require :fe.hook))
(local keymap (require :fe.keymap))
(local sexp (require :fe.sexp))
(defmodule suggest :fe.suggest)

(fn suggest.dismiss []
  (when (= suggest.active editor.overriding) (set editor.overriding nil))
  (set suggest.active nil))

(define-minor-mode suggestions
  {:doc "Preview completions while typing. Tab inserts, C-n/C-p or arrows cycle, C-g dismisses."
   :off suggest.dismiss})
(mode.add-hook :fennel (fn [b] (mode.minor b :suggestions true)) :suggestions)
(hook.add :switch-buffer :suggestions suggest.dismiss)

(fn suggest.current [b]
  (let [a suggest.active]
    (when (and a (= a editor.overriding) (= b a.buffer) (= b.point a.point)
               (= b.text a.text) (not editor.minibuffer) (not editor.prefix))
      a)))

(fn suggest.choice [a] (. a.hits a.index))

(fn describe [a]
  (let [name (suggest.choice a)
        (args doc) (fm.signature a.buffer name)
        summary (and doc (doc:match "^[^\n]*"))]
    (when (= editor.echo editor.eldoc-shown) (set editor.echo ""))
    (when (or args summary)
      (set editor.echo (.. name " " (or args "") (if summary (.. "  " summary) "")))
      (set editor.eldoc-shown editor.echo))))

(fn cycle [delta]
  (let [a suggest.active]
    (set a.index (+ 1 (% (+ (- a.index 1) delta) (length a.hits))))
    (describe a)))

(defcommand suggestion-next [b] "Select the next suggestion." (cycle 1))
(defcommand suggestion-previous [b] "Select the previous suggestion." (cycle -1))
(defcommand suggestion-dismiss [b] "Discard the completion preview." (suggest.dismiss))
(defcommand suggestion-accept [b]
  "Insert the suggested suffix as one undoable edit."
  (let [a (suggest.current b)]
    (suggest.dismiss)
    (when a (buffer.insert b (: (suggest.choice a) :sub (+ (length a.prefix) 1))))))

(local single (keymap.new))
(defkeys single "TAB" :suggestion-accept "C-g" :suggestion-dismiss)
(local keys (keymap.new single))
(defkeys keys
  "<down>" :suggestion-next "<up>" :suggestion-previous
  "C-n" :suggestion-next "C-p" :suggestion-previous
  "M-n" :suggestion-next "M-p" :suggestion-previous "S-TAB" :suggestion-previous)

(fn code? [b]
  (let [p (sexp.near b b.point)]
    (and (not (accumulate [yes false s e (pairs p.strings)] (or yes (and (< s b.point) (<= b.point e)))))
         (not (accumulate [yes false s e (pairs p.comments)] (or yes (and (< s b.point) (<= b.point (+ 1 e)))))))))

(fn suggest.start [b manual?]
  (when (and b (not b.read-only) (not editor.overriding) (not editor.prefix)
             (not editor.minibuffer) (not editor.describing) (not (buffer.region b))
             (or manual? (. b.minor :suggestions)))
    (let [prefix (fm.symbol-before b)
          next-char (b.text:sub (+ b.point 1) (+ b.point 1))]
      (when (and (>= (length prefix) (if manual? 1 2))
                 (prefix:match "^[%a_*!?]") (or (= next-char "") (next-char:match "[%s%)%]}]"))
                 (code? b))
        (let [hits (fm.completions b prefix true)]
          (when (and (. hits 1) (not= prefix (. hits 1)))
            (let [a {:buffer b :text b.text :point b.point : prefix : hits :index 1
                     :keymap (if (. hits 2) keys single) :default (fn [] false) :exit suggest.dismiss}]
              (set suggest.active a)
              (set editor.overriding a)
              (describe a)
              a)))))))

(hook.add :post-command :suggestions
          (fn []
            (when (or (= editor.last-command :self-insert) (= editor.last-command :delete-backward-char))
              (suggest.start editor.current false))))

(defcommand fennel-tab [b]
  "Complete a symbol if possible, otherwise indent."
  (if (suggest.start b true) (editor.run :suggestion-accept)
      (editor.run :indent-for-tab-command)))
(defkeys (. mode.majors :fennel :keymap) "TAB" :fennel-tab)

;; Both renderers use the same virtual runs. The underlying text, undo list
;; and point never change while cycling, even before a closing delimiter.
(fn suggest.ghost [a runs col]
  (let [suffix (: (suggest.choice a) :sub (+ (length a.prefix) 1))
        out []]
    (var pos 0)
    (each [_ [face text] (ipairs runs)]
      (let [at (- col pos)]
        (if (and (>= at 0) (<= at (length text)))
            (do (table.insert out [face (text:sub 1 at)])
                (table.insert out [:ghost suffix])
                (table.insert out [face (text:sub (+ at 1))])
                (set pos (+ col 1)))
            (table.insert out [face text]))
        (set pos (+ pos (length text)))))
    out))

(fn suggest.bar [a cols]
  (let [count (length a.hits)
        base (or (a.prefix:match "^.*[%.:]") "")
        out []
        indicator (.. " " a.index "/" count " ")]
    (var left cols)
    (when (< (length indicator) (- cols 8))
      (table.insert out [:completion-count indicator])
      (set left (- left (length indicator))))
    (for [i 0 (math.min 7 (- count 1))]
      (let [name (. a.hits (+ 1 (% (+ a.index i -1) count)))
            text (.. (if (= i 0) " [" "  ") (name:sub (+ 1 (length base))) (if (= i 0) "]" ""))]
        (when (and (> left 0) (or (= i 0) (<= (length text) left)))
          (table.insert out [(if (= i 0) :completion-selected :default) (text:sub 1 left)]))
        (set left (- left (length text)))))
    out))

(fn suggest.paint [b painted line col top rows cols]
  (let [a (suggest.current b)]
    (when a
      (let [bar (when (> rows 1) (if (< line (+ top rows -1)) (+ line 1) (- line 1)))]
        (tset painted line (suggest.ghost a (or (. painted line) [[:default (buffer.line-text b line)]]) col))
        (when bar (tset painted bar (suggest.bar a cols)))
        (values bar true)))))

suggest
