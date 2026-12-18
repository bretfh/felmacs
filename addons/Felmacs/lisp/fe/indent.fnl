(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(defmodule indent :fe.indent)

(fn indent.current [b ?pos]
  (let [s (buffer.line-start b ?pos)]
    (length (b.text:match "^[ \t]*" (+ s 1)))))

(fn indent.line-to [b col ?pos]
  (let [s (buffer.line-start b ?pos)
        ws (b.text:match "^[ \t]*" (+ s 1))]
    (when (not= ws (string.rep " " col))
      (buffer.delete-region b s (+ s (length ws)))
      (buffer.insert-at b s (string.rep " " col)))
    (when (< b.point (+ s col)) (set b.point (+ s col)))))

(fn indent.line [b ?pos]
  (let [rule (mode.inherited b.mode :indent)
        col (and rule (rule b (buffer.line-start b ?pos)))]
    (when col (indent.line-to b col ?pos))
    rule))

(defcommand indent-for-tab-command [b]
  "Indent the line by the mode's rule; where the mode has none, insert two spaces."
  (when (not (indent.line b))
    (buffer.insert b "  ")))

(defcommand indent-region [b]
  "Indent every line in the region by the mode's rule."
  (let [(from to) (buffer.region b)]
    (when from
      (let [first (buffer.line-of b from)
            last (buffer.line-of b to)]
        (for [line first last]
          (let [point b.point]
            (set b.point (buffer.line-offset b line))
            (indent.line b)
            (set b.point point)))))))

(defcommand newline-and-indent [b n]
  "Insert a line break and indent the new line."
  (for [_ 1 (math.max n 1)]
    (buffer.insert b "\n")
    (indent.line b)))

(defcommand back-to-indentation [b]
  "Move to the first non-blank character of the line."
  (buffer.goto b (+ (buffer.line-start b) (indent.current b))))

(defkeys editor.global
  "TAB" :indent-for-tab-command
  "C-M-\\" :indent-region
  "C-j" :newline-and-indent
  "M-m" :back-to-indentation)

(defkeys (. mode.majors :prog :keymap)
  "RET" :newline-and-indent)

indent
