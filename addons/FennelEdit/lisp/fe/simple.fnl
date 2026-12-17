(import-macros {: defmodule : defcommand : defvar : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local editor (require :fe.editor))
(local command (require :fe.command))
(local minibuffer (require :fe.minibuffer))
(defmodule simple :fe.simple)

(defvar simple.kill-ring-max 60 "Kills kept in the kill ring.")

(defcommand self-insert [b n char]
  "Insert the character typed; with a count, that many."
  (buffer.insert b (string.rep char (math.max n 0))))

(defcommand newline [b n]
  "Insert a line break; with a count, that many."
  (buffer.insert b (string.rep "\n" (math.max n 0))))

(defcommand indent [b]
  "Insert two spaces."
  (buffer.insert b "  "))

(defcommand forward-char [b n]
  "Move point forward a character, or a count of them."
  (buffer.goto b (+ b.point n)))

(defcommand backward-char [b n]
  "Move point back a character, or a count of them."
  (buffer.goto b (- b.point n)))

(defcommand next-line [b n]
  "Move down a line, or a count of them, keeping the column."
  (buffer.forward-line b n))

(defcommand previous-line [b n]
  "Move up a line, or a count of them, keeping the column."
  (buffer.forward-line b (- n)))

(defcommand scroll-up [b]
  "Move a screen down."
  (buffer.forward-line b (or editor.rows 20)))

(defcommand scroll-down [b]
  "Move a screen up."
  (buffer.forward-line b (- (or editor.rows 20))))

(defcommand beginning-of-line [b]
  "Move to the start of the line."
  (buffer.goto b (buffer.line-start b)))

(defcommand end-of-line [b]
  "Move to the end of the line."
  (buffer.goto b (buffer.line-end b)))

(defcommand beginning-of-buffer [b]
  "Move to the start of the buffer, leaving the mark where point was."
  (set b.mark b.point)
  (buffer.goto b 0))

(defcommand end-of-buffer [b]
  "Move to the end of the buffer, leaving the mark where point was."
  (set b.mark b.point)
  (buffer.goto b (buffer.size b)))

(defcommand forward-word [b n]
  "Move past the next word, or a count of them; back when the count is negative."
  (for [_ 1 (math.abs n)]
    (if (< n 0) (buffer.backward-word b) (buffer.forward-word b))))

(defcommand backward-word [b n]
  "Move back over the previous word, or a count of them."
  (for [_ 1 (math.abs n)]
    (if (< n 0) (buffer.forward-word b) (buffer.backward-word b))))

(defcommand delete-char [b n]
  "Delete the character after point, or a count of them."
  (buffer.delete-region b b.point (+ b.point n)))

(defcommand delete-backward-char [b n]
  "Delete the character before point, or a count of them."
  (buffer.delete-region b (- b.point n) b.point))

(defcommand set-mark [b]
  "Set the mark at point; the region runs from mark to point."
  (set b.mark b.point)
  (editor.message "Mark set"))

(defcommand exchange-point-and-mark [b]
  "Swap point and mark."
  (when b.mark
    (let [m b.mark]
      (set b.mark b.point)
      (buffer.goto b m))))

(fn simple.kill [text append?]
  (if (and append? (< 0 (length editor.kill-ring)))
      (tset editor.kill-ring 1 (.. (. editor.kill-ring 1) text))
      (table.insert editor.kill-ring 1 text))
  (when (< simple.kill-ring-max (length editor.kill-ring))
    (table.remove editor.kill-ring)))

(defcommand kill-line [b n]
  "Kill to the end of the line, or the line break at its end. With a count, kill that many whole lines from point. Repeated kills join."
  (let [e (buffer.line-end b)
        to (if editor.raw-arg
               (let [line (+ (buffer.line-of b b.point) n)]
                 (if (< (buffer.line-count b) line) (buffer.size b) (buffer.line-offset b line)))
               (= e b.point) (math.min (+ e 1) (buffer.size b))
               e)]
    (simple.kill (buffer.delete-region b b.point to) (= editor.last-command :kill-line))))

(defcommand kill-region [b]
  "Kill the text between mark and point."
  (let [(from to) (buffer.region b)]
    (when from
      (simple.kill (buffer.delete-region b from to))
      (set b.mark nil))))

(defcommand copy-region [b]
  "Copy the region to the kill ring without deleting it."
  (let [(from to) (buffer.region b)]
    (when from
      (simple.kill (b.text:sub (+ from 1) to))
      (set b.mark nil)
      (editor.message "Copied"))))

(defcommand yank [b]
  "Insert the most recent kill."
  (let [text (. editor.kill-ring 1)]
    (when text
      (set b.mark b.point)
      (buffer.insert b text))))

(defcommand undo [b n]
  "Undo the last change; repeat to go further back. After any other command, undo undoes the undo."
  (for [i 1 n]
    (when (not (buffer.undo b (or (< 1 i) (= editor.last-command :undo))))
      (editor.message "No further undo information"))))

(defcommand undo-redo [b n]
  "Undo the last undo, without undoing anything else."
  (for [i 1 n]
    (when (not (buffer.undo-redo b (or (< 1 i) (= editor.last-command :undo-redo))))
      (editor.message "No further redo information"))))

(defcommand universal-argument [b]
  "Begin a count for the next command: C-u is 4, C-u C-u 16, C-u 12 twelve."
  (set editor.arg {:raw (case editor.raw-arg [k] [(* 4 k)] _ [4]) :keys ["C-u"]})
  (set editor.echo "C-u-"))

(defcommand digit-argument [b]
  "Begin a count for the next command with the digit of this key."
  (set editor.arg {:raw (tonumber (editor.last-chord:match "(%d)$")) :keys [editor.last-chord]})
  (set editor.echo (.. editor.last-chord "-")))

(defcommand negative-argument [b]
  "Begin a negative count for the next command."
  (set editor.arg {:raw :- :keys [editor.last-chord]})
  (set editor.echo (.. editor.last-chord "-")))

(defcommand keyboard-quit [b]
  "Cancel: drop the mark, leave the minibuffer, forget a prefix."
  (set b.mark nil)
  (set editor.describing nil)
  (when b.minibuffer? (minibuffer.exit))
  (editor.message "Quit"))

(defcommand execute-extended-command [b]
  "Run a command by name, with TAB completion. A count given before M-x goes to the command."
  (let [raw editor.raw-arg]
    (minibuffer.read (if raw (.. (tostring (editor.numeric raw)) " M-x ") "M-x ")
                     (fn [name]
                       (set editor.arg (when raw {:raw raw :keys []}))
                       (editor.run name))
                     command.names)))

(defkeys editor.global
  "C-f" :forward-char "<right>" :forward-char
  "C-b" :backward-char "<left>" :backward-char
  "C-n" :next-line "<down>" :next-line
  "C-p" :previous-line "<up>" :previous-line
  "M-v" :scroll-down "<pagedown>" :scroll-up "<pageup>" :scroll-down
  "C-a" :beginning-of-line "<home>" :beginning-of-line
  "C-e" :end-of-line "<end>" :end-of-line
  "M-f" :forward-word "M-b" :backward-word
  "M-<" :beginning-of-buffer "M->" :end-of-buffer
  "C-d" :delete-char "<delete>" :delete-char "DEL" :delete-backward-char
  "RET" :newline "TAB" :indent
  "C-SPC" :set-mark "C-x C-x" :exchange-point-and-mark
  "C-k" :kill-line "C-w" :kill-region "M-w" :copy-region "C-y" :yank
  "C-/" :undo "C-_" :undo "C-x u" :undo "C-?" :undo-redo "C-M-_" :undo-redo
  "C-u" :universal-argument "M--" :negative-argument "C--" :negative-argument
  "C-g" :keyboard-quit
  "M-x" :execute-extended-command)

(for [d 0 9]
  (defkeys editor.global (.. "M-" d) :digit-argument (.. "C-" d) :digit-argument))

simple
