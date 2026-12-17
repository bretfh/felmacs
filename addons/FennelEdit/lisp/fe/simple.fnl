(import-macros {: defmodule : defcommand : defvar : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local editor (require :fe.editor))
(local command (require :fe.command))
(local minibuffer (require :fe.minibuffer))
(defmodule simple :fe.simple)

(defvar simple.kill-ring-max 60 "Kills kept in the kill ring.")

(defcommand self-insert [b char]
  "Insert the character typed."
  (buffer.insert b char))

(defcommand newline [b]
  "Insert a line break."
  (buffer.insert b "\n"))

(defcommand indent [b]
  "Insert two spaces."
  (buffer.insert b "  "))

(defcommand forward-char [b]
  "Move point one character forward."
  (buffer.goto b (+ b.point 1)))

(defcommand backward-char [b]
  "Move point one character back."
  (buffer.goto b (- b.point 1)))

(defcommand next-line [b]
  "Move to the next line, keeping the column."
  (buffer.forward-line b 1))

(defcommand previous-line [b]
  "Move to the previous line, keeping the column."
  (buffer.forward-line b -1))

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

(defcommand forward-word [b]
  "Move past the next word."
  (buffer.forward-word b))

(defcommand backward-word [b]
  "Move back over the previous word."
  (buffer.backward-word b))

(defcommand delete-char [b]
  "Delete the character after point."
  (buffer.delete-region b b.point (+ b.point 1)))

(defcommand delete-backward-char [b]
  "Delete the character before point."
  (buffer.delete-region b (- b.point 1) b.point))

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

(defcommand kill-line [b]
  "Kill to the end of the line, or the line break at its end. Repeated kills join."
  (let [e (buffer.line-end b)
        to (if (= e b.point) (math.min (+ e 1) (buffer.size b)) e)]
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

(defcommand undo [b]
  "Undo the last change."
  (when (not (buffer.undo b))
    (editor.message "No further undo information")))

(defcommand keyboard-quit [b]
  "Cancel: drop the mark, leave the minibuffer, forget a prefix."
  (set b.mark nil)
  (set editor.describing nil)
  (when b.minibuffer? (minibuffer.exit))
  (editor.message "Quit"))

(defcommand execute-extended-command [b]
  "Run a command by name, with TAB completion."
  (minibuffer.read "M-x " (fn [name] (editor.run name)) command.names))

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
  "C-/" :undo "C-_" :undo "C-x u" :undo
  "C-g" :keyboard-quit
  "M-x" :execute-extended-command)

simple
