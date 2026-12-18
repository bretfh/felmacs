(import-macros {: defmodule : defcommand : defvar : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local editor (require :fe.editor))
(local command (require :fe.command))
(local minibuffer (require :fe.minibuffer))
(local mode (require :fe.mode))
(defmodule simple :fe.simple)

(defvar simple.kill-ring-max 60 "Kills kept in the kill ring.")

(defcommand self-insert [b n char]
  "Insert the character typed; with a count, that many."
  (buffer.insert b (string.rep char (math.max n 0))))

(defcommand newline [b n]
  "Insert a line break; with a count, that many."
  (buffer.insert b (string.rep "\n" (math.max n 0))))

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

(fn simple.kill [text ?backward]
  (set editor.killing true)
  (set editor.yank-index 1)
  (if (and editor.last-killed (< 0 (length editor.kill-ring)))
      (tset editor.kill-ring 1 (if ?backward
                                   (.. text (. editor.kill-ring 1))
                                   (.. (. editor.kill-ring 1) text)))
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
    (simple.kill (buffer.delete-region b b.point to))))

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
  "Insert the most recent kill, leaving the mark at its start. M-y then swaps it for older kills."
  (set editor.yank-index 1)
  (let [text (. editor.kill-ring 1)]
    (when text
      (set b.mark b.point)
      (buffer.insert b text))))

(defcommand yank-pop [b n]
  "Right after a yank, replace the yanked text with the kill before it."
  (if (and (or (= editor.last-command :yank) (= editor.last-command :yank-pop)) b.mark)
      (let [count (length editor.kill-ring)
            i (+ (% (+ (or editor.yank-index 1) n -1) count) 1)
            text (. editor.kill-ring i)]
        (set editor.yank-index i)
        (buffer.delete-region b (math.min b.mark b.point) (math.max b.mark b.point))
        (set b.mark b.point)
        (buffer.insert b text))
      (editor.message "Previous command was not a yank")))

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
                     command.names {:require true :history :command})))

(fn word-end [b n]
  (let [point b.point]
    (for [_ 1 (math.abs n)]
      (if (< n 0) (buffer.backward-word b) (buffer.forward-word b)))
    (let [to b.point]
      (set b.point point)
      to)))

(defcommand kill-word [b n]
  "Kill to the end of the next word, or a count of them."
  (let [to (word-end b n)]
    (simple.kill (buffer.delete-region b (math.min b.point to) (math.max b.point to)) (< n 0))))

(defcommand backward-kill-word [b n]
  "Kill back to the start of the previous word, or a count of them."
  (let [to (word-end b (- n))]
    (simple.kill (buffer.delete-region b (math.min b.point to) (math.max b.point to)) (< 0 n))))

(defcommand kill-whole-line [b n]
  "Kill the whole line, its line break included."
  (let [s (buffer.line-start b)
        line (+ (buffer.line-of b b.point) (math.max n 1))
        e (if (< (buffer.line-count b) line) (buffer.size b) (buffer.line-offset b line))]
    (simple.kill (buffer.delete-region b s e))))

(fn read-char [prompt k]
  (editor.message prompt)
  (set editor.describing
       (fn [keys]
         (let [c (case keys "SPC" " " "RET" "\n" "TAB" "\t" _ keys)]
           (if (= 1 (length c)) (k c) (editor.message (.. keys " is not a character")))))))

(defcommand zap-to-char [b n]
  "Read a character and kill up to and including its next occurrence, or the nth."
  (read-char "Zap to char: "
             (fn [c]
               (var at b.point)
               (for [_ 1 (math.max n 1)]
                 (let [found (b.text:find c (+ at 1) true)]
                   (set at (or found (error (.. "Search failed: " c) 0)))))
               (simple.kill (buffer.delete-region b b.point at)))))

(defcommand quoted-insert [b n]
  "Read a key and insert it as text, even one that would run a command."
  (read-char "C-q-" (fn [c] (buffer.insert b (string.rep c (math.max n 1))))))

(defcommand mark-whole-buffer [b]
  "Put point at the start of the buffer and the mark at its end."
  (set b.mark (buffer.size b))
  (buffer.goto b 0))

(defcommand open-line [b n]
  "Insert a line break after point, leaving point where it is."
  (let [point b.point]
    (buffer.insert b (string.rep "\n" (math.max n 1)))
    (set b.point point)))

(defcommand transpose-chars [b]
  "Swap the characters around point and move forward; at the end of a line, swap the two before."
  (let [at (if (or (= b.point (buffer.line-end b)) (= b.point (buffer.size b)))
               (- b.point 1)
               b.point)]
    (when (< 0 at)
      (let [two (b.text:sub at (+ at 1))]
        (buffer.delete-region b (- at 1) (+ at 1))
        (buffer.insert-at b (- at 1) (.. (two:sub 2 2) (two:sub 1 1)))
        (set b.point (+ at 1))))))

(defcommand transpose-words [b]
  "Swap the word before point with the word after it."
  (let [point b.point]
    (buffer.backward-word b)
    (let [s1 b.point]
      (buffer.forward-word b)
      (let [e1 b.point]
        (set b.point point)
        (buffer.forward-word b)
        (let [e2 b.point]
          (buffer.backward-word b)
          (let [s2 b.point]
            (if (<= e1 s2)
                (let [w1 (b.text:sub (+ s1 1) e1)
                      mid (b.text:sub (+ e1 1) s2)
                      w2 (b.text:sub (+ s2 1) e2)]
                  (buffer.delete-region b s1 e2)
                  (buffer.insert-at b s1 (.. w2 mid w1))
                  (set b.point e2))
                (set b.point point))))))))

(fn change-words [b n f]
  (let [to (word-end b n)
        from (math.min b.point to)
        upto (math.max b.point to)
        text (b.text:sub (+ from 1) upto)]
    (buffer.delete-region b from upto)
    (buffer.insert-at b from (f text))
    (set b.point (math.max b.point upto))))

(fn capitalize [text]
  (pick-values 1 (text:gsub "([%w_]+)" (fn [w] (.. (: (w:sub 1 1) :upper) (: (w:sub 2) :lower))))))

(defcommand upcase-word [b n]
  "Upper-case the next word, or a count of them."
  (change-words b n string.upper))

(defcommand downcase-word [b n]
  "Lower-case the next word, or a count of them."
  (change-words b n string.lower))

(defcommand capitalize-word [b n]
  "Capitalize the next word, or a count of them."
  (change-words b n capitalize))

(fn change-region [b f]
  (let [(from to) (buffer.region b)]
    (when from
      (let [point b.point
            mark b.mark
            text (b.text:sub (+ from 1) to)]
        (buffer.delete-region b from to)
        (buffer.insert-at b from (f text))
        (set b.point point)
        (set b.mark mark)))))

(defcommand upcase-region [b]
  "Upper-case the region."
  (change-region b string.upper))

(defcommand downcase-region [b]
  "Lower-case the region."
  (change-region b string.lower))

(fn blanks-around [b]
  (let [before (or (: (b.text:sub 1 b.point) :match "[ \t]*$") "")
        after (or (b.text:match "^[ \t]*" (+ b.point 1)) "")]
    (values (- b.point (length before)) (+ b.point (length after)))))

(defcommand delete-horizontal-space [b]
  "Delete the spaces and tabs around point."
  (let [(from to) (blanks-around b)]
    (buffer.delete-region b from to)))

(defcommand just-one-space [b]
  "Replace the spaces and tabs around point with one space."
  (let [(from to) (blanks-around b)]
    (buffer.delete-region b from to)
    (buffer.insert-at b from " ")
    (set b.point (+ from 1))))

(defcommand delete-indentation [b]
  "Join this line to the one before, leaving one space between them where it reads right."
  (let [s (buffer.line-start b)]
    (when (< 0 s)
      (let [ws (length (b.text:match "^[ \t]*" (+ s 1)))
            before (or (: (b.text:sub 1 (- s 1)) :match "[ \t]*$") "")
            from (- s 1 (length before))
            to (+ s ws)
            prev (b.text:sub from from)
            next (b.text:sub (+ to 1) (+ to 1))
            space (if (or (prev:match "[%(%[{]") (next:match "[%)%]}]") (= next "") (= from 0)) "" " ")]
        (buffer.delete-region b from to)
        (buffer.insert-at b from space)
        (set b.point from)))))

(fn blank? [b line]
  (let [text (buffer.line-text b line)]
    (and text (not (text:match "%S")))))

(defcommand delete-blank-lines [b]
  "On a blank line, leave one blank line where there were several, or none where there was one. Otherwise delete the blank lines after this one."
  (let [line (buffer.line-of b b.point)
        count (buffer.line-count b)]
    (if (blank? b line)
        (do (var first line)
            (var last line)
            (while (and (< 1 first) (blank? b (- first 1))) (set first (- first 1)))
            (while (and (< last count) (blank? b (+ last 1))) (set last (+ last 1)))
            (let [keep (if (= first last) 0 1)
                  from (buffer.line-offset b (+ first keep))
                  to (if (< last count) (buffer.line-offset b (+ last 1)) (buffer.size b))]
              (when (< from to)
                (buffer.delete-region b (if (and (= keep 0) (= to (buffer.size b)) (< 0 from)) (- from 1) from) to))
              (set b.point (math.min (buffer.line-offset b first) (buffer.size b)))))
        (do (var last line)
            (while (and (< last count) (blank? b (+ last 1))) (set last (+ last 1)))
            (when (< line last)
              (buffer.delete-region b (buffer.line-offset b (+ line 1))
                                    (if (< last count) (buffer.line-offset b (+ last 1)) (buffer.size b))))))))

(fn comment-start [b]
  (mode.inherited b.mode :comment))

(defcommand comment-dwim [b]
  "Comment or uncomment the region's lines; with no region, go to this line's comment, adding one if needed."
  (let [c (comment-start b)]
    (if (not c)
        (editor.message "No comment syntax in this mode")
        (let [(from to) (buffer.region b)
              quoted (pick-values 1 (c:gsub "%p" "%%%0"))]
          (if from
              (let [first (buffer.line-of b from)
                    last (buffer.line-of b (if (and (< from to) (= (b.text:sub to to) "\n")) (- to 1) to))
                    lines (fcollect [i first last] i)
                    all? (accumulate [all true _ i (ipairs lines)]
                           (and all (or (blank? b i) (not= nil (: (buffer.line-text b i) :match (.. "^%s*" quoted))))))]
                (for [k (length lines) 1 -1]
                  (let [i (. lines k)
                        s (buffer.line-offset b i)
                        text (buffer.line-text b i)
                        ws (length (text:match "^%s*"))]
                    (when (not (blank? b i))
                      (if all?
                          (let [found (text:match (.. "^%s*(" quoted quoted "? ?)"))]
                            (buffer.delete-region b (+ s ws) (+ s ws (length found))))
                          (buffer.insert-at b (+ s ws) (.. c c " "))))))
                (set b.mark nil))
              (let [s (buffer.line-start b)
                    text (buffer.line-text b (buffer.line-of b b.point))
                    p (. (require :fe.sexp) :parse)
                    parsed (p b)
                    found (accumulate [hit nil cs _ (pairs parsed.comments)]
                            (or hit (when (and (<= s cs) (< cs (+ s (length text) 1))) cs)))]
                (if found
                    (buffer.goto b (+ found (length (or (b.text:match (.. "^" quoted "+ ?") (+ found 1)) ""))))
                    (not (text:match "%S"))
                    (do (buffer.goto b (buffer.line-end b))
                        (buffer.insert b (.. c c " ")))
                    (do (buffer.goto b (buffer.line-end b))
                        (buffer.insert b (.. " " c " "))))))))))

(defcommand goto-line [b n]
  "Go to a line: the count if one was given, or one read in the minibuffer."
  (fn go [line]
    (set b.mark b.point)
    (buffer.goto b (or (buffer.line-offset b (math.max 1 (math.min line (buffer.line-count b)))) 0)))
  (if editor.raw-arg
      (go n)
      (minibuffer.read "Goto line: " (fn [text] (go (or (tonumber text) (error (.. "Not a number: " text) 0)))))))

(fn window-rows [] (or editor.rows 20))

(defcommand recenter-top-bottom [b]
  "Scroll so this line is in the middle of the window; repeat for the top, then the bottom."
  (let [line (buffer.line-of b b.point)
        rows (window-rows)
        place (if (= editor.last-command :recenter-top-bottom)
                  (% (+ (or editor.recenter-place 0) 1) 3)
                  0)]
    (set editor.recenter-place place)
    (set b.top (math.max 1 (case place
                             0 (- line (math.floor (/ rows 2)))
                             1 line
                             _ (- line rows -1))))))

(defcommand move-to-window-line-top-bottom [b]
  "Move point to the middle line of the window; repeat for the top, then the bottom."
  (let [rows (window-rows)
        top (or b.top 1)
        place (if (= editor.last-command :move-to-window-line-top-bottom)
                  (% (+ (or editor.window-line-place 0) 1) 3)
                  0)
        line (case place
               0 (+ top (math.floor (/ rows 2)))
               1 top
               _ (+ top rows -1))]
    (set editor.window-line-place place)
    (buffer.goto b (or (buffer.line-offset b (math.min line (buffer.line-count b))) b.point))))

(defcommand forward-paragraph [b n]
  "Move to the end of the paragraph: the next blank line after text."
  (for [_ 1 (math.max n 1)]
    (var line (buffer.line-of b b.point))
    (let [count (buffer.line-count b)]
      (while (and (< line count) (blank? b line)) (set line (+ line 1)))
      (while (and (< line count) (not (blank? b line))) (set line (+ line 1)))
      (buffer.goto b (if (and (= line count) (not (blank? b line)))
                         (buffer.size b)
                         (buffer.line-offset b line))))))

(defcommand backward-paragraph [b n]
  "Move to the start of the paragraph: the blank line before its text."
  (for [_ 1 (math.max n 1)]
    (var line (buffer.line-of b b.point))
    (when (and (< 1 line) (= b.point (buffer.line-offset b line))) (set line (- line 1)))
    (while (and (< 1 line) (blank? b line)) (set line (- line 1)))
    (while (and (< 1 line) (not (blank? b line))) (set line (- line 1)))
    (buffer.goto b (buffer.line-offset b line))))

(defkeys editor.global
  "C-f" :forward-char "<right>" :forward-char
  "C-b" :backward-char "<left>" :backward-char
  "C-n" :next-line "<down>" :next-line
  "C-p" :previous-line "<up>" :previous-line
  "M-v" :scroll-down "<pagedown>" :scroll-up "<pageup>" :scroll-down
  "C-a" :beginning-of-line "<home>" :beginning-of-line
  "C-e" :end-of-line "<end>" :end-of-line
  "M-f" :forward-word "M-b" :backward-word
  "C-<right>" :forward-word "C-<left>" :backward-word
  "M-<" :beginning-of-buffer "M->" :end-of-buffer
  "C-d" :delete-char "<delete>" :delete-char "DEL" :delete-backward-char
  "RET" :newline
  "C-SPC" :set-mark "C-x C-x" :exchange-point-and-mark
  "C-k" :kill-line "C-w" :kill-region "M-w" :copy-region "C-y" :yank "M-y" :yank-pop
  "C-/" :undo "C-_" :undo "C-x u" :undo "C-?" :undo-redo "C-M-_" :undo-redo
  "C-u" :universal-argument "M--" :negative-argument "C--" :negative-argument
  "C-g" :keyboard-quit
  "M-x" :execute-extended-command
  "M-d" :kill-word "M-DEL" :backward-kill-word "C-S-DEL" :kill-whole-line
  "M-z" :zap-to-char "C-q" :quoted-insert "C-x h" :mark-whole-buffer
  "C-o" :open-line "C-t" :transpose-chars "M-t" :transpose-words
  "M-u" :upcase-word "M-l" :downcase-word "M-c" :capitalize-word
  "C-x C-u" :upcase-region "C-x C-l" :downcase-region
  "M-\\" :delete-horizontal-space "M-SPC" :just-one-space
  "M-^" :delete-indentation "C-x C-o" :delete-blank-lines
  "M-;" :comment-dwim "M-g g" :goto-line "M-g M-g" :goto-line
  "C-l" :recenter-top-bottom "M-r" :move-to-window-line-top-bottom
  "M-}" :forward-paragraph "M-{" :backward-paragraph)

(for [d 0 9]
  (defkeys editor.global (.. "M-" d) :digit-argument (.. "C-" d) :digit-argument))

simple
