(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local keymap (require :fe.keymap))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(local isearch (require :fe.isearch))
(defmodule replace :fe.replace {:map (keymap.new)})

(fn read-pair [what k]
  (minibuffer.read (.. what ": ")
                   (fn [from]
                     (minibuffer.read (.. what " " from " with: ")
                                      (fn [to] (k from to))
                                      nil {:history :replace-to}))
                   nil {:history :replace-from}))

(fn prompt [st]
  (set editor.echo (string.format "Query replacing %s with %s: (y or SPC, n or DEL, ! all, . once and stop, q quit)"
                                  st.from st.to)))

(fn done [st]
  (set editor.overriding nil)
  (set editor.highlight nil)
  (set replace.state nil)
  (editor.message (string.format "Replaced %d occurrence%s" st.count (if (= st.count 1) "" "s"))))

(fn next-match [st]
  (let [(s e) (isearch.find st.buffer st.from st.at st.pattern true)]
    (if s
        (do (set st.match [s e])
            (set st.buffer.point e)
            (prompt st))
        (done st))))

(fn replace-match [st]
  (let [b st.buffer
        [s e] st.match
        text (if st.pattern
                 (pick-values 1 (: (b.text:sub (+ s 1) e) :gsub st.from st.to))
                 st.to)]
    (buffer.delete-region b s e)
    (buffer.insert-at b s text)
    (set b.point (+ s (length text)))
    (set st.at (if (< s e) (+ s (length text)) (+ s (length text) 1)))
    (set st.count (+ st.count 1))))

(fn answer [st chord]
  (case chord
    (where (or "y" "SPC")) (do (replace-match st) (next-match st))
    (where (or "n" "DEL")) (do (set st.at (. st.match 2)) (next-match st))
    "!" (do (while st.match
              (replace-match st)
              (let [(s e) (isearch.find st.buffer st.from st.at st.pattern true)]
                (set st.match (when s [s e]))))
            (done st))
    "." (do (replace-match st) (done st))
    (where (or "q" "RET" "C-g")) (done st)
    _ nil)
  true)

(fn highlight [b]
  (let [st replace.state]
    (when (and st st.match (= b st.buffer))
      [[(. st.match 1) (. st.match 2) :isearch]])))

(fn replace.query [b from to pattern]
  (let [st {:buffer b :from from :to to :pattern pattern :at b.point :count 0}]
    (set replace.state st)
    (set editor.highlight highlight)
    (set editor.overriding {:keymap replace.map :default (fn [chord] (answer st chord))
                            :exit (fn [] (done st))})
    (set b.mark b.point)
    (next-match st)))

(fn replace.all [b from to pattern]
  (let [head (b.text:sub 1 b.point)
        tail (b.text:sub (+ b.point 1))
        (ok new count) (if pattern
                           (pcall string.gsub tail from to)
                           (values true (tail:gsub (pick-values 1 (from:gsub "%p" "%%%0"))
                                                   (pick-values 1 (to:gsub "%%" "%%%%")))))]
    (if (not ok)
        (editor.message (.. "Bad pattern: " (tostring new)))
        (let [point b.point]
          (when (< 0 count)
            (buffer.delete-region b point (buffer.size b))
            (buffer.insert-at b point new)
            (set b.point point))
          (editor.message (string.format "Replaced %d occurrence%s" count (if (= count 1) "" "s")))))))

(defcommand query-replace [b]
  "Replace text after point, asking at each match: y or SPC replaces, n or DEL skips, ! does the rest, . replaces once and stops, q stops."
  (read-pair "Query replace" (fn [from to] (replace.query b from to false))))

(defcommand query-replace-pattern [b]
  "Query replace a Lua pattern; the replacement can use %1 for captures."
  (read-pair "Query replace pattern" (fn [from to] (replace.query b from to true))))

(defcommand replace-string [b]
  "Replace every match of a text after point."
  (read-pair "Replace string" (fn [from to] (replace.all b from to false))))

(defcommand replace-pattern [b]
  "Replace every match of a Lua pattern after point; %1 in the replacement is a capture."
  (read-pair "Replace pattern" (fn [from to] (replace.all b from to true))))

(define-major-mode occur {:parent :special
                          :doc "Lines that matched a search: RET or o shows a line in its buffer, n and p move."})

(fn replace.occur [b needle]
  (let [lines []]
    (for [i 1 (buffer.line-count b)]
      (let [text (buffer.line-text b i)
            fold (isearch.fold? needle)
            (ok hit) (pcall string.find (if fold (text:lower) text) (if fold (needle:lower) needle) 1 true)]
        (when (and ok hit) (table.insert lines [i text]))))
    (let [header (string.format "%d matching line%s for \"%s\" in buffer: %s"
                                (length lines) (if (= 1 (length lines)) "" "s") needle b.name)
          window (require :fe.window)
          o (do (when (= 1 (length (window.leaves))) (window.split :below))
                (window.select (window.other 1))
                (editor.show "*Occur*"
                             (table.concat (doto (icollect [_ [i text] (ipairs lines)]
                                                   (string.format "%6d:%s" i text))
                                             (table.insert 1 header))
                                           "\n")
                             :occur))]
      (set o.occur-source b)
      (set o.occur-lines (icollect [_ [i] (ipairs lines)] i))
      (set o.point (or (buffer.line-offset o 2) 0))
      o)))

(defcommand occur [b]
  "List the lines of this buffer that contain a text, in *Occur*."
  (minibuffer.read "List lines matching: " (fn [needle] (replace.occur b needle)) nil {:history :occur}))

(defcommand occur-mode-goto-occurrence [b]
  "Show this match's line in its buffer, in the other window."
  (let [line (. (or b.occur-lines []) (- (buffer.line-of b b.point) 1))
        source b.occur-source]
    (when (and line source)
      (let [window (require :fe.window)]
        (when (= 1 (length (window.leaves))) (window.split :below))
        (window.select (window.other 1))
        (editor.switch source)
        (buffer.goto source (buffer.line-offset source line))))))

(defkeys (. mode.majors :occur :keymap)
  "RET" :occur-mode-goto-occurrence "o" :occur-mode-goto-occurrence
  "n" :next-line "p" :previous-line)

(defkeys editor.global
  "M-%" :query-replace "C-M-%" :query-replace-pattern "M-s o" :occur)

replace
