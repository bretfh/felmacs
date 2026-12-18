(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local keymap (require :fe.keymap))
(local editor (require :fe.editor))
(defmodule isearch :fe.isearch {:last "" :map (keymap.new)})

(fn isearch.fold? [s exact]
  (if (= nil exact) (not (s:match "%u")) (not exact)))

(fn lowered [b]
  (when (not= b.lower-of b.text)
    (set b.lower (b.text:lower))
    (set b.lower-of b.text))
  b.lower)

(fn isearch.find [b s from ?pattern ?exact]
  (let [fold (and (not ?pattern) (isearch.fold? s ?exact))
        text (if fold (lowered b) b.text)
        needle (if (and fold (not ?pattern)) (s:lower) s)
        (ok i j) (pcall string.find text needle (+ from 1) (not ?pattern))]
    (when (and ok i (<= i (+ j 1)) (or (<= i j) ?pattern))
      (values (- i 1) j))))

(fn isearch.find-backward [b s before ?pattern ?exact]
  (var at 0)
  (var found nil)
  (var going true)
  (while going
    (let [(s0 e0) (isearch.find b s at ?pattern ?exact)]
      (if (and s0 (< s0 before))
          (do (set found [s0 e0]) (set at (+ s0 1)))
          (set going false))))
  (when found (values (. found 1) (. found 2))))

(fn isearch.matches [b s from to ?pattern ?exact]
  (let [out []]
    (when (< 0 (length s))
      (var at from)
      (var going true)
      (while going
        (let [(s0 e0) (isearch.find b s at ?pattern ?exact)]
          (if (and s0 (< s0 to) (< s0 e0) (< (length out) 200))
              (do (table.insert out [s0 e0]) (set at e0))
              (set going false)))))
    out))

(fn echo [st]
  (set editor.echo (.. (if st.failing "Failing " "") (if st.wrapped "Wrapped " "")
                       (if st.pattern "Pattern " "") "I-search" (if st.forward "" " backward") ": "
                       st.string)))

(fn search [st]
  (let [b st.buffer]
    (if (= "" st.string)
        (do (set st.match nil) (set st.failing false))
        (let [(s e) (if st.forward
                        (isearch.find b st.string st.at st.pattern st.case)
                        (isearch.find-backward b st.string st.at st.pattern st.case))]
          (if s
              (do (set st.match [s e])
                  (set st.failing false)
                  (set b.point (if st.forward e s)))
              (set st.failing true))))
    (echo st)))

(fn push [st]
  (table.insert st.stack {:string st.string :at st.at :match st.match :point st.buffer.point
                          :failing st.failing :wrapped st.wrapped}))

(fn finish [st]
  (set editor.overriding nil)
  (set editor.highlight nil)
  (set isearch.state nil)
  (when (< 0 (length st.string)) (set isearch.last st.string))
  (when (not= st.origin st.buffer.point)
    (set st.buffer.mark st.origin)))

(fn highlight [b from to]
  (let [st isearch.state]
    (when (and st (= b st.buffer))
      (let [ranges (icollect [_ [s e] (ipairs (isearch.matches b st.string from to st.pattern st.case))]
                     [s e :lazy-highlight])]
        (when st.match (table.insert ranges [(. st.match 1) (. st.match 2) :isearch]))
        ranges))))

(fn add [st text]
  (push st)
  (when st.match (set st.at (if st.forward (. st.match 1) (+ (. st.match 2) 1))))
  (set st.string (.. st.string text))
  (search st))

(fn isearch.start [b forward pattern]
  (let [st {:buffer b :forward forward :pattern pattern :origin b.point :at b.point
            :string "" :stack []}]
    (set isearch.state st)
    (set editor.highlight highlight)
    (set editor.overriding
         {:keymap isearch.map
          :default (fn [chord]
                     (let [c (if (= chord "SPC") " " chord)]
                       (when (= 1 (length c))
                         (add st c)
                         true)))
          :exit (fn [] (finish st))})
    (echo st)))

(fn again [forward]
  (let [st isearch.state]
    (push st)
    (set st.forward forward)
    (when (= "" st.string) (set st.string isearch.last))
    (if st.failing
        (do (set st.at (if forward 0 (buffer.size st.buffer)))
            (set st.wrapped true))
        st.match
        (set st.at (if forward (. st.match 2) (. st.match 1))))
    (search st)))

(defcommand isearch-forward [b]
  "Search forward as you type. C-s again finds the next match, DEL backs up, RET stays, C-g goes back where you started."
  (if isearch.state (again true) (isearch.start b true false)))

(defcommand isearch-backward [b]
  "Search backward as you type. C-r again finds the one before."
  (if isearch.state (again false) (isearch.start b false false)))

(defcommand isearch-forward-pattern [b]
  "Search forward for a Lua pattern as you type (Lua patterns, not regexps: %d, %a, .-, [...])."
  (if isearch.state (again true) (isearch.start b true true)))

(defcommand isearch-backward-pattern [b]
  "Search backward for a Lua pattern as you type."
  (if isearch.state (again false) (isearch.start b false true)))

(defcommand isearch-exit [b]
  "Stop searching and stay at the match."
  (let [st isearch.state]
    (when st
      (set editor.overriding nil)
      (finish st)
      (editor.message (if (not= st.origin b.point) "Mark saved where search started" "")))))

(defcommand isearch-abort [b]
  "Stop searching and go back where the search started."
  (let [st isearch.state]
    (when st
      (set editor.overriding nil)
      (finish st)
      (set b.mark nil)
      (set b.point st.origin)
      (editor.message "Quit"))))

(defcommand isearch-delete-char [b]
  "Undo the last step of the search: a character typed or a C-s."
  (let [st isearch.state
        last (table.remove st.stack)]
    (when last
      (set st.string last.string)
      (set st.at last.at)
      (set st.match last.match)
      (set st.failing last.failing)
      (set st.wrapped last.wrapped)
      (set b.point last.point)
      (echo st))))

(defcommand isearch-toggle-case-fold [b]
  "Toggle matching case. By default, a search with no capitals ignores case."
  (let [st isearch.state]
    (set st.case (not (if (= nil st.case) (not (isearch.fold? st.string)) st.case)))
    (search st)
    (editor.message (if st.case "Case matters" "Case ignored"))))

(defcommand isearch-yank-word [b]
  "Add the rest of the word after point to the search."
  (let [st isearch.state
        at b.point]
    (buffer.forward-word b)
    (let [text (b.text:sub (+ at 1) b.point)]
      (set b.point at)
      (add st text))))

(defkeys isearch.map
  "C-s" :isearch-forward "C-r" :isearch-backward
  "C-M-s" :isearch-forward-pattern "C-M-r" :isearch-backward-pattern
  "RET" :isearch-exit "C-g" :isearch-abort "ESC" :isearch-abort
  "DEL" :isearch-delete-char "M-c" :isearch-toggle-case-fold "C-w" :isearch-yank-word)

(defkeys editor.global
  "C-s" :isearch-forward "C-r" :isearch-backward
  "C-M-s" :isearch-forward-pattern "C-M-r" :isearch-backward-pattern)

isearch
