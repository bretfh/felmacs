(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local editor (require :fe.editor))
(defmodule sexp :fe.sexp)

(local opening {"(" ")" "[" "]" "{" "}"})
(local closing {")" "(" "]" "[" "}" "{"})

(fn sexp.parse [b ?from ?to]
  (let [cache b.sexp
        from (or ?from 0)
        to (or ?to (length b.text))]
    (if (and cache (= cache.text b.text) (= cache.from from) (= cache.to to))
        cache
        (let [text b.text
              n to
              p {: text : from : to :match {} :opens [] :strings {} :string-ends {}
                 :comments {} :comment-ends {}}
              stack []]
          (var i (+ from 1))
          (var str nil)
          (while (<= i n)
            (let [c (text:sub i i)]
              (if str
                  (if (= c "\\") (set i (+ i 1))
                      (= c "\"") (do (tset p.strings str (- i 1))
                                     (tset p.string-ends (- i 1) str)
                                     (set str nil)))
                  (= c ";") (let [stop (math.min (or (text:find "\n" i true) (+ n 1)) (+ n 1))]
                              (tset p.comments (- i 1) (- stop 2))
                              (tset p.comment-ends (- stop 2) (- i 1))
                              (set i (- stop 1)))
                  (= c "\"") (set str (- i 1))
                  (. opening c) (do (table.insert stack (- i 1))
                                    (table.insert p.opens (- i 1)))
                  (. closing c) (let [o (table.remove stack)]
                                  (if o
                                      (do (tset p.match o (- i 1))
                                          (tset p.match (- i 1) o))
                                      (when (not p.stray) (set p.stray (- i 1)))))))
            (set i (+ i 1)))
          (when str
            (tset p.strings str n)
            (set p.unterminated str))
          (set b.sexp p)
          p))))

(fn sexp.defun-bounds [b pos]
  (let [line (buffer.line-of b pos)
        count (buffer.line-count b)
        top? (fn [i] (let [t (buffer.line-text b i)] (and t (t:match "^[%(%[{]"))))]
    (var s line)
    (while (and (< 1 s) (not (top? s))) (set s (- s 1)))
    (var e (+ line 1))
    (while (and (<= e count) (not (top? e))) (set e (+ e 1)))
    (values (buffer.line-offset b s)
            (if (<= e count) (buffer.line-offset b e) (length b.text)))))

(fn sexp.near [b pos]
  (sexp.parse b (sexp.defun-bounds b pos)))

(fn char [p pos] (let [c (p.text:sub (+ pos 1) (+ pos 1))] (when (not= c "") c)))

(fn atom? [c] (and c (not (c:match "[%s%(%)%[%]{}\";]"))))

(fn sexp.in-string? [b pos]
  (let [p (sexp.parse b)]
    (accumulate [hit false s e (pairs p.strings)]
      (or hit (and (< s pos) (<= pos e))))))

(fn skip-forward [p pos]
  (var at pos)
  (var going true)
  (while going
    (let [c (char p at)]
      (if (and c (c:match "%s")) (set at (+ at 1))
          (. p.comments at) (set at (+ (. p.comments at) 1))
          (set going false))))
  at)

(fn skip-backward [p pos]
  (var at pos)
  (var going true)
  (while going
    (let [c (char p (- at 1))]
      (if (and c (c:match "%s")) (set at (- at 1))
          (. p.comment-ends (- at 1)) (set at (. p.comment-ends (- at 1)))
          (set going false))))
  at)

(fn sexp.forward [b pos]
  (let [p (sexp.parse b)
        at (skip-forward p pos)
        c (char p at)]
    (if (not c) nil
        (. opening c) (let [m (. p.match at)] (when m (+ m 1)))
        (. closing c) nil
        (= c "\"") (let [e (. p.strings at)] (when e (+ e 1)))
        (do (var e at)
            (while (atom? (char p e)) (set e (+ e 1)))
            e))))

(fn sexp.backward [b pos]
  (let [p (sexp.parse b)
        at (skip-backward p pos)
        c (char p (- at 1))]
    (if (not c) nil
        (. closing c) (. p.match (- at 1))
        (. opening c) nil
        (and (= c "\"") (. p.string-ends (- at 1))) (. p.string-ends (- at 1))
        (do (var s at)
            (while (atom? (char p (- s 1))) (set s (- s 1)))
            s))))

(fn sexp.containing [b pos ?near]
  (let [p (if ?near (sexp.near b pos) (sexp.parse b))]
    (accumulate [found nil _ o (ipairs p.opens)]
      (if (and (< o pos) (let [m (. p.match o)] (or (not m) (<= pos m))))
          o
          found))))

(fn sexp.down [b pos]
  (let [p (sexp.parse b)]
    (accumulate [found nil _ o (ipairs p.opens)]
      (or found (when (<= pos o) (+ o 1))))))

(fn moving [b n step what]
  (for [_ 1 (math.abs n)]
    (let [to (step b b.point)]
      (if to (buffer.goto b to) (error (.. "No " what) 0)))))

(defcommand forward-sexp [b n]
  "Move past the next expression: a list, a string or a symbol."
  (moving b n (if (< n 0) sexp.backward sexp.forward) "expression here"))

(defcommand backward-sexp [b n]
  "Move back over the previous expression."
  (moving b n (if (< n 0) sexp.forward sexp.backward) "expression here"))

(defcommand backward-up-list [b n]
  "Move to the start of the list around point."
  (moving b n sexp.containing "list around point"))

(defcommand down-list [b n]
  "Move into the next list."
  (moving b n sexp.down "list ahead"))

(defcommand kill-sexp [b n]
  "Kill the expression after point."
  (let [start b.point]
    (moving b n sexp.forward "expression here")
    ((. (require :fe.simple) :kill) (buffer.delete-region b start b.point))))

(defkeys editor.global
  "C-M-f" :forward-sexp "C-M-b" :backward-sexp
  "C-M-u" :backward-up-list "C-M-d" :down-list
  "C-M-k" :kill-sexp)

sexp
