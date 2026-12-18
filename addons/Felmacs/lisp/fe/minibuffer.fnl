(import-macros {: defmodule : defcommand : defvar : define-major-mode : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(defmodule minibuffer :fe.minibuffer {:histories {}})

(defvar minibuffer.history-length 50 "Answers kept for M-p in each minibuffer history.")
(defvar minibuffer.shown 8 "Completions listed under the prompt.")

(define-major-mode minibuffer
  {:doc "Reading an answer: RET accepts, TAB completes, C-n/C-p or arrows pick a completion, M-p/M-n go through history, C-g quits."})

(fn minibuffer.read [prompt done ?complete ?opts]
  (let [opts (or ?opts {})
        mini (buffer.new "*minibuffer*" (or opts.initial ""))
        history (or opts.history prompt)]
    (set mini.minibuffer? true)
    (set mini.prompt (if opts.default
                         (pick-values 1 (prompt:gsub ": $" (.. " (default " opts.default "): ")))
                         prompt))
    (set mini.default opts.default)
    (set mini.require opts.require)
    (set mini.done done)
    (set mini.complete ?complete)
    (set mini.preferred opts.preferred)
    (set mini.history history)
    (set mini.history-at 0)
    (set mini.selected 1)
    (set mini.point (length mini.text))
    (set mini.return editor.current)
    (mode.set-major mini :minibuffer)
    (set editor.minibuffer mini)
    (editor.switch mini)))

(fn remember [mini value]
  (let [list (or (. minibuffer.histories mini.history) [])]
    (tset minibuffer.histories mini.history list)
    (when (and (not= value "") (not= value (. list 1)))
      (table.insert list 1 value)
      (when (< minibuffer.history-length (length list)) (table.remove list)))))

(fn minibuffer.exit [?value]
  (let [mini editor.minibuffer]
    (when mini
      (set editor.minibuffer nil)
      (set editor.current mini.return)
      (editor.changed)
      (when (not= nil ?value)
        (let [value (if (and (= ?value "") mini.default) mini.default ?value)]
          (remember mini value)
          (buffer.boundary mini.return)
          (mini.done value))))))

(fn minibuffer.rank [hits text ?preferred]
  ;; Keep unfiltered menus alphabetical. For a query, prefer exact spelling,
  ;; language forms and the shortest remaining suffix in each match tier.
  (if (= text "") (table.sort hits)
      (let [scores {}]
        (each [_ name (ipairs hits)]
          (tset scores name
                (if (= name text) 0
                    (= (length name) (length text)) 1
                    (and ?preferred (. ?preferred name)) 2
                    (= (name:sub 1 (length text)) text) 3
                    4)))
        (table.sort hits
                    (fn [a b]
                      (if (not= (. scores a) (. scores b)) (< (. scores a) (. scores b))
                          (not= (length a) (length b)) (< (length a) (length b))
                          (< a b))))))
  hits)

(fn in-order? [word query]
  (var pos 0)
  (var i 1)
  (while (and pos (<= i (length query)))
    (set pos (word:find (query:sub i i) (+ pos 1) true))
    (set i (+ i 1)))
  pos)

(fn minibuffer.matches [text all ?preferred]
  (let [lower (text:lower)
        seen {}
        out []
        tiers [[] [] [] []]]
    (each [_ c (ipairs all)]
      (when (not (. seen c))
        (tset seen c true)
        (let [word (c:lower)
              at (word:find lower 1 true)
              tier (if (= at 1) 1
                       (and at (: (word:sub (- at 1) (- at 1)) :match "%W")) 2
                       at 3
                       (in-order? word lower) 4)]
          (when tier (table.insert (. tiers tier) c)))))
    (each [_ hits (ipairs tiers)]
      (each [_ c (ipairs (minibuffer.rank hits text ?preferred))]
        (table.insert out c)))
    out))

(fn minibuffer.candidates [mini]
  (when mini.complete
    (when (not= mini.cached-text mini.text)
      (set mini.cached-text mini.text)
      (set mini.cached (minibuffer.matches mini.text (or (mini.complete mini.text) []) mini.preferred))
      (set mini.selected 1)
      (set mini.moved false))
    mini.cached))

(fn common-prefix [words]
  (var prefix (. words 1))
  (each [_ w (ipairs words)]
    (while (not= (prefix:lower) (: (w:sub 1 (length prefix)) :lower))
      (set prefix (prefix:sub 1 -2))))
  prefix)

(fn set-text [b text]
  (set b.text text)
  (set b.moved false)
  (buffer.goto b (length text)))

(defcommand minibuffer-complete [b]
  "Complete as far as the choices agree; show how many there are."
  (let [hits (minibuffer.candidates b)]
    (if (not hits) nil
        (= 0 (length hits)) (editor.message "No match")
        b.moved (set-text b (. hits b.selected))
        (let [prefixed (icollect [_ c (ipairs hits)]
                         (when (= (b.text:lower) (: (c:sub 1 (length b.text)) :lower)) c))
              prefix (if (< 0 (length prefixed)) (common-prefix prefixed) (. hits b.selected))]
          (when (< (length b.text) (length prefix))
            (set-text b prefix))
          (when (= 1 (length hits)) (set-text b (. hits 1)))))))

(defcommand exit-minibuffer [b]
  "Accept the selected completion, or the typed answer when no choice is required."
  (let [hits (minibuffer.candidates b)
        choice (and hits (. hits b.selected))
        exact (and hits (accumulate [hit false _ c (ipairs hits)] (or hit (= c b.text))))]
    (if (and choice (or b.moved (and b.require (not exact) (not= b.text ""))))
        (minibuffer.exit choice)
        (and b.require hits (not exact) (not= b.text ""))
        (editor.message "No match")
        (minibuffer.exit b.text))))

(defcommand exit-minibuffer-as-typed [b]
  "Accept the text exactly as typed, ignoring the completions."
  (minibuffer.exit b.text))

(fn move-selection [b n]
  (let [hits (minibuffer.candidates b)]
    (when (and hits (< 0 (length hits)))
      (set b.moved true)
      (set b.selected (+ (% (+ b.selected n -1) (length hits)) 1)))))

(defcommand minibuffer-next-completion [b n]
  "Select the next completion."
  (move-selection b n))

(defcommand minibuffer-previous-completion [b n]
  "Select the previous completion."
  (move-selection b (- n)))

(fn history-step [b n]
  (let [list (or (. minibuffer.histories b.history) [])
        at (math.max 0 (math.min (+ b.history-at n) (length list)))]
    (when (= b.history-at 0) (set b.typed b.text))
    (set b.history-at at)
    (set-text b (if (= at 0) (or b.typed "") (. list at)))))

(defcommand previous-history-element [b n]
  "Replace the text with the answer before it in this prompt's history."
  (history-step b n))

(defcommand next-history-element [b n]
  "Replace the text with the next answer in this prompt's history."
  (history-step b (- n)))

(defkeys (. mode.majors :minibuffer :keymap)
  "RET" :exit-minibuffer
  "M-RET" :exit-minibuffer-as-typed
  "TAB" :minibuffer-complete
  "C-n" :minibuffer-next-completion "<down>" :minibuffer-next-completion
  "C-p" :minibuffer-previous-completion "<up>" :minibuffer-previous-completion
  "M-p" :previous-history-element "M-n" :next-history-element)

minibuffer
