(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local fennel (require :fennel))
(local load (require :fe.load))
(local ns (require :fe.ns))
(local dialect (require :fe.dialect))
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local hook (require :fe.hook))
(local minibuffer (require :fe.minibuffer))
(defmodule fennel-mode :fe.fennel-mode)

(local specials {:ns true :in-ns true})
(each [s (dialect.names:gmatch "%S+")] (tset specials s true))
(each [s (string.gmatch "fn lambda λ let local var set global if when unless do each for while case match case-try match-try collect icollect accumulate fcollect faccumulate macro macros import-macros require-macros tset values and or not quote hashfn partial -> ->> -?> -?>> doto require include with-open pick-values pick-args comment" "%S+")]
  (tset specials s true))

(fn paint [face text] [face text])

(fn fennel-mode.line [line in-string]
  (let [out []]
    (var i 1)
    (var str in-string)
    (var previous nil)
    (let [n (length line)]
      (while (<= i n)
        (let [c (line:sub i i)]
          (if str
              (let [stop (do (var j i)
                             (var found nil)
                             (while (and (not found) (<= j n))
                               (let [d (line:sub j j)]
                                 (if (= d "\\") (set j (+ j 2))
                                     (= d "\"") (set found j)
                                     (set j (+ j 1)))))
                             found)]
                (table.insert out (paint :string (line:sub i (or stop n))))
                (set i (+ (or stop n) 1))
                (when stop (set str false)))
              (= c ";") (do (table.insert out (paint :comment (line:sub i)))
                            (set i (+ n 1)))
              (= c "\"") (do (set str true)
                             (table.insert out (paint :string "\""))
                             (set i (+ i 1)))
              (c:match "[%(%)%[%]{}]") (do (set previous c)
                                           (table.insert out (paint :delimiter c))
                                           (set i (+ i 1)))
              (c:match "%s") (let [ws (line:match "^%s+" i)]
                               (table.insert out [:default ws])
                               (set i (+ i (length ws))))
              (let [word (line:match "^[^%s%(%)%[%]{}\";]+" i)
                    color (if (word:match "^:") :constant
                              (word:match "^%-?%d") :number
                              (or (= word "nil") (= word "false") (= word "true")) :constant
                              (or (= previous "ns") (= previous "in-ns")) :namespace
                              (or (= previous "fn") (= previous "macro") (and previous (previous:match "^def"))) :definition
                              (or (= previous "local") (= previous "var") (= previous "global") (= previous ":as")) :binding
                              (. specials word) :keyword
                              (= previous "(") :call
                              (word:find "[%.:]") :namespace
                              :default)]
                (set previous word)
                (table.insert out (paint color word))
                (set i (+ i (length word)))))))
      (values out str))))

(fn fennel-mode.paint [b from to]
  (buffer.sync b)
  (let [cache (or b.caches.fennel (doto {:valid 0 :state {}} (->> (tset b.caches :fennel))))
        out {}
        last (math.min to (buffer.line-count b))]
    (when (< cache.valid 1)
      (tset cache.state 1 false)
      (set cache.valid 1))
    (for [i (+ cache.valid 1) from]
      (let [(_ still) (fennel-mode.line (buffer.line-text b (- i 1)) (. cache.state (- i 1)))]
        (tset cache.state i still)))
    (set cache.valid (math.max cache.valid from))
    (var str (. cache.state from))
    (for [i from last]
      (let [(painted still) (fennel-mode.line (buffer.line-text b i) str)]
        (when (and b.inline-result (= b.inline-result.line i) (= b.inline-result.text b.text))
          (table.insert painted [:ghost (.. "   => " b.inline-result.value)]))
        (tset out i painted)
        (set str still)))
    out))

(define-major-mode fennel {:parent :prog :comment ";" :eldoc :fennel
                           :indent (fn [b line-start] (fennel-mode.indent b line-start))
                           :font-lock (fn [b from to] (fennel-mode.paint b from to))
                           :doc "Editing Fennel: syntax colors, eval and module reload."})
(mode.auto "%.fnl$" :fennel)

(fn fennel-mode.evaluate [b code ?from ?full]
  (let [path (or b.file b.name)
        line (if ?from (buffer.line-of b ?from) 1)]
    (when (and (not ?full) (not= b.mode :fennel-repl) (dialect.header? b.text)
               (not (dialect.header? code)))
      (let [(name form) (dialect.split fennel b.text)]
        (when (or (not= name (ns.context b)) (not (ns.get name)))
          (ns.eval (b.text:sub 1 (. (fennel.ast-source form) :byteend)) path b))))
    (ns.eval (.. (string.rep "\n" (- line 1)) code) path b ?full editor.handler)))

(fn fennel-mode.eval [b code ?from ?full]
  (let [(ok value) (pcall fennel-mode.evaluate b code ?from ?full)]
    (if ok
        (let [text (fennel.view value)]
          (when (and ?from (= b.mode :fennel))
            (set b.inline-result {:line (buffer.line-of b b.point) :text b.text
                                  :value (pick-values 1 (: (text:sub 1 100) :gsub "\n" " "))}))
          (editor.message text))
        (editor.error value))))

(hook.add :key :clear-inline (fn [] (when editor.current (set editor.current.inline-result nil))))
(local sexp (require :fe.sexp))

(fn fennel-mode.sexp-before [b]
  (let [start (sexp.backward b b.point)]
    (if start (b.text:sub (+ start 1) b.point) "")))

(local fennel-syntax (fennel.syntax))
(local body-forms {})
(each [s (string.gmatch "fn lambda λ let when unless do each for while case match case-try match-try collect icollect accumulate fcollect faccumulate macro macros with-open doto if-let when-let" "%S+")]
  (tset body-forms s true))

(fn body? [head]
  (or (. body-forms head) (?. fennel-syntax head :body-form?) (head:match "^def") (head:match "^with%-") (head:match "^define%-")))

(fn column [b pos] (- pos (buffer.line-start b pos)))

(fn fennel-mode.indent [b line-start]
  (let [open (sexp.containing b line-start)]
    (if (sexp.in-string? b line-start) nil
        (not open) 0
        (let [col (column b open)
              text b.text]
          (if (not= "(" (text:sub (+ open 1) (+ open 1)))
              (+ col 1)
              (let [head (text:match "^[^%s%(%)%[%]{}\";]+" (+ open 2))]
                (if (not head) (+ col 1)
                    (body? head) (+ col 2)
                    (let [after (+ open 1 (length head))
                          arg (text:find "%S" (+ after 1))]
                      (if (and arg (< (- arg 1) (buffer.line-end b open))
                               (not= ";" (text:sub arg arg)))
                          (column b (- arg 1))
                          (+ col 1))))))))))

(defcommand eval-buffer [b]
  "Evaluate the whole buffer as Fennel; show the last value."
  (fennel-mode.eval b b.text 0 true))

(defcommand eval-last-sexp [b]
  "Evaluate the expression before point; show its value."
  (fennel-mode.eval b (fennel-mode.sexp-before b) (sexp.backward b b.point)))

(defcommand reload-module [b]
  "Save this file and reload it as a module, without reloading the UI."
  (let [name (and b.file (load.name-of b.file))]
    (if (not name)
        (editor.message "Buffer is not a module file")
        (do (editor.save b)
            (load.reload name)
            (editor.message (.. "Reloaded " name))))))

;; Read aliases from unsaved code without running the buffer or loading a
;; module with side effects. Keep the scan bounded on large files.
(fn local-names [b]
  (if (and b.completion-cache (= b.text b.completion-cache.text)) b.completion-cache
      (let [text (b.text:sub 1 16384)
            cache {:text b.text :aliases {} :names {} :signatures {}}]
        (each [key path (text:gmatch "%(local%s+([%w_%-]+)%s+%(require%s+:([%w_.%-]+)")]
          (tset cache.aliases key path))
        (each [path key (text:gmatch "%[([%w_.%-]+)%s+:as%s+([%w_%-]+)%s*%]")]
          (tset cache.aliases key path))
        (each [form key (text:gmatch "%(([%w%-]+)%s+([%w_%-!?]+)")]
          (when (or (= form :fn) (= form :local) (= form :var) (form:match "^def"))
            (tset cache.names key true)))
        (each [form name args pos (text:gmatch "%(([%w%-]+)%s+([%w_.%-!?]+)%s+(%b[])()")]
          (when (or (= form :fn) (= form :defn) (= form :defn-) (= form :defcommand)
                    (= form :defgeneric) (= form :macro))
            (tset cache.signatures name [args (text:match "^%s*\"([^\"\n]+)\"" pos)])))
        (set b.completion-cache cache)
        cache)))

(fn fennel-mode.resolve [name ?b]
  (when (and name (not= name ""))
    (let [b (or ?b editor.current)
          root (name:match "^[^%.:]+")
          path (and b root (not= b.mode :fennel-repl) (. (local-names b) :aliases root))
          module (and path (. load.modules path))]
      (if module
          (accumulate [v module k (name:gmatch "[%.:]([^%.:]+)")]
            (when (= :table (type v)) (. v k)))
          (ns.resolve b name)))))

(fn fennel-mode.symbol-before [b ?pos]
  (or (: (b.text:sub 1 (or ?pos b.point)) :match "[^%s%(%)%[%]{}\"';,@`~]+$") ""))

(fn fennel-mode.symbol-at [b]
  (let [before (fennel-mode.symbol-before b)
        after (or (b.text:match "^[^%s%(%)%[%]{}\"';,@`~]+" (+ b.point 1)) "")]
    (.. before after)))

(defcommand eval-expression [b]
  "Read a Fennel expression in the minibuffer and show its value."
  (minibuffer.read "Eval: " (fn [code] (fennel-mode.eval b code)) nil {:history :eval}))

(fn fennel-mode.defun-at [b]
  (let [p (sexp.parse b)
        outer (accumulate [found nil _ o (ipairs p.opens)]
                (if (and (not found) (<= o b.point) (let [m (. p.match o)] (and m (< b.point (+ m 1)))))
                    o
                    found))]
    (if outer
        (values outer (+ (. p.match outer) 1))
        (let [start (sexp.backward b b.point)]
          (when start (values start b.point))))))

(defcommand eval-defun [b]
  "Evaluate the top-level form around point, or the one just before it."
  (let [(from to) (fennel-mode.defun-at b)]
    (if from
        (fennel-mode.eval b (b.text:sub (+ from 1) to) from)
        (editor.message "No form here"))))

(fn fennel-mode.completions [b prefix ?automatic]
  (let [base (prefix:match "^(.*)[%.:][^%.:]*$")
        seen {}
        out []]
    (fn add [name]
      (when (and (= :string (type name)) (not (. seen name))
                 (= prefix (name:sub 1 (length prefix))))
        (tset seen name true)
        (table.insert out name)))
    (if base
        (let [value (fennel-mode.resolve base b)
              sep (prefix:sub (+ (length base) 1) (+ (length base) 1))]
          (when (= :table (type value))
            (each [k (pairs value)] (add (.. base sep (tostring k))))
            (let [mt (getmetatable value)]
              (when (and mt (= :table (type mt.__index)))
                (each [k (pairs mt.__index)] (add (.. base sep (tostring k))))))))
        (let [space (ns.space (ns.context b))]
          (when (not= b.mode :fennel-repl)
            (each [k (pairs (. (local-names b) :names))] (add k))
            (each [k (pairs (. (local-names b) :aliases))] (add k)))
          (each [_ k (ipairs [:make :class-of :is-a? :await-event :sleep :resources :dir :doc :source :inspect :in-ns :ns])] (add k))
          (each [k (pairs space.defs)] (add k))
          (each [k (pairs space.aliases)] (add k))
          (each [k (dialect.names:gmatch "%S+")] (add k))
          (each [k (pairs space.compiler.macros)] (add k))
          (each [k (pairs load.env)] (add k))
          (each [k (pairs _G)] (add k))
          (each [k (pairs specials)] (add k))
          (each [k (pairs fennel-syntax)] (add k))
          (when (not ?automatic)
            (each [word (b.text:gmatch "[^%s%(%)%[%]{}\"';,@`~]+")]
              (when (not= word prefix) (add word))))))
    (minibuffer.rank out prefix (when (not base) specials))))

(defcommand completion-at-point [b]
  "Complete the symbol before point from the globals, module fields and words of the buffer."
  (let [prefix (fennel-mode.symbol-before b)
        start (- b.point (length prefix))
        hits (fennel-mode.completions b prefix)]
    (fn finish [choice]
      (buffer.delete-region b start b.point)
      (buffer.insert-at b start choice)
      (set b.point (+ start (length choice))))
    (var common (. hits 1))
    (each [_ h (ipairs hits)]
      (while (not= common (h:sub 1 (length common)))
        (set common (common:sub 1 -2))))
    (if (= 0 (length hits)) (editor.message "No completions")
        (= 1 (length hits)) (finish (. hits 1))
        (< (length prefix) (length common)) (finish common)
        (minibuffer.read "Complete: " finish (fn [] hits) {:initial prefix :require true :preferred specials}))))

(fn fennel-mode.describe [value]
  (when (= :function (type value))
    (let [args (fennel.metadata:get value :fnl/arglist)
          doc (fennel.metadata:get value :fnl/docstring)]
      (when (or args doc)
        (values (if args (.. "[" (table.concat (icollect [_ a (ipairs args)] (tostring a)) " ") "]") "")
                doc)))))

(fn fennel-mode.signature [b name]
  (when name
    (let [local-def (and (= b.mode :fennel) (. (local-names b) :signatures name))]
      (if local-def (values (. local-def 1) (. local-def 2))
          (fennel-mode.describe (fennel-mode.resolve name b))))))

(fn fennel-mode.eldoc [b]
  (let [open (sexp.containing b b.point true)
        head (and open (b.text:match "^%(([^%s%(%)%[%]{}\"';]+)" (+ open 1)))
        (args doc) (fennel-mode.signature b head)]
    (when (or args doc)
      (.. head " " (or args "") (if doc (.. "  " (or (doc:match "^[^\n]*") doc)) "")))))

(hook.add :post-command :eldoc
          (fn []
            (let [b editor.current]
              (when (and b (not editor.minibuffer) (not editor.overriding)
                         (= :fennel (and b.mode (mode.inherited b.mode :eldoc)))
                         (or (= editor.echo "") (= editor.echo editor.echo-before)))
                (let [(ok text) (pcall fennel-mode.eldoc b)
                      text (and ok text)]
                  (set editor.echo (or text ""))
                  (set editor.eldoc-shown text))))))

(fn fennel-mode.balanced? [b]
  (let [p (sexp.parse b)
        open (accumulate [n nil _ o (ipairs p.opens)] (or n (when (not (. p.match o)) o)))]
    (if p.stray (values false p.stray "Unmatched closing bracket")
        open (values false open "Unmatched bracket")
        true)))

(defcommand check-parens [b]
  "Check that every bracket is matched; go to the first one that is not."
  (let [(ok at why) (fennel-mode.balanced? b)]
    (if ok
        (editor.message "Brackets are balanced")
        (do (buffer.goto b at) (editor.message why)))))

(defcommand compile-buffer [b]
  "Compile the buffer as Fennel without running it and report errors. With C-u, show the Lua in *fennel-compiled*."
  (let [(ok code) (pcall (fn []
                            (let [(name _ body) (dialect.split fennel b.text)]
                              (fennel.compileString (if name (.. dialect.prefix body) b.text)
                                                    {:filename (or b.file b.name) :useMetadata true}))))]
    (if (not ok)
        (editor.error code)
        editor.raw-arg
        (let [window (require :fe.window)
              here b]
          (when (= 1 (length (window.leaves))) (window.split :below))
          (window.select (window.other 1))
          (editor.show "*fennel-compiled*" code :special)
          (window.select (accumulate [w nil _ x (ipairs (window.leaves))] (or w (when (= x.buffer here) x)))))
        (editor.message (string.format "Compiled: %d lines of Lua" (select 2 (code:gsub "\n" "")))))))

(mode.add-hook :fennel
               (fn [b] (set b.locals.check-parens true))
               :check-parens)

(hook.add :before-save :check-parens
          (fn [b]
            (when b.locals.check-parens
              (let [(ok at why) (fennel-mode.balanced? b)]
                (when (not ok)
                  (let [(line) (buffer.line-col b at)]
                    (set b.save-warning (string.format "%s at line %d" why line))))))))

(defkeys (. mode.majors :fennel :keymap)
  "C-c C-c" :eval-buffer
  "C-c C-r" :reload-module
  "C-M-x" :eval-defun
  "C-c C-k" :compile-buffer
  "M-TAB" :completion-at-point "C-M-i" :completion-at-point)

(defkeys editor.global
  "C-x C-e" :eval-last-sexp
  "M-:" :eval-expression)

fennel-mode
