(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local fennel (require :fennel))
(local ns (require :fe.ns))
(local buffer (require :fe.buffer))
(local fs (require :fe.fs))
(local mode (require :fe.mode))
(local command (require :fe.command))
(local custom (require :fe.custom))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(local fennel-mode (require :fe.fennel-mode))
(defmodule xref :fe.xref {:stack []})

(local forms ["fn" "local" "var" "global" "macro" "defcommand" "defvar" "defcustom"
              "define-major-mode" "define-minor-mode" "defmodule"])

(fn xref.search [name ?path]
  (let [quoted (pick-values 1 (name:gsub "%p" "%%%0"))]
    (accumulate [found nil _ path (ipairs (fs.paths))]
      (or found
          (when (and (or (not ?path) (= path ?path)) (path:match "%.fnl$"))
            (let [text (fs.read path)]
              (accumulate [hit nil _ form (ipairs forms)]
                (or hit
                    (let [at (text:find (.. "%(" form "%s+" quoted "[%s%[%]%)]"))]
                      (when at
                        {: path :line (+ 1 (select 2 (: (text:sub 1 at) :gsub "\n" "")))}))))))))))

(fn xref.locate [name]
  (let [(alias key) (name:match "^([^.]+)%.(.+)$")
        module (and alias (?. ns.spaces (ns.context editor.current) :aliases alias))
        record (or (ns.record editor.current name) (command.get name) (. custom.vars name)
                   (. mode.majors name) (. mode.minors name))]
    (if (and record record.file (fs.exists? record.file))
        {:path record.file :line record.line}
        module (let [path ((. (require :fe.load) :find) module)]
                 (when path (xref.search (.. (module:match "[^.]+$") "." key) path)))
        (xref.search name))))

(fn xref.visit [where]
  (let [b (editor.visit where.path)]
    (editor.switch b)
    (buffer.goto b (or (buffer.line-offset b (math.max 1 (or where.line 1))) 0))
    b))

(defcommand xref-find-definitions [b]
  "Go to where the symbol at point is defined: a command, variable, mode or function. M-, comes back."
  (let [name (fennel-mode.symbol-at b)]
    (fn go [n]
      (let [where (xref.locate n)]
        (if (not where)
            (editor.message (.. "No definition found for " n))
            (do (table.insert xref.stack {:buffer b :point b.point})
                (xref.visit where)
                (editor.message (.. where.path " line " where.line))))))
    (if (= name "")
        (minibuffer.read "Find definition: " go nil {:history :symbol})
        (go name))))

(defcommand xref-go-back [b]
  "Go back to where M-. was used."
  (let [last (table.remove xref.stack)]
    (if (and last (editor.get last.buffer.name))
        (do (editor.switch last.buffer)
            (buffer.goto last.buffer last.point))
        (editor.message "No previous location"))))

(fn xref.describe [name]
  (let [c (command.get name)
        definition (ns.record editor.current name)
        v (. custom.vars name)
        value (fennel-mode.resolve name)
        (args doc) (fennel-mode.describe value)
        where (xref.locate name)
        parts []]
    (when definition
      (table.insert parts (.. definition.id " (" definition.kind ")"))
      (when (and definition.doc (not (or doc c v))) (table.insert parts definition.doc))
      (when (not= :function (type value)) (table.insert parts (fennel.view value {:depth 2}))))
    (when c (table.insert parts (.. name " is a command.\n\n" (or c.doc "Not documented."))))
    (when v (table.insert parts (.. name " is a variable; its value is " (fennel.view (custom.get name))
                                    ".\n\n" (or v.doc "Not documented."))))
    (when (or args doc)
      (table.insert parts (.. "(" name (if (and args (not= args "[]")) (.. " " (args:sub 2 -2)) "") ")\n\n"
                              (or doc "Not documented."))))
    (when (and (= 0 (length parts)) (not= nil value))
      (table.insert parts (.. name " is a " (type value) ": " (fennel.view value {:depth 2}))))
    (let [advice (require :fe.advice)
          path (or (advice.find value) (and (command.get name) name) name)
          advised (advice.of path)]
      (when (< 0 (length advised))
        (table.insert parts (.. "Advice: " (table.concat advised ", ")))))
    (when where (table.insert parts (.. "Defined in " where.path " line " where.line ".")))
    (if (= 0 (length parts))
        (editor.message (.. "Nothing known about " name))
        (editor.show "*Help*" (.. (table.concat parts "\n\n") "\n")))))

(defcommand describe-symbol [b]
  "Show what is known about a symbol: command, variable or function, its documentation and where it is defined."
  (let [name (fennel-mode.symbol-at b)]
    (minibuffer.read "Describe symbol: " xref.describe nil
                     {:default (when (not= name "") name) :history :symbol})))

(defkeys editor.global
  "M-." :xref-find-definitions "M-," :xref-go-back "C-h o" :describe-symbol)

xref
