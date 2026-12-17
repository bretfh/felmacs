(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local fennel (require :fennel))
(local load (require :fe.load))
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(defmodule fennel-mode :fe.fennel-mode
  {:colors {:text "d8dee9" :comment "7f8c98" :string "9ece6a" :keyword "bb9af7"
            :special "ff9e64" :number "e0af68" :delimiter "6b7089"}})

(local specials {})
(each [s (string.gmatch "fn lambda λ let local var set global if when unless do each for while case match case-try match-try collect icollect accumulate fcollect faccumulate macro macros import-macros require-macros tset values and or not quote hashfn partial -> ->> -?> -?>> doto require include with-open pick-values pick-args comment" "%S+")]
  (tset specials s true))

(fn escape [s] (pick-values 1 (s:gsub "|" "||")))

(fn paint [color text]
  (.. "|cff" (. fennel-mode.colors color) (escape text) "|r"))
(fn fennel-mode.line [line in-string]
  (let [out []]
    (var i 1)
    (var str in-string)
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
              (c:match "[%(%)%[%]{}]") (do (table.insert out (paint :delimiter c))
                                           (set i (+ i 1)))
              (c:match "%s") (let [ws (line:match "^%s+" i)]
                               (table.insert out ws)
                               (set i (+ i (length ws))))
              (let [word (line:match "^[^%s%(%)%[%]{}\";]+" i)
                    color (if (word:match "^:") :keyword
                              (word:match "^%-?%d") :number
                              (. specials word) :special
                              :text)]
                (table.insert out (paint color word))
                (set i (+ i (length word)))))))
      (values (table.concat out) str))))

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
        (tset out i painted)
        (set str still)))
    out))

(define-major-mode fennel {:parent :prog :comment ";"
                           :indent (fn [b line-start] (fennel-mode.indent b line-start))
                           :font-lock (fn [b from to] (fennel-mode.paint b from to))
                           :doc "Editing Fennel: syntax colors, eval and module reload."})
(mode.auto "%.fnl$" :fennel)

(fn fennel-mode.eval [b code]
  (let [(ok value) (pcall fennel.eval code (load.options (or b.file b.name)))]
    (editor.message (if ok (fennel.view value) (.. "|cffff6060" (tostring value) "|r")))))

(local sexp (require :fe.sexp))

(fn fennel-mode.sexp-before [b]
  (let [start (sexp.backward b b.point)]
    (if start (b.text:sub (+ start 1) b.point) "")))

(local body-forms {})
(each [s (string.gmatch "fn lambda λ let when unless do each for while case match case-try match-try collect icollect accumulate fcollect faccumulate macro macros with-open doto if-let when-let" "%S+")]
  (tset body-forms s true))

(fn body? [head]
  (or (. body-forms head) (head:match "^def") (head:match "^with%-") (head:match "^define%-")))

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
  (fennel-mode.eval b b.text))

(defcommand eval-last-sexp [b]
  "Evaluate the expression before point; show its value."
  (fennel-mode.eval b (fennel-mode.sexp-before b)))

(defcommand reload-module [b]
  "Save this file and reload it as a module, without reloading the UI."
  (let [name (and b.file (load.name-of b.file))]
    (if (not name)
        (editor.message "Buffer is not a module file")
        (do (editor.save b)
            (load.reload name)
            (editor.message (.. "Reloaded " name))))))

(defkeys (. mode.majors :fennel :keymap)
  "C-c C-c" :eval-buffer
  "C-c C-r" :reload-module)

(defkeys editor.global
  "C-x C-e" :eval-last-sexp)

fennel-mode
