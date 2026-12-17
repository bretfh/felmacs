(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local fennel (require :fennel))
(local load (require :fe.load))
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

(fn fennel-mode.lines [lines upto]
  (let [out []]
    (var str false)
    (for [i 1 (math.min upto (length lines))]
      (let [(painted still) (fennel-mode.line (. lines i) str)]
        (tset out i painted)
        (set str still)))
    out))

(define-major-mode fennel {:parent :prog :comment ";"
                           :font-lock (fn [lines upto] (fennel-mode.lines lines upto))
                           :doc "Editing Fennel: syntax colors, eval and module reload."})
(mode.auto "%.fnl$" :fennel)

(fn fennel-mode.eval [b code]
  (let [(ok value) (pcall fennel.eval code (load.options (or b.file b.name)))]
    (editor.message (if ok (fennel.view value) (.. "|cffff6060" (tostring value) "|r")))))

(fn fennel-mode.sexp-before [b]
  (let [before (b.text:sub 1 b.point)]
    (if (before:match "[%)%]}]%s*$")
        (do
          (var depth 0)
          (var pos b.point)
          (var start nil)
          (while (and (not start) (< 0 pos))
            (let [c (b.text:sub pos pos)]
              (if (c:match "[%)%]}]") (set depth (+ depth 1))
                  (c:match "[%(%[{]") (set depth (- depth 1)))
              (if (and (= depth 0) (c:match "[%(%[{]"))
                  (set start pos)
                  (set pos (- pos 1)))))
          (b.text:sub (or start 1) b.point))
        (or (before:match "[^%s%(%)%[%]{}]+$") ""))))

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
