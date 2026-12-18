(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local fennel (require :fennel))
(local load (require :fe.load))
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(defmodule inspector :fe.inspector)

(define-major-mode inspector
  {:parent :special
   :doc "Looking inside a value. RET goes into the value on this line, l goes back, g refreshes, q leaves."})

(fn short [v]
  (let [(ok s) (pcall fennel.view v {:depth 2 :one-line? true})
        s (pick-values 1 (: (if ok s (tostring v)) :gsub "\n" " "))]
    (if (< 70 (length s)) (.. (s:sub 1 67) "...") s)))

(fn key-order [a b]
  (let [ta (type a) tb (type b)]
    (if (not= ta tb) (< ta tb)
        (or (= ta :number) (= ta :string)) (< a b)
        (< (tostring a) (tostring b)))))

(fn widget? [v]
  (and (= :table (type v)) (= :userdata (type (rawget v 0)))
       (let [(ok kind) (pcall (fn [] (v:GetObjectType)))] (and ok kind))))

(fn function-lines [f lines]
  (let [fm (require :fe.fennel-mode)
        (args doc) (fm.describe f)
        d (rawget _G :debug)
        info (and d (d.getinfo f "S"))
        advice ((. (require :fe.advice) :find) f)]
    (table.insert lines (.. "  arguments: " (or args "unknown")))
    (when doc (table.insert lines (.. "  doc: " (or (doc:match "^[^\n]*") doc))))
    (when (and info info.short_src)
      (table.insert lines (.. "  defined: " info.short_src ":" (tostring info.linedefined))))
    (when advice
      (table.insert lines (.. "  advised: " advice " ("
                              (table.concat ((. (require :fe.advice) :of) advice) ", ") ")")))))

(fn render [b]
  (let [v b.inspect-value
        lines [(.. (type v) ": " (short v)) ""]
        cells {}]
    (fn add [text value]
      (table.insert lines text)
      (tset cells (length lines) [value]))
    (case (type v)
      :table (let [kind (widget? v)]
               (when kind
                 (let [call (fn [m] (let [(ok r) (pcall (fn [] ((. v m) v)))] (when ok r)))]
                   (table.insert lines (string.format "  a %s named %s, %s, %sx%s" kind (tostring (call :GetName))
                                                      (if (call :IsShown) "shown" "hidden")
                                                      (tostring (call :GetWidth)) (tostring (call :GetHeight))))
                   (table.insert lines "")))
               (let [keys (icollect [k (pairs v)] k)]
                 (table.sort keys key-order)
                 (each [_ k (ipairs keys)]
                   (add (.. "  " (if (= :string (type k)) k (.. "[" (short k) "]")) " = " (short (. v k))) (. v k))))
               (let [mt (getmetatable v)]
                 (when mt
                   (table.insert lines "")
                   (add (.. "  <metatable> = " (short mt)) mt)
                   (when (and kind (= :table (type mt.__index)))
                     (let [methods (doto (icollect [k (pairs mt.__index)] (tostring k)) table.sort)]
                       (table.insert lines (.. "  methods: " (table.concat methods " "))))))))
      :function (function-lines v lines)
      :string (each [l (string.gmatch (.. v "\n") "([^\n]*)\n")] (table.insert lines (.. "  " l)))
      _ nil)
    (set b.read-only false)
    (buffer.reset b (table.concat lines "\n"))
    (set b.read-only true)
    (set b.modified false)
    (set b.inspect-lines cells)))

(fn inspector.open [value ?descend]
  (let [b (editor.create "*Inspector*")]
    (if ?descend
        (table.insert b.inspect-stack b.inspect-value)
        (set b.inspect-stack []))
    (set b.inspect-value value)
    (set b.point 0)
    (mode.set-major b :inspector)
    (render b)
    (buffer.goto b (or (buffer.line-offset b 3) 0))
    (editor.switch b)
    b))

(defcommand inspector-inspect [b]
  "Go into the value on this line."
  (let [cell (. (or b.inspect-lines {}) (buffer.line-of b b.point))]
    (when cell
      (inspector.open (. cell 1) true))))

(defcommand inspector-pop [b]
  "Go back to the value before this one."
  (let [last (table.remove (or b.inspect-stack []))]
    (if (not= nil last)
        (do (set b.inspect-value last) (render b) (buffer.goto b (or (buffer.line-offset b 3) 0)))
        (editor.message "Nothing to go back to"))))

(defcommand inspector-refresh [b]
  "Show the value again, as it is now."
  (render b))

(defcommand inspect [b]
  "Read an expression, evaluate it, and look inside its value."
  (minibuffer.read "Inspect: "
                   (fn [code]
                     (let [(ok v) (pcall fennel.eval code (load.options "inspect"))]
                       (if ok (inspector.open v) (editor.message (.. "|cffff6060" (tostring v) "|r")))))
                   nil {:history :eval}))

(defcommand inspect-last-sexp [b]
  "Evaluate the expression before point and look inside its value."
  (let [fm (require :fe.fennel-mode)
        (ok v) (pcall fennel.eval (fm.sexp-before b) (load.options (or b.file b.name)))]
    (if ok (inspector.open v) (editor.message (.. "|cffff6060" (tostring v) "|r")))))

(defcommand backtrace-inspect-frame [b]
  "Look inside the locals and upvalues of the frame on this line."
  (let [k (. (or b.frame-at {}) (buffer.line-of b b.point))
        f (and k (. b.backtrace.frames k))]
    (when f
      (let [t {}]
        (each [_ [n v] (ipairs (or f.upvalues []))] (tset t n v))
        (each [_ [n v] (ipairs (or f.locals []))] (tset t n v))
        (inspector.open t)))))

(defkeys (. mode.majors :inspector :keymap)
  "RET" :inspector-inspect "l" :inspector-pop "g" :inspector-refresh
  "n" :next-line "p" :previous-line)

(defkeys (. mode.majors :fennel :keymap)
  "C-c C-i" :inspect-last-sexp)

(defkeys (. mode.majors :backtrace :keymap)
  "i" :backtrace-inspect-frame)

inspector
