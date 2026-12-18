(import-macros {: defmodule : defcommand : defcustom : define-major-mode : defkeys} :fe.macros)
(local fennel (require :fennel))
(local load (require :fe.load))
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local fs (require :fe.fs))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(local condition (require :fe.condition))
(defmodule debugger :fe.debugger {:lib nil})

(defcustom debugger.on-error true
  "Open *Backtrace* when a command or an evaluation fails with a bug, as opposed to an error meant for you, like \"Buffer is read-only\"."
  :type :boolean)

(fn lib [] (or debugger.lib (rawget _G :debug)))

(fn host-frames [level]
  (let [d (lib)
        out []]
    (var l (+ level 1))
    (var info (d.getinfo l "nSlf"))
    (while (and info (< (length out) 40))
      (let [locals []
            upvalues []]
        (var i 1)
        (var (name value) (d.getlocal l i))
        (while name
          (when (not (name:match "^%(")) (table.insert locals [name value]))
          (set i (+ i 1))
          (set (name value) (d.getlocal l i)))
        (when info.func
          (var j 1)
          (var (uname uvalue) (d.getupvalue info.func j))
          (while uname
            (table.insert upvalues [uname uvalue])
            (set j (+ j 1))
            (set (uname uvalue) (d.getupvalue info.func j))))
        (when (not= info.what "tail")
          (table.insert out {:name info.name :source info.short_src :line info.currentline
                             :what info.what : locals : upvalues})))
      (set l (+ l 1))
      (set info (d.getinfo l "nSlf")))
    out))

(fn text-frames [level]
  (let [stack (if _G.debugstack (_G.debugstack (+ level 1) 40 0) "")]
    (icollect [line (stack:gmatch "[^\n]+")]
      (let [(source n rest) (line:match "^(.-):(%d+): in (.*)$")]
        (if source
            {: source :line (tonumber n) :name (or (rest:match "function [`'<]([^'>]+)") rest) :text line}
            {:text line})))))

(fn debugger.capture [err ?level]
  (let [level (or ?level 2)
        frames (if (lib) (host-frames (+ level 1)) (text-frames (+ level 1)))]
    (when (and _G.debuglocals (not (lib)))
      (each [k f (ipairs frames)]
        (let [(ok text) (pcall _G.debuglocals (+ level k))]
          (when ok (set f.locals-text text)))))
    {:message (tostring err) :error err : frames :failure true}))

(fn debugger.bug? [rec]
  (let [m rec.message]
    (or (not= :string (type rec.error))
        (and (m:match "^[^%s:]+:%d+: ") (not (m:find "Parse error")) (not (m:find "Compile error"))))))

(define-major-mode backtrace
  {:parent :special
   :doc "A failure's stack, newest frame first. RET or v shows a frame's locals, s goes to its source, e evaluates with its locals, r runs the failed command again, c continues from a breakpoint, q leaves."})

(fn view [v]
  (let [(ok s) (pcall fennel.view v {:depth 2 :one-line? true})]
    (pick-values 1 (: (if ok s (tostring v)) :gsub "\n" " "))))

(fn render [b]
  (let [rec b.backtrace
        lines [(.. "Debugger entered" (if rec.breakpoint " at a breakpoint" "") ": " rec.message) ""]
        at []
        restarts (or rec.restarts (?. rec.error :restarts) [])]
    (when (< 0 (length restarts))
      (table.insert lines (if rec.live "Restarts (press the number):" "Restarts it offered (gone now, the stack has unwound):"))
      (each [k r (ipairs restarts)]
        (table.insert lines (string.format "  %d %s%s" k r.name (if r.doc (.. "  " r.doc) ""))))
      (table.insert lines ""))
    (each [k f (ipairs rec.frames)]
      (table.insert lines (if f.source
                              (string.format "  %2d %-34s %s" k (.. f.source ":" (or f.line "?")) (or f.name ""))
                              (.. "  " (or f.text ""))))
      (tset at (length lines) k)
      (when (. b.open k)
        (each [_ [name value] (ipairs (or f.locals []))]
          (table.insert lines (.. "        " name " = " (view value)))
          (tset at (length lines) k))
        (when f.locals-text
          (each [l (f.locals-text:gmatch "[^\n]+")]
            (table.insert lines (.. "        " l))
            (tset at (length lines) k)))
        (when (and (= 0 (length (or f.locals []))) (not f.locals-text))
          (table.insert lines "        (no locals: this client has no debug library)")
          (tset at (length lines) k))))
    (let [point b.point]
      (set b.read-only false)
      (buffer.reset b (table.concat lines "\n"))
      (set b.read-only true)
      (set b.modified false)
      (set b.frame-at at)
      (buffer.goto b point))))

(fn debugger.show [rec]
  (let [b (editor.create "*Backtrace*")]
    (set b.backtrace rec)
    (set b.open {})
    (set b.point 0)
    (mode.set-major b :backtrace)
    (render b)
    (buffer.goto b (or (buffer.line-offset b 3) 0))
    (editor.switch b)
    b))

(fn frame-at [b]
  (let [k (. (or b.frame-at {}) (buffer.line-of b b.point))]
    (values (and k (. b.backtrace.frames k)) k)))

(defcommand backtrace-toggle-locals [b]
  "Show or hide the locals of the frame on this line."
  (let [(f k) (frame-at b)]
    (when f
      (tset b.open k (not (. b.open k)))
      (render b))))

(defcommand backtrace-goto-source [b]
  "Go to the source line of the frame on this line."
  (let [f (frame-at b)
        path (and f f.source (f.source:match "(/[^:]*%.fnl)"))]
    (if (and path (fs.exists? path))
        (let [s (editor.visit path)]
          (editor.switch s)
          (buffer.goto s (or (buffer.line-offset s (math.max 1 (or f.line 1))) 0)))
        (editor.message "This frame's source is not in the fs"))))

(defcommand backtrace-eval [b]
  "Evaluate an expression with the frame's locals and upvalues; they are a copy taken when it failed."
  (let [f (frame-at b)]
    (when f
      (let [ns (require :fe.ns)
            space (and f.source (ns.get (. ns.paths f.source)))
            env (setmetatable {} {:__index (or (?. space :env) load.env)})]
        (each [_ [n v] (ipairs (or f.upvalues []))] (tset env n v))
        (each [_ [n v] (ipairs (or f.locals []))] (tset env n v))
        (minibuffer.read "Eval in frame: "
                         (fn [code]
                           (let [(ok v) (pcall fennel.eval code {:env env})]
                             (editor.message (if ok (fennel.view v) (.. "|cffff6060" (tostring v) "|r")))))
                         nil {:history :eval})))))

(defcommand backtrace-retry [b]
  "Leave the backtrace and run the failed command again."
  (let [rec b.backtrace]
    (editor.quit-window)
    (if rec.command
        (editor.run rec.command)
        (editor.message "There is no command to run again"))))

(defcommand backtrace-continue [b]
  "Continue from a breakpoint. After an error there is nothing to continue: the stack is gone."
  (if (and b.backtrace.breakpoint editor.recursive)
      (do (set editor.recursive.done true)
          (editor.quit-window))
      (editor.message "Nothing to continue: this was an error, and its stack has unwound")))

(defcommand backtrace-invoke-restart [b]
  "Invoke the restart with the number of the key pressed. Only while the stack is alive (the terminal version)."
  (let [rec b.backtrace
        k (tonumber (editor.last-chord:match "(%d)$"))
        r (and rec.live k (. rec.restarts k))]
    (if (not r)
        (editor.message (if rec.live "No restart with that number" "These restarts are gone: the stack has unwound"))
        (do (set rec.chosen r)
            (when editor.recursive (set editor.recursive.done true))
            (editor.quit-window)))))

(defcommand toggle-debug-on-error [b]
  "Turn opening *Backtrace* on failures on or off; the choice is kept."
  ((. (require :fe.custom) :set) "debugger.on-error" (not debugger.on-error))
  (editor.message (.. "Debug on error " (if debugger.on-error "on" "off"))))

(fn debugger.breakpoint []
  (let [rec (debugger.capture "breakpoint" 3)]
    (set rec.breakpoint true)
    (debugger.show rec)
    (when editor.recursive-edit
      (editor.recursive-edit))))

(fn debugger.enter-live [c]
  (when (and debugger.on-error editor.recursive-edit)
    (let [rec (debugger.capture c 3)]
      (set rec.live true)
      (set rec.restarts (or c.restarts []))
      (debugger.show rec)
      (editor.recursive-edit)
      (when rec.chosen
        (condition.invoke-restart rec.chosen.name)))))

(set condition.debugger (fn [c] (debugger.enter-live c)))
(set editor.handler (fn [err] (debugger.capture err 3)))
(set editor.on-error (fn [rec]
                       (when (and debugger.on-error (= :table (type rec)) rec.failure (debugger.bug? rec))
                         (debugger.show rec))))

(set load.env.debug (setmetatable {} {:__call (fn [] (debugger.breakpoint))
                                      :__index (fn [_ k] (?. (lib) k))}))

(defkeys (. mode.majors :backtrace :keymap)
  "RET" :backtrace-toggle-locals "v" :backtrace-toggle-locals "s" :backtrace-goto-source
  "e" :backtrace-eval "r" :backtrace-retry "c" :backtrace-continue
  "n" :next-line "p" :previous-line)

(for [d 1 9]
  (defkeys (. mode.majors :backtrace :keymap) (tostring d) :backtrace-invoke-restart))

debugger
