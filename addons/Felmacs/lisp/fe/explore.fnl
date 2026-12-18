(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local ns (require :fe.ns))
(local editor (require :fe.editor))
(local buffer (require :fe.buffer))
(local minibuffer (require :fe.minibuffer))
(local mode (require :fe.mode))
(local fennel (require :fennel))
(local inspector (require :fe.inspector))
(local event (require :wow.event))
(local hook (require :fe.hook))
(defmodule explore :fe.explore {:entries [] :filter "" :limit 100})

(define-major-mode namespace-list
  {:parent :special :doc "Namespaces and active resources. RET describes a namespace."})

(defcommand list-namespaces [b]
  "Browse live namespaces. RET shows definitions and imported names."
  (let [names (ns.names)
        rows (icollect [_ name (ipairs names)]
               (let [n (ns.get name)]
                 (string.format "%-28s %s   %d definitions" name (if n.active "live" "off ")
                                (length (ns.dir name)))))
        menu (editor.show "*Namespaces*" (table.concat rows "\n") :namespace-list)]
    (set menu.spaces names)))

(fn explore.describe [name]
  (let [n (assert (ns.get name) "unknown namespace")
        rows [(.. name (if n.active " (live)" " (off)")) ""]]
    (each [alias path (pairs n.aliases)] (table.insert rows (.. alias " = " path)))
    (table.insert rows "")
    (each [_ k (ipairs (ns.dir name))]
      (let [d (. n.defs k)]
        (table.insert rows (string.format "%-10s %-24s %s:%d" d.kind k d.file d.line))
        (when d.doc (table.insert rows (.. "  " d.doc)))))
    (editor.show "*Help*" (table.concat rows "\n"))))

(defcommand describe-namespace [b]
  "Show a namespace's definitions and aliases."
  (let [name (?. b.spaces (buffer.line-of b b.point))]
    (if name (explore.describe name)
        (minibuffer.read "Namespace: " explore.describe ns.names {:require true :default (ns.context b)}))))

(defkeys (. mode.majors :namespace-list :keymap)
  "RET" :describe-namespace "g" :list-namespaces "n" :next-line "p" :previous-line)

(defcommand macroexpand [b]
  "Show the outer macro expansion of the expression before point."
  (let [form ((. (require :fe.fennel-mode) :sexp-before) b)
        text (ns.eval (.. "(macroexpand " form ")") (or b.file b.name) b)]
    (editor.show "*Macroexpansion*" text :special)))

(defcommand run-tests [b]
  "Run deftest forms in this buffer's namespace. A failed assertion signals a failure."
  (let [name (ns.context b)
        n (ns.space name)
        rows []]
    (each [_ key (ipairs (ns.dir name))]
      (when (= :test (. n.defs key :kind))
        (let [(ok error) (pcall (. n.env key))]
          (table.insert rows (if ok (.. "ok    " key) (.. "FAIL  " key "  " (tostring error)))))))
    (editor.show "*Tests*" (.. name "\n\n" (table.concat rows "\n")) :special)))

(defcommand describe-unit [b]
  "Inspect a snapshot of a WoW unit, defaulting to target."
  (minibuffer.read "Unit: " (fn [id] (inspector.open ((. (require :wow.unit) :snapshot) id)))
                   nil {:default :target}))

(define-major-mode event-trace
  {:parent :special :doc "WoW events, newest first. RET inspects, h lists handlers, f filters, p pauses, q stops."})

(set explore.frame (or explore.frame (CreateFrame :Frame)))

(fn explore.stop []
  (explore.frame:UnregisterAllEvents)
  (set explore.paused true))

(fn render []
  (let [b explore.buffer]
    (when b
      (set b.events (icollect [_ row (ipairs explore.entries)]
                      (when (row.name:find explore.filter 1 true) row)))
      (buffer.reset b
        (table.concat (icollect [_ row (ipairs b.events)] row.text) "\n"))
      (when (= b editor.current) (editor.changed)))))

(fn capture [_ name ...]
  (when (and (not explore.paused) (name:find explore.filter 1 true))
    (let [args (doto [...] (tset :n (select "#" ...)))
          row {: name : args :text (.. name "  " (fennel.view [...] {:depth 2 :one-line? true}))}]
      (table.insert explore.entries 1 row)
      (when (> (length explore.entries) explore.limit) (table.remove explore.entries))
      (when (not explore.queued)
        (set explore.queued true)
        (C_Timer.After 0.1 (fn [] (set explore.queued false) (render)))))))

(explore.frame:SetScript :OnEvent capture)

(fn resume []
  (explore.frame:RegisterAllEvents)
  (set explore.paused false))

(defcommand trace-events [b]
  "Record the last 100 matching WoW events until paused or closed."
  (set explore.buffer (editor.show "*WoW Events*" "" :event-trace))
  (resume)
  (render)
  (editor.message "RET inspect   h handlers   f filter   p pause   q stop"))

(defcommand trace-toggle [b]
  "Pause or resume the event trace."
  (if explore.paused (resume) (explore.stop))
  (editor.message (if explore.paused "Paused" "Recording events")))

(defcommand trace-filter [b]
  "Record names containing this text. Empty matches everything."
  (minibuffer.read "Event contains: "
                   (fn [s] (set explore.filter (s:upper)) (render)) nil {:initial explore.filter}))

(fn at-point [b] (?. b.events (buffer.line-of b b.point)))

(defcommand trace-inspect [b]
  "Inspect the event at point and its arguments."
  (let [row (at-point b)] (when row (inspector.open row))))

(defcommand describe-event [b]
  "Show the named handlers subscribed to this event."
  (fn show [name]
    (let [handlers (icollect [key (pairs (or (. event.listeners name) {}))] key)]
      (table.sort handlers)
      (editor.show "*Help*" (.. name "\n\n" (table.concat handlers "\n")))))
  (let [row (at-point b)]
    (if row (show row)
        (minibuffer.read "Event: " show (fn [] (icollect [key (pairs event.listeners)] key))))))

(defcommand trace-quit [b]
  "Stop event recording and leave the trace."
  (explore.stop)
  (editor.quit-window))

(hook.add :kill-buffer :stop-trace
          (fn [b] (when (= b explore.buffer) (explore.stop) (set explore.buffer nil))))
(defkeys (. mode.majors :event-trace :keymap)
  "RET" :trace-inspect "h" :describe-event "f" :trace-filter "p" :trace-toggle "q" :trace-quit
  "n" :next-line)

explore
