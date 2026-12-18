(import-macros {: defmodule : defcommand} :fe.macros)
(local ns (require :fe.ns))
(local load (require :fe.load))
(local editor (require :fe.editor))
(local grid (require :fe.grid))
(local minibuffer (require :fe.minibuffer))
(local hook (require :fe.hook))
(local inspector (require :fe.inspector))
(local profile (require :fe.profile))
(local process (require :fe.process))
(local event (require :wow.event))
(local unit (require :wow.unit))
(local fennel (require :fennel))
(local advice (require :fe.advice))
(defmodule tools :fe.tools {:watches {} :traces {}})

(fn by-id [rows]
  (doto rows (table.sort (fn [a b] (< a.id b.id)))))

(defcommand list-processes [b]
  "Inspect processes. SPC pauses, r resumes, k stops."
  (grid.open "*Processes*"
    {:id :id
     :source (fn [] (by-id (icollect [_ p (pairs process.all)] p)))
     :columns [["Process" :id] ["State" (fn [p] (if p.paused :paused p.status))]
               ["Waiting for" (fn [p] (or p.wait p.error p.result))]]
     :help "   SPC pause   r resume   k stop" :interval 0.5
     :actions {:SPC (fn [p] (process.pause p.id))
               :r (fn [p] (process.resume p.id))
               :k (fn [p] (process.stop p.id))}}))

(fn definitions [kind]
  (let [rows []]
    (each [_ n (pairs ns.spaces)]
      (each [_ d (pairs n.defs)]
        (when (and d.stop (= kind d.kind)) (table.insert rows d))))
    (by-id rows)))

(defcommand list-timers [b]
  "Show repeating namespace timers. k cancels the timer."
  (grid.open "*Timers*"
    {:id :id :source (fn [] (definitions :timer))
     :columns [["Timer" :id] ["Seconds" :spec] ["File" :file] ["Line" :line]]
     :help "   k cancel" :actions {:k (fn [d] (d.stop) (set d.stop nil))}}))

(defcommand list-hooks [b]
  "Browse editor hooks and WoW event subscriptions."
  (grid.open "*Hooks*"
    {:source (fn []
               (let [rows []]
                 (each [name entries (pairs hook.hooks)]
                   (each [_ [key f] (ipairs entries)]
                     (table.insert rows {:kind :hook : name : key : f})))
                 (each [name entries (pairs event.listeners)]
                   (each [key f (pairs entries)]
                     (table.insert rows {:kind :event : name : key : f})))
                 rows))
     :columns [["Kind" :kind] ["Name" :name] ["Subscriber" :key]]}))

(defcommand namespace-dependencies [b]
  "List the aliases and dependencies of live namespaces."
  (grid.open "*Dependencies*"
    {:source (fn []
               (let [rows []]
                 (each [name n (pairs ns.spaces)]
                   (each [alias path (pairs n.aliases)]
                     (table.insert rows {: name : alias : path})))
                 rows))
     :columns [["Namespace" :name] ["Alias" :alias] ["Requires" :path]]}))

(defcommand unit-dashboard [b]
  "Live player, target, focus and party snapshots."
  (grid.open "*Units*"
    {:id :id :refresh [:PLAYER_TARGET_CHANGED :PLAYER_FOCUS_CHANGED :UNIT_HEALTH :GROUP_ROSTER_UPDATE]
     :source (fn []
               (icollect [_ id (ipairs [:player :target :focus :party1 :party2 :party3 :party4])]
                 (let [row (unit.snapshot id)]
                   (when row
                     (set row.id id)
                     (set row.percent (unit.health-percent id))
                     row))))
     :columns [["Unit" :id] ["Name" :name] ["Level" :level] ["Health" :health] ["Max" :max-health]
               ["%" (fn [r] (when r.percent (math.floor r.percent)))]]}))

(fn tools.watch [space code f]
  (let [id (.. space " " code)]
    (tset tools.watches id {: id : space : code : f})
    id))

(hook.add :namespace-unloaded :forget-watches
  (fn [space]
    (each [id w (pairs tools.watches)]
      (when (= space w.space) (tset tools.watches id nil)))))

(fn watch-rows []
  (by-id (icollect [_ w (pairs tools.watches)]
           (let [(ok value) (if (?. ns.spaces w.space :active) (pcall w.f) (values false "namespace disabled"))]
             (set w.value value)
             (set w.display (if ok (fennel.view value {:depth 2 :one-line? true}) (.. "Error: " (tostring value))))
             w))))

(defcommand list-watches [b]
  "Reevaluate watch expressions every half second. RET inspects, k removes, q stops refreshing."
  (grid.open "*Watches*"
    {:id :id :source watch-rows :interval 0.5
     :columns [["Namespace" :space] ["Expression" :code] ["Value" :display]]
     :help "   k remove" :actions {:k (fn [w] (tset tools.watches w.id nil))}
     :open (fn [w] (inspector.open w.value))}))

(defcommand watch-expression [b]
  "Watch a side-effect-free expression in this namespace."
  (minibuffer.read "Watch: "
    (fn [code]
      (let [f (ns.eval (.. "(fn [] " code "\n)") "*watch*" b)]
        (tools.watch (ns.context b) code f)
        (editor.run :list-watches)))
    nil {:history :eval}))

(fn describe-value [r] (inspector.open r.value))
(defcommand describe-api [b]
  "Browse the game globals and the loaded wow.* APIs. RET inspects a value."
  (grid.open "*API*"
    {:source (fn []
               (let [rows (icollect [k v (pairs _G)]
                             (when (and (= :string (type k)) (k:match "^%u"))
                               {:id k :kind (type v) :value v}))]
                 (each [name t (pairs load.modules)]
                   (when (and (name:match "^wow%.") (= :table (type t)))
                     (each [k v (pairs t)] (table.insert rows {:id (.. name "." k) :kind (type v) :value v}))))
                 (by-id rows)))
     :columns [["API" :id] ["Type" :kind]] :open describe-value}))

(defcommand inspect-frame [b]
  "Inspect the frame under the pointer, if exposed by the client."
  (let [frame (or (and _G.GetMouseFoci (. (_G.GetMouseFoci) 1))
                  (and _G.GetMouseFocus (_G.GetMouseFocus)))]
    (if frame (inspector.open frame) (editor.message "No frame under pointer"))))

(defcommand frame-tree [b]
  "Browse the UIParent frame hierarchy. RET inspects the selected frame."
  (let [root _G.UIParent]
    (fn frames []
      (let [rows []]
        (fn visit [f depth]
          (table.insert rows {:name (.. (string.rep "  " depth) (or (f:GetName) (f:GetObjectType) "?"))
                              :shown (f:IsShown) :value f})
          (when f.GetChildren
            (let [(ok children) (pcall (fn [] [(f:GetChildren)]))]
              (when ok (each [_ child (ipairs children)] (visit child (+ depth 1)))))))
        (visit root 0)
        rows))
    (grid.open "*Frames*" {:source frames :columns [["Frame" :name] ["Shown" :shown]] :open describe-value})))

(fn pack [...] (doto [...] (tset :n (select "#" ...))))
(local unpack (or table.unpack _G.unpack))
(fn tools.trace [path]
  (if (. tools.traces path)
      (do (advice.remove path :trace) (tset tools.traces path nil) (editor.message (.. "Untraced " path)))
      (do
        (advice.add path :around
          (fn [next ...]
            (let [args (pack ...)
                  results (pack (next ...))]
              (when (not tools.logging)
                (set tools.logging true)
                (pcall (fn [] (editor.log (.. path " " (fennel.view args {:depth 2}) " => "
                                              (fennel.view results {:depth 2})))))
                (set tools.logging false))
              (unpack results 1 results.n))) :trace)
        (tset tools.traces path true)
        (editor.message (.. "Tracing " path " in *Messages*")))))

(defcommand trace-function [b]
  "Toggle argument and return tracing for a fully qualified function or command."
  (minibuffer.read "Trace function: " tools.trace
    (fn []
      (let [rows []]
        (each [name t (pairs load.modules)]
          (when (= :table (type t))
            (each [k v (pairs t)]
              (when (and (= :string (type k)) (= :function (type v)))
                (table.insert rows (.. name "." k))))))
        rows))))

(fn tools.profile [name]
  (let [spec {:id :id :interval 1
              :source (fn [] (by-id (icollect [_ row (pairs profile.stats)] row)))
              :columns [["Callback" :id] ["Kind" :kind] ["Calls" :count]
                        ["Total ms" (fn [r] (string.format "%.3f" r.total))]
                        ["Peak ms" (fn [r] (string.format "%.3f" r.peak))]]
              :close (fn [] (set profile.owner nil))}]
    (grid.close (or (editor.get "*Profile*") {}))
    (set profile.stats {})
    (set profile.owner name)
    (grid.open "*Profile*" spec)))

(defcommand profile-package [b]
  "Time managed callbacks for one package until q closes the profile."
  (minibuffer.read "Profile package: " tools.profile (. (require :fe.package) :names) {:require true}))

(fn tools.callers [name]
  (let [fs (require :fe.fs)
        pattern (.. "%(%s*" (pick-values 1 (name:gsub "%p" "%%%0")) "[%s%)]")]
    (fn search []
      (let [rows []]
        (each [_ path (ipairs (fs.paths))]
          (when (path:match "%.fnl$")
            (var line 0)
            (each [text (: (.. (fs.read path) "\n") :gmatch "([^\n]*)\n")]
              (set line (+ 1 line))
              (when (and (not (text:match "^%s*;")) (text:find pattern))
                (table.insert rows {: path : line :text (text:match "^%s*(.*)")})))))
        rows))
    (grid.open "*Call sites*" {:source search :columns [["File" :path] ["Line" :line] ["Call" :text]]
                                :open (. (require :fe.xref) :visit)})))

(defcommand who-calls [b]
  "Find textual call sites for a symbol in saved sources. RET visits the line."
  (minibuffer.read "Find calls to: " tools.callers nil
                   {:default ((. (require :fe.fennel-mode) :symbol-at) b)}))

tools
