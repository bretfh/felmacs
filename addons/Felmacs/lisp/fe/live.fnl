(import-macros {: defmodule} :fe.macros)
(local object (require :fe.object))
(local keymap (require :fe.keymap))
(local event (require :wow.event))
(local profile (require :fe.profile))
(local clock (require :wow.time))
(local hook (require :fe.hook))
(local command (require :fe.command))
(local custom (require :fe.custom))
(local editor (require :fe.editor))
(defmodule live :fe.live {:slashes {}})

(fn live.list [n]
  (doto (icollect [k d (pairs n.defs)] (when d.stop (.. d.kind " " k))) table.sort))

(fn slash [n d f]
  (local key (pick-values 1 (: (.. "FELMACS_" (or n.owner n.name) "_" d.spec) :gsub "[^%w_]" "_")))
  (let [entry (or (. live.slashes key) {})]
    (assert (not entry.f) (.. "slash already defined: " d.spec))
    (when (not (. live.slashes key))
      (tset live.slashes key entry)
      (tset _G (.. "SLASH_" key "1") d.spec)
      (tset SlashCmdList key
            (fn [msg]
              (if entry.f
                  (let [(ok err) (pcall entry.f msg)]
                    (when (not ok) (editor.log (tostring err))))
                  (print (.. d.spec " belongs to package " (or n.owner n.name) ", which is not active"))))))
    (set entry.f f)
    (fn [] (set entry.f nil))))

(fn bind [keys target]
  (let [chords (keymap.keys keys)
        last (assert (. chords (length chords)) "expected a key sequence")]
    (var map editor.global)
    (for [i 1 (- (length chords) 1)]
      (let [k (. chords i)
            sub (. map.bindings k)]
        (assert (or (not sub) (keymap.keymap? sub)) (.. "not a prefix: " k))
        (when (not sub) (tset map.bindings k (keymap.new)))
        (set map (. map.bindings k))))
    (assert (not (. map.bindings last)) (.. "key already bound: " keys))
    (tset map.bindings last target)
    (fn [] (when (= target (. map.bindings last)) (tset map.bindings last nil)))))

(fn refresh [n key]
  (each [k d (pairs n.defs)]
    (when (and (= d.kind :view) d.stop)
      (each [_ dep (ipairs d.spec)]
        (when (= dep key) ((. n.env k)))))))

(fn signal [n d]
  (let [stops []]
    (fn stop [] (each [_ f (ipairs stops)] (f)))
    (local compute (profile.wrap d d.compute))
    (fn update []
      (tset n.env d.key (compute))
      (refresh n d.key))
    (when (not n.active) (tset n.env d.key (d.compute)))
    (each [_ name (ipairs d.spec)]
      (let [(ok cancel) (pcall event.on name d.id update)]
        (if ok (table.insert stops cancel) (do (stop) (error cancel 0)))))
    stop))

(fn start [n d]
  (let [f (. n.env d.key)]
    (set d.stop
         (case d.kind
           :class (object.install f)
           :method (object.method d.spec f)
           :key (bind d.spec f)
           :event (event.on d.spec d.id (profile.wrap d f))
           :hook (do (hook.add d.spec d.id (profile.wrap d f)) (fn [] (hook.remove d.spec d.id)))
           :process ((. (require :fe.process) :start) d.id f)
           :timer (let [h (clock.every d.spec (profile.wrap d f))] (fn [] (h:Cancel)))
           :slash (slash n d (profile.wrap d f))
           :signal (signal n d)
           :view (let [ui (require :wow.ui)
                       draw (or d.draw f)]
                   (set d.draw draw)
                   (local render (profile.wrap d (fn [] (ui.render d.id (draw) n.owner))))
                   (render)
                   (tset n.env d.key render)
                   (fn [] (ui.hide d.id)))
           (where (or :command :table))
           (do (assert (not (command.get d.key)) (.. "command already defined: " d.key))
                        (command.define d.key (profile.wrap d f) d.doc d)
                        (let [entry (command.get d.key)]
                          (set entry.owner n.owner)
                          (fn []
                            (when (= entry (command.get d.key)) (tset command.commands d.key nil))
                            (when (= :table d.kind)
                              (let [b (editor.get (.. "*" d.key "*"))]
                                (when b ((. (require :fe.grid) :close) b)))))))
           :custom (do (tset custom.vars d.id {:table n.exports :key d.key :doc d.doc
                                             :file d.file :line d.line :type d.spec.type
                                             :default d.init :custom true})
                       (fn [] (tset custom.vars d.id nil)))
           _ nil))))

(fn stop [d]
  (when d.stop (d.stop) (set d.stop nil)))

(fn live.stop-all [n]
  (each [_ d (pairs n.defs)] (stop d)))

;; Roll back partially installed handlers if registration or rendering fails.
(fn live.update [n old defs ?restore]
  (let [removed [] started []]
    (each [k d (pairs old)]
      (when (and d.stop (not= d (. defs k)))
        (table.insert removed d)
        (stop d)))
    (fn install []
      ;; Start processes last, after all subscriptions and views are ready.
      (each [_ phase (ipairs [:normal :view :process])]
        (each [k d (pairs defs)]
          (when (and (= phase (case d.kind :view :view :process :process _ :normal))
                     (or (not n.active) (not= d (. old k))))
            (start n d)
            (table.insert started d))))
      (each [_ d (ipairs started)]
        (when (and (= :signal d.kind) (not= nil (. old d.key)))
          (refresh n d.key))))
    (let [(ok err) (pcall install)]
      (when (not ok)
        (each [_ d (ipairs started)] (stop d))
        (when ?restore (?restore))
        (each [_ d (ipairs removed)] (start n d))
        (error err 0)))))

live
