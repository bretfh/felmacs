(import-macros {: defmodule} :fe.macros)
(local keymap (require :fe.keymap))
(local command (require :fe.command))
(defmodule mode :fe.mode {:majors {} :minors {} :auto-modes []})

(fn mode.define-major [name spec where]
  (let [spec (or spec {})
        parent (and spec.parent (. mode.majors spec.parent))
        old (. mode.majors name)
        m (collect [k v (pairs spec) &into {: name :file (?. where :file) :line (?. where :line)
                                            :hooks (if old old.hooks [])
                                            :keymap (if old old.keymap (keymap.new))}]
            (when (and (not= k :hooks) (not= k :keymap)) (values k v)))]
    (set m.keymap.parent (and parent parent.keymap))
    (tset mode.majors name m)
    m))

(fn mode.define-minor [name spec where]
  (let [spec (or spec {})
        old (. mode.minors name)
        m {: name :keymap (if old old.keymap (keymap.new)) :on spec.on :off spec.off :doc spec.doc
           :file (?. where :file) :line (?. where :line)}]
    (tset mode.minors name m)
    (command.define (.. name "-mode") (fn [b] (mode.minor b name))
                    (.. "Toggle " name " mode in this buffer. " (or spec.doc "")) where)
    m))

(fn mode.add-hook [name f ?key]
  (let [hooks (. mode.majors name :hooks)
        key (or ?key f)]
    (var found false)
    (each [_ h (ipairs hooks)]
      (when (= h.key key) (set h.f f) (set found true)))
    (when (not found) (table.insert hooks {: key : f}))))

(fn mode.chain [name]
  (let [m (. mode.majors name)]
    (if (not m) []
        (let [up (if m.parent (mode.chain m.parent) [])]
          (table.insert up m)
          up))))

(fn mode.inherited [name field]
  (accumulate [found nil _ m (ipairs (mode.chain name))]
    (or (. m field) found)))

(fn mode.set-major [b name]
  (assert (. mode.majors name) (.. "no major mode " (tostring name)))
  (set b.mode name)
  (set b.locals {})
  (each [_ m (ipairs (mode.chain name))]
    (when m.setup (m.setup b)))
  (each [_ m (ipairs (mode.chain name))]
    (each [_ h (ipairs m.hooks)]
      (h.f b))))

(fn mode.minor [b name ?on]
  (let [m (assert (. mode.minors name) (.. "no minor mode " (tostring name)))
        on (if (= nil ?on) (not (. b.minor name)) ?on)]
    (tset b.minor name (when on true))
    (if (and on m.on) (m.on b)
        (and (not on) m.off) (m.off b))
    on))

(fn mode.auto [pattern name]
  (set mode.auto-modes (icollect [_ entry (ipairs mode.auto-modes)]
                         (when (not= (. entry 1) pattern) entry)))
  (table.insert mode.auto-modes [pattern name]))

(fn mode.for-file [path]
  (var found :fundamental)
  (each [_ [pattern name] (ipairs mode.auto-modes)]
    (when (path:match pattern) (set found name)))
  found)

(fn mode.keymaps [b]
  (let [maps (icollect [name on (pairs b.minor)]
               (when on (. mode.minors name :keymap)))]
    (table.insert maps (. mode.majors b.mode :keymap))
    maps))

(mode.define-major :fundamental {:doc "The base mode: no special keys."})
(mode.define-major :special {:doc "Read-only buffers made by commands: q leaves."})
(mode.define-major :help {:parent :special :doc "Help text: q leaves."})
(mode.define-major :messages {:parent :special :doc "Every message shown in the echo area, oldest first."})
(mode.define-major :prog {:doc "The base for programming modes."})

mode
