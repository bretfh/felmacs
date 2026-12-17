(local (addon ns) ...)
(local keymap ns.keymap)
(local mode (or ns.mode {:majors {} :minors {} :auto-modes []}))

(fn mode.define-major [name ?spec]
  (let [spec (or ?spec {})
        parent (and spec.parent (. mode.majors spec.parent))
        old (. mode.majors name)
        m {: name :parent spec.parent :setup spec.setup :doc spec.doc
           :hooks (if old old.hooks [])
           :keymap (if old old.keymap (keymap.new))}]
    (set m.keymap.parent (and parent parent.keymap))
    (tset mode.majors name m)
    m))

(fn mode.define-minor [name ?spec]
  (let [spec (or ?spec {})
        old (. mode.minors name)
        m {: name :keymap (if old old.keymap (keymap.new)) :on spec.on :off spec.off :doc spec.doc}]
    (tset mode.minors name m)
    m))

(fn mode.add-hook [name f]
  (table.insert (. mode.majors name :hooks) f))

(fn chain [name]
  (let [m (. mode.majors name)]
    (if (not m) []
        (let [up (if m.parent (chain m.parent) [])]
          (table.insert up m)
          up))))

(fn mode.set-major [b name]
  (assert (. mode.majors name) (.. "no major mode " (tostring name)))
  (set b.mode name)
  (set b.locals {})
  (each [_ m (ipairs (chain name))]
    (when m.setup (m.setup b)))
  (each [_ f (ipairs (. mode.majors name :hooks))]
    (f b)))

(fn mode.minor [b name ?on]
  (let [m (assert (. mode.minors name) (.. "no minor mode " (tostring name)))
        on (if (= nil ?on) (not (. b.minor name)) ?on)]
    (tset b.minor name (when on true))
    (if (and on m.on) (m.on b)
        (and (not on) m.off) (m.off b))
    on))

(fn mode.auto [pattern name]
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

(fn mode.chain [name] (chain name))

(mode.define-major :fundamental {:doc "The base mode: no special keys."})
(set ns.mode mode)
