(import-macros {: defmodule} :fe.macros)
(defmodule object :fe.object {:methods {} :classes {} :generics (setmetatable {} {:__mode "k"})})
(local unpack (or table.unpack _G.unpack))

(fn object.class [id parent slots]
  (let [fields {}]
    (when parent (assert parent.class-id "expected a superclass"))
    (each [_ field (ipairs slots)] (tset fields field true))
    {:class-id id : parent : fields}))

(fn lineage [class f]
  (var c class)
  (var depth 0)
  (local seen {})
  (while c
    (let [id c.class-id]
      (assert (not (. seen id)) (.. "cyclic superclass: " id))
      (tset seen id true)
      (set c (or (. object.classes id) c))
      (f c depth)
      (set c c.parent)
      (set depth (+ 1 depth)))))

(fn object.install [class]
  (let [id class.class-id]
    (tset object.classes id class)
    (let [(ok err) (pcall lineage class (fn []))]
      (when (not ok) (tset object.classes id nil) (error err 0)))
    (fn [] (tset object.classes id nil))))

(fn object.make [class ?fields]
  "Make an instance from a table of declared slot values."
  (assert (and class class.class-id) "expected a class")
  (let [slots {}
        instance {}]
    (lineage class (fn [c] (each [slot (pairs c.fields)] (tset slots slot true))))
    (each [k v (pairs (or ?fields {}))]
      (assert (. slots k) (.. "unknown slot: " k))
      (tset instance k v))
    (setmetatable instance {:class class})))

(fn object.class-of [x]
  (let [mt (and (= :table (type x)) (getmetatable x))
        c (and (= :table (type mt)) mt.class)]
    (when (and (= :table (type c)) c.class-id)
      (or (. object.classes c.class-id) c))))

(fn distances [value]
  (let [out {}]
    (lineage (object.class-of value) (fn [c depth] (tset out c.class-id depth)))
    out))

(fn object.is-a? [value class] (not= nil (. (distances value) class.class-id)))

(fn more-specific [a b]
  (var result nil)
  (each [i d (ipairs a.ranks)]
    (when (and (= nil result) (not= d (. b.ranks i)))
      (set result (< d (. b.ranks i)))))
  (or result false))

(fn dispatch [g ...]
  (assert (= g.arity (select "#" ...)) (.. "wrong number of arguments for " g.id))
  (let [args [...]
        ranks (fcollect [i 1 g.arity] (distances (. args i)))
        candidates []]
    (let [entries (or (. object.methods g.id) {})
          staged (?. object.pending g.id)]
      (fn consider [entry]
        (let [score (icollect [i class (ipairs entry.classes)] (. ranks i class.class-id))]
          (when (= (length score) g.arity)
            (table.insert candidates {:f entry.f :ranks score}))))
      (each [key entry (pairs entries)]
        (when (not (?. staged key)) (consider entry)))
      (when staged (each [_ entry (pairs staged)] (consider entry))))
    (table.sort candidates more-specific)
    (fn invoke [i]
      (let [entry (assert (. candidates i) (.. "no applicable method for " g.id))]
        (entry.f (fn [] (invoke (+ i 1))) (unpack args 1 g.arity))))
    (invoke 1)))

(fn object.generic [id arity]
  (let [g {: id : arity}
        f (fn [...] (dispatch g ...))]
    (tset object.generics f g)
    f))

(fn signature [spec]
  (let [g (assert (. object.generics spec.generic) "expected a generic function")
        keys (icollect [_ class (ipairs spec.classes)] class.class-id)]
    (assert (= g.arity (length keys)) (.. "wrong number of specializers for " g.id))
    (values g (table.concat keys " "))))

;; Later forms in the same evaluation may call a newly defined method.
;; Only publish it to the global dispatch table when registration succeeds.
(fn object.stage [spec f]
  (let [(g key) (signature spec)
        entries (or (. object.pending g.id) {})]
    (tset object.pending g.id entries)
    (tset entries key {: f :classes spec.classes})))

(fn object.method [spec f]
  (let [(g key) (signature spec)
        entries (or (. object.methods g.id) {})]
    (assert (not (. entries key)) (.. "method already defined for " key))
    (tset object.methods g.id entries)
    (tset entries key {: f :classes spec.classes})
    (fn []
      (tset entries key nil)
      (when (not (next entries)) (tset object.methods g.id nil)))))

object
