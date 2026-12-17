(local (addon ns) ...)
(local keymap (or ns.keymap {}))

(fn keymap.new [?parent] {:keymap? true :bindings {} :parent ?parent})

(fn keymap.keymap? [x] (and (= :table (type x)) x.keymap?))

(fn keymap.keys [keys]
  (icollect [k (string.gmatch keys "%S+")] k))

(fn keymap.bind [map keys command]
  (let [ks (keymap.keys keys)]
    (var m map)
    (for [i 1 (- (length ks) 1)]
      (let [k (. ks i)
            next (. m.bindings k)]
        (if (keymap.keymap? next)
            (set m next)
            (let [sub (keymap.new)]
              (tset m.bindings k sub)
              (set m sub)))))
    (tset m.bindings (. ks (length ks)) command)
    map))

(fn keymap.lookup [map chord]
  (var m map)
  (var found nil)
  (while (and m (= nil found))
    (set found (. m.bindings chord))
    (set m m.parent))
  found)

(set ns.keymap keymap)
