(import-macros {: defmodule} :fe.macros)
(defmodule hook :fe.hook {:hooks {}})

(fn hook.add [name key f]
  (let [list (or (. hook.hooks name) [])]
    (tset hook.hooks name list)
    (var replaced false)
    (each [_ entry (ipairs list)]
      (when (= (. entry 1) key)
        (tset entry 2 f)
        (set replaced true)))
    (when (not replaced) (table.insert list [key f]))))

(fn hook.remove [name key]
  (tset hook.hooks name (icollect [_ entry (ipairs (or (. hook.hooks name) []))]
                          (when (not= (. entry 1) key) entry))))

(fn hook.run [name ...]
  (each [_ [_ f] (ipairs (or (. hook.hooks name) []))]
    (f ...)))

hook
