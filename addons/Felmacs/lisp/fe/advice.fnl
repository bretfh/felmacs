(import-macros {: defmodule : defcommand} :fe.macros)
(local load (require :fe.load))
(local hook (require :fe.hook))
(local command (require :fe.command))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(defmodule advice :fe.advice {:entries {}})

(local unpack (or table.unpack _G.unpack))
(fn pack [...] (doto [...] (tset :n (select "#" ...))))

(fn split [path]
  (icollect [p (string.gmatch path "[^%.]+")] p))

(fn advice.resolve [path]
  (let [c (and (not (path:find "%.")) (command.get path))]
    (if c
        (values c :f nil)
        (let [parts (split path)
              n (length parts)]
          (var found nil)
          (for [i (- n 1) 1 -1]
            (when (not found)
              (let [prefix (table.concat parts "." 1 i)]
                (when (or (. load.modules prefix) (load.find prefix))
                  (var t (load.require prefix))
                  (for [k (+ i 1) (- n 1)] (set t (. t (. parts k))))
                  (set found [t prefix])))))
          (if found
              (values (. found 1) (. parts n) (. found 2))
              (do (var t load.env)
                  (for [k 1 (- n 1)] (set t (. t (. parts k))))
                  (values t (. parts n) nil)))))))

(fn wrap [how f next]
  (case how
    :before (fn [...] (f ...) (next ...))
    :after (fn [...] (let [r (pack (next ...))] (f ...) (unpack r 1 r.n)))
    :around (fn [...] (f next ...))
    :filter-args (fn [...] (next (f ...)))
    :filter-return (fn [...] (f (next ...)))
    _ (error (.. "unknown advice kind " (tostring how)) 2)))

(fn compose [entry]
  (var f entry.original)
  (each [_ a (ipairs entry.list)]
    (set f (wrap a.how a.f f)))
  (set entry.composed f))

(fn install [entry]
  (compose entry)
  (tset entry.table entry.field entry.wrapper))

(fn advice.add [path how f ?name]
  (let [entry (or (. advice.entries path)
                  (let [(tbl field module) (advice.resolve path)
                        original (assert (and tbl (. tbl field)) (.. "nothing to advise at " path))
                        e {: path :table tbl : field : module : original :list []}]
                    (set e.wrapper (fn [...] (e.composed ...)))
                    (tset advice.entries path e)
                    e))
        name (or ?name (tostring f))]
    (set entry.list (icollect [_ a (ipairs entry.list)] (when (not= a.name name) a)))
    (table.insert entry.list {: how : f : name})
    (install entry)
    name))

(fn advice.remove [path name]
  (let [entry (. advice.entries path)]
    (when entry
      (set entry.list (icollect [_ a (ipairs entry.list)] (when (not= a.name name) a)))
      (if (= 0 (length entry.list))
          (do (tset entry.table entry.field entry.original)
              (tset advice.entries path nil))
          (install entry)))))

(fn advice.of [path]
  (let [entry (. advice.entries path)]
    (if entry (icollect [_ a (ipairs entry.list)] (.. (tostring a.how) " " a.name)) [])))

(fn advice.find [f]
  (accumulate [found nil path e (pairs advice.entries)]
    (or found (when (or (= f e.wrapper) (= f e.original)) path))))

(hook.add :module-loaded :advice
          (fn [name]
            (each [_ entry (pairs advice.entries)]
              (let [c (and (not entry.module) (command.get entry.path))]
                (when (and c (not= c.f entry.wrapper))
                  (set entry.table c)
                  (set entry.original c.f)
                  (install entry)))
              (when (and (= entry.module name)
                         (not= (. entry.table entry.field) entry.wrapper))
                (set entry.table (load.require name))
                (set entry.original (. entry.table entry.field))
                (install entry)))))

(defcommand advice-remove [b]
  "Remove a piece of advice: read an advised function, then which advice."
  (minibuffer.read "Remove advice from: "
                   (fn [path]
                     (minibuffer.read (.. "Advice on " path ": ")
                                      (fn [name] (advice.remove path name) (editor.message (.. "Removed " name " from " path)))
                                      (fn [] (icollect [_ a (ipairs (. advice.entries path :list))] a.name))
                                      {:require true}))
                   (fn [] (doto (icollect [p (pairs advice.entries)] p) table.sort))
                   {:require true}))

(set load.env.advice-add advice.add)
(set load.env.advice-remove advice.remove)

advice
