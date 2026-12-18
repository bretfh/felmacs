(local (_ given) ...)
(local addon (or given (require :fe.addon)))
(local fennel addon.fennel)

(local load (or (. addon.tables :fe.load) {}))
(tset addon.tables :fe.load load)
(set load.modules (or load.modules {:fennel fennel :fe.addon addon}))
(set load.path ["/lisp/?.fnl" "/pkg/?.fnl" "/pkg/?/init.fnl" "/?.fnl"])
(set addon.env (or addon.env (setmetatable {} {:__index _G})))
(set load.env addon.env)

(fn load.read [path]
  (let [mine (. addon.db.files path)]
    (if mine mine.text (or (and addon.read-source (addon.read-source path)) (. addon.shipped path)))))

(fn load.mine? [path]
  (not= nil (. addon.db.files path)))

(fn load.find [name]
  (let [file (pick-values 1 (name:gsub "%." "/"))]
    (accumulate [found nil _ pattern (ipairs load.path)]
      (or found
          (let [path (pick-values 1 (pattern:gsub "%?" file))]
            (when (load.read path) path))))))

(fn load.name-of [path]
  (accumulate [found nil _ pattern (ipairs load.path)]
    (or found
        (let [pat (.. "^" (pick-values 1 (: (pattern:gsub "%.fnl$" "") :gsub "%?" "(.+)")) "%.fnl$")
              file (path:match pat)]
          (when file (pick-values 1 (file:gsub "/" ".")))))))

(fn load.options [path]
  {:env load.env :filename path :useMetadata true :correlate true :error-pinpoint ["|cffffff00" "|r|cffff6060"]})

(fn load.run [path ...]
  (let [text (load.read path)]
    (assert text (.. "no file " path))
    (if (and (not= path "/lisp/fe/dialect.fnl")
             ((. (load.require :fe.dialect) :header?) text))
        ((. (load.require :fe.ns) :run) path text ...)
        (fennel.eval text (load.options path) ...))))

(fn load.module [name defaults]
  (let [t (or (. addon.tables name) defaults)]
    (each [k v (pairs defaults)]
      (when (= nil (. t k)) (tset t k v)))
    (tset addon.tables name t)
    t))

(fn load.compiled [name path]
  (let [c (. addon.compiled name)
        f (if (= :string (type c))
              (assert (loadstring c (.. "@" path)))
              c)]
    (setfenv f load.env)
    f))

(fn shipped [name path]
  ((load.compiled name path) name))

(fn evaluate [name path]
  (if (not (load.mine? path))
      (if (. addon.compiled name) (shipped name path) (load.run path name))
      (let [(ok value) (pcall load.run path name)]
        (if ok value
            (. addon.compiled name)
            (do (print (.. "|cffff6060" path ": " (tostring value) "|r"))
                (print (.. "|cffff6060" path ": yours failed, running the shipped one|r"))
                (shipped name path))
            (error value 0)))))

(fn load.require [name]
  (let [loaded (. load.modules name)]
    (if (not= nil loaded)
        loaded
        (let [path (assert (load.find name) (.. "no module " name))
              value (evaluate name path)]
          (tset load.modules name (if (= nil value) true value))
          (. load.modules name)))))

(fn load.reload [name]
  (let [before (. load.modules name)]
    (tset load.modules name nil)
    (tset fennel.macro-loaded name nil)
    (let [(ok value) (pcall load.require name)]
      (when (not ok)
        (tset load.modules name before)
        (error value 0))
      (let [(ok hook) (pcall load.require :fe.hook)]
        (when ok (hook.run :module-loaded name)))
      value)))

(fn load.macro-searcher [name]
  (let [path (load.find name)]
    (when path
      (values (fn [] (fennel.eval (load.read path) {:env :_COMPILER :filename path}))
              path))))

(when (not load.searching)
  (set load.searching true)
  (table.insert fennel.macro-searchers 1 (fn [name] (load.macro-searcher name))))

(set load.env.require (fn [name] (load.require name)))
(set load.env.reload (fn [name] (load.reload name)))
(tset load.modules :fe.load load)
load
