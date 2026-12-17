(local (addon ns) ...)
(local fennel ns.fennel)

(local modules (or ns.modules {}))
(local env (or ns.env (setmetatable {} {:__index _G})))

(fn module-path [name]
  (.. "/" (name:gsub "%." "/") ".fnl"))

(fn ns.options [path]
  {:env env :filename path :error-pinpoint ["|cffffff00" "|r|cffff6060"]})

(fn ns.run [path]
  (let [text (ns.fs.read path)]
    (assert text (.. "no file " path))
    (fennel.eval text (ns.options path) addon ns)))

(fn require [name]
  (let [loaded (. modules name)]
    (if (not= nil loaded)
        loaded
        (let [value (ns.run (module-path name))]
          (tset modules name (if (= nil value) true value))
          (. modules name)))))

(fn reload [name]
  (tset modules name nil)
  (require name))

(fn macro-searcher [name]
  (let [path (module-path name)]
    (when (ns.fs.exists? path)
      (values (fn []
                (fennel.eval (ns.fs.read path) {:env :_COMPILER :filename path}))
              path))))

(when ns.macro-searcher
  (each [i s (ipairs fennel.macro-searchers)]
    (when (= s ns.macro-searcher) (table.remove fennel.macro-searchers i))))
(set ns.macro-searcher macro-searcher)
(table.insert fennel.macro-searchers 1 macro-searcher)

(set env.require require)
(set env.reload reload)
(set env.fs ns.fs)
(set env.fennel fennel)
(set ns.env env)
(set ns.modules modules)
