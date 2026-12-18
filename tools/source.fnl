;; Emulate the two bundled addon types straight from the checkout.
(fn [w fennel read]
  (fn list [root pattern]
    (let [p (io.popen (.. "find -H " root " -name '" pattern "' | sort"))
          paths (icollect [line (p:lines)] line)]
      (p:close)
      paths))
  (local paths {})
  (local packages {})
  (each [_ path (ipairs (list "packages" "package.fnl"))]
    (let [manifest (fennel.eval (read path))]
      (tset packages (.. "Felmacs-" manifest.name)
            {: manifest :dir (path:match "^(.+)/package.fnl$")})))
  (fn files [root prefix]
    (collect [_ path (ipairs (list root "*.fnl"))]
      (let [key (.. prefix (path:sub (+ 1 (length root))))]
        (tset paths key path)
        (values key (read path)))))
  (fn w.addons [] (doto (icollect [name (pairs packages)] name) table.sort))
  (fn w.load-addon [name]
    (if (= name :Felmacs)
        (let [shipped (files "addons/Felmacs/lisp" "/lisp")
              loader "/lisp/fe/load.fnl"
              ns {: fennel : shipped
                  :compiled {:fe.load (fennel.compileString (. shipped loader) {:filename loader})}}]
          (fennel.dofile "addons/Felmacs/boot.fnl" {} name ns)
          (w.fire :ADDON_LOADED name)
          (set ns.addon.read-source (fn [path] (when (. paths path) (read (. paths path)))))
          ns)
        (let [p (. packages name)]
          (_G.Felmacs.register p.manifest (files p.dir (.. "/pkg/" p.manifest.name)) {})))))
