(local (addon ns) ...)
(local fs (or ns.fs {}))

(fn fs.normalize [path]
  (let [parts (icollect [part (string.gmatch path "[^/]+")]
                (when (not= part ".") part))]
    (.. "/" (table.concat parts "/"))))

(fn files [] ns.db.files)

(fn paths []
  (let [all (collect [name (pairs ns.lisp)] (.. "/lisp/" name ".fnl") true)]
    (each [p (pairs (files))] (tset all p true))
    all))

(fn shipped [path]
  (let [name (path:match "^/lisp/([^/]+)%.fnl$")]
    (and name (. ns.lisp name))))

(fn fs.read [path]
  (let [file (. (files) (fs.normalize path))]
    (if file file.text (shipped (fs.normalize path)))))

(fn fs.exists? [path]
  (let [p (fs.normalize path)]
    (or (not= nil (. (files) p)) (not= nil (shipped p)))))

(fn fs.write [path text]
  (tset (files) (fs.normalize path) {:text text :modified (time)}))

(fn fs.delete [path]
  (tset (files) (fs.normalize path) nil))

(fn fs.list [dir]
  (let [prefix (let [d (fs.normalize dir)] (if (= d "/") d (.. d "/")))
        seen {}
        names []]
    (each [path (pairs (paths))]
      (when (= prefix (path:sub 1 (length prefix)))
        (let [rest (path:sub (+ 1 (length prefix)))
              name (or (rest:match "^([^/]+/)") rest)]
          (when (not (. seen name))
            (tset seen name true)
            (table.insert names name)))))
    (table.sort names)
    names))

(set ns.fs fs)
