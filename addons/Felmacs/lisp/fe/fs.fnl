(import-macros {: defmodule} :fe.macros)
(local load (require :fe.load))
(local addon (require :fe.addon))
(defmodule fs :fe.fs)

(fn files [] addon.db.files)

(fn fs.normalize [path]
  (let [parts (icollect [part (string.gmatch path "[^/]+")]
                (when (not= part ".") part))]
    (.. "/" (table.concat parts "/"))))

(fn fs.read [path] (load.read (fs.normalize path)))

(fn fs.exists? [path] (not= nil (fs.read path)))

(fn fs.mine? [path] (load.mine? (fs.normalize path)))

(fn fs.shipped? [path] (not= nil (. addon.shipped (fs.normalize path))))

(fn fs.write [path text]
  (tset (files) (fs.normalize path) {:text text :modified (time)}))

(fn fs.delete [path]
  (tset (files) (fs.normalize path) nil))

(fn fs.paths []
  (let [all (collect [p (pairs addon.shipped)] p true)]
    (each [p (pairs (files))] (tset all p true))
    (doto (icollect [p (pairs all)] p) table.sort)))

(fn fs.list [dir]
  (let [prefix (let [d (fs.normalize dir)] (if (= d "/") d (.. d "/")))
        seen {}
        names []]
    (each [_ path (ipairs (fs.paths))]
      (when (= prefix (path:sub 1 (length prefix)))
        (let [rest (path:sub (+ 1 (length prefix)))
              name (or (rest:match "^([^/]+/)") rest)]
          (when (not (. seen name))
            (tset seen name true)
            (table.insert names name)))))
    names))

fs
