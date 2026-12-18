(import-macros {: defmodule} :fe.macros)
(local addon (require :fe.addon))
(defmodule custom :fe.custom {:vars {}})

(set addon.db.custom (or addon.db.custom {}))

(fn custom.defvar [tbl key init doc meta]
  (when (= nil (. tbl key)) (tset tbl key (init)))
  (tset custom.vars meta.name {:table tbl :key key :doc doc :file meta.file :line meta.line}))

(fn custom.defcustom [tbl key init doc meta]
  (let [saved (. addon.db.custom meta.name)]
    (tset tbl key (if (not= nil saved) saved (init)))
    (tset custom.vars meta.name {:table tbl :key key :doc doc :file meta.file :line meta.line
                                 :custom true :type meta.type :default init})))

(fn custom.get [name]
  (let [v (. custom.vars name)]
    (when v (. v.table v.key))))

(fn custom.set [name value]
  (let [v (assert (. custom.vars name) (.. "no variable " name))]
    (tset v.table v.key value)
    (when v.custom (tset addon.db.custom name value))
    value))

(fn custom.names []
  (doto (icollect [name (pairs custom.vars)] name) table.sort))

custom
