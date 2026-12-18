(import-macros {: defmodule} :fe.macros)
(defmodule command :fe.command {:commands {}})

(fn command.define [name f doc where]
  (tset command.commands name {: name : f : doc :file (?. where :file) :line (?. where :line)
                               :owner command.owner}))

(fn command.get [name] (. command.commands name))

(fn command.names []
  (doto (icollect [name (pairs command.commands)] name) table.sort))

command
