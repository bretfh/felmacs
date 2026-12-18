(import-macros {: defmodule} :fe.macros)
(local load (require :fe.load))
(local fennel (require :fennel))
(local dialect (require :fe.dialect))
(local live (require :fe.live))
(local object (require :fe.object))
(local process (require :fe.process))
(local addon (require :fe.addon))
(local command (require :fe.command))
(defmodule ns :fe.ns {:spaces {} :paths {}})
(local unpack (or table.unpack _G.unpack))
(fn pack [...] (doto [...] (tset :n (select "#" ...))))
(fn copy [t] (collect [k v (pairs t)] k v))
(fn names [t] (doto (icollect [key (pairs t)] key) table.sort))

(fn ns.names [] (names ns.spaces))
(fn ns.get [name] (. ns.spaces name))
(fn ns.dir [name]
  (let [n (ns.get name)]
    (names (if n n.defs (load.require name)))))

(fn ns.define [n kind key init doc spec file line]
  (assert n.pending "definitions must be evaluated at top level")
  (let [previous (. n.defs key)
        id (.. n.name "." key)
        d {: kind : key : id : doc : spec : file : line :owner n.owner}
        keep (and previous (= kind previous.kind) (or (= kind :var) (= kind :once) (= kind :custom)))
        saved (when (= kind :custom) (. addon.db.custom id))
        val (if (not= nil saved) saved keep (. n.env key) (init))]
    (when (= kind :method) (object.stage spec val))
    (when (= kind :signal) (set d.compute val))
    (when (= kind :custom) (set d.init init))
    (tset n.defs key d)
    (tset n.private key nil)
    (tset n.exports key nil)
    (tset n.env key
          (case kind
            :class (object.class id (. val 1) (. val 2))
            :generic (object.generic id val)
            :signal (val)
            _ val))
    (tset n.pending.seen key true)
    key))

(fn ns.space [name]
  (or (ns.get name)
      (let [n {: name :aliases {} :imports {} :defs {} :private {} :exports {} :active true}
            builtins {:__define (fn [...] (ns.define n ...))
                      :__watch (fn [code f] ((. (require :fe.tools) :watch) n.name code f))
                      :make object.make :class-of object.class-of :is-a? object.is-a?
                      :dir ns.dir :sleep process.sleep :await-event process.await-event
                      :resources (fn [?name] (live.list (or (ns.get ?name) n)))
                      :disable! ns.disable :enable! ns.enable :unload-ns! ns.unload
                      :doc (fn [key]
                             (if (= :function (type key)) (fennel.metadata:get key :fnl/docstring)
                                 (?. n.defs key :doc)))
                      :source (fn [key] (ns.source n key))
                      :inspect (fn [v] ((. (require :fe.inspector) :open) v))}]
        (set n.compiler (fennel.scope))
        (set n.env
             (setmetatable {}
              {:__index (fn [_ k]
                          (let [d (. n.defs k)]
                            (if (and d (= d.kind :private)) (. n.private k)
                                (or d (not= nil (. n.exports k))) (. n.exports k)
                                (or (. n.imports k) (. builtins k) (. load.env k)))))
               :__newindex (fn [_ k v]
                             (tset (if (= :private (?. n.defs k :kind)) n.private n.exports) k v))}))
        (tset ns.spaces name n)
        n)))

(fn ns.source [n key]
  (let [d (if (= :function (type key))
              (accumulate [hit nil k entry (pairs n.defs)]
                (or hit (when (= (. n.env k) key) entry)))
              (. n.defs key))]
    (when d {:file d.file :line d.line})))

(fn ns.disable [name]
  (let [n (assert (ns.get name) "unknown namespace")]
    (live.stop-all n)
    (set n.active false)
    name))

(fn ns.enable [name]
  (let [n (assert (ns.get name) "unknown namespace")]
    (when (not n.active)
      (live.update n {} n.defs)
      (set n.active true))
    name))

(fn ns.unload [name]
  (let [n (ns.get name)]
    (when n
      (ns.disable name)
      ((. (require :fe.hook) :run) :namespace-unloaded name)
      (each [k (pairs n.exports)] (tset n.exports k nil))
      (each [path v (pairs ns.paths)] (when (= name v) (tset ns.paths path nil)))
      (tset ns.spaces name nil)
      (when (= (. load.modules name) n.exports) (tset load.modules name nil)))))

(fn ns.detach [owner]
  (each [name n (pairs ns.spaces)]
    (when (= n.owner owner) (ns.disable name))))

(fn imports [n form]
  (let [aliases {} bindings {}]
    (for [i 3 (length form)]
      (let [clause (. form i)]
        (assert (= :require (. clause 1)) "expected (:require [module :as alias] ...)")
        (for [j 2 (length clause)]
          (let [[module as alias] (. clause j)
                path (tostring module)
                key (tostring alias)]
            (assert (and module (= :as as) alias (not (. aliases key))) "expected [module :as unique-alias]")
            (tset aliases key path)
            (tset bindings key (load.require path))))))
    (set n.aliases aliases)
    (set n.imports bindings)))

(fn ns.context [b]
  (or (and b b.namespace) (and b b.file (. ns.paths b.file)) :user))

(fn ns.resolve [b sym]
  (var value (. (ns.space (ns.context b)) :env))
  (each [part (sym:gmatch "[^%.:]+")]
    (set value (when (= :table (type value)) (. value part))))
  value)

(fn ns.record [b sym]
  (let [n (ns.space (ns.context b))
        (alias key) (sym:match "^(.+)%.([^%.]+)$")]
    (if alias (?. ns.spaces (or (. n.aliases alias) alias) :defs key)
        (. n.defs sym))))

;; A REPL can reload its own module. Once that nested load commits, any
;; subsequent expressions must start from the newly installed definitions.
(fn checkpoint [n tx]
  (set tx.exports (copy n.exports))
  (set tx.defs n.defs)
  (set tx.private n.private)
  (set tx.owner n.owner)
  (set tx.aliases n.aliases)
  (set tx.imports n.imports)
  (set n.defs (copy n.defs))
  (set n.private (copy n.private)))

;; Evaluate with stable module identity. Stage registrations until the form
;; succeeds. Restore the previous bindings on errors (a shallow rollback).
(fn ns.eval [code path session ?full ?handler]
  (let [(decl form body) (dialect.split fennel code)
        name (or decl (ns.context session))
        n (ns.space name)
        header (and form (= "ns" (tostring (. form 1))))
        full (and header ?full)
        previous-methods object.pending
        outer n.pending
        tx {: full :seen {}}
        options (load.options path)]
    (when header
      (assert (or (not (. load.modules name)) (= n.exports (. load.modules name)))
              (.. "already loaded as a plain module: " name)))
    (when outer
      (assert (and full (not outer.full) (not (next outer.seen)))
              (.. "recursive evaluation in " name)))
    (checkpoint n tx)
    (set n.owner (or command.owner n.owner))
    (set n.pending tx)
    ;; Only macros persist across evaluations. Fennel locals stay lexical.
    (set options.scope (fennel.scope (when (not full) n.compiler)))
    (set options.env n.env)
    (set options.allowedGlobals false)
    (fn restore []
      (each [k (pairs n.exports)] (tset n.exports k nil))
      (each [k v (pairs tx.exports)] (tset n.exports k v))
      (set n.private tx.private)
      (set n.defs tx.defs)
      (set n.owner tx.owner)
      (set n.aliases tx.aliases)
      (set n.imports tx.imports))
    (fn run []
      (when header (imports n form))
      (fennel.compileString dialect.prefix {:scope options.scope})
      (set object.pending {})
      (let [result (pack (fennel.eval (or body code) options))]
        (set object.pending previous-methods)
        (when full
          (each [k (pairs tx.defs)]
            (when (not (. tx.seen k))
              (tset n.defs k nil)
              (tset n.private k nil)
              (tset n.exports k nil))))
        (when (or n.active full) (live.update n tx.defs n.defs restore))
        result))
    (let [(ok result) (xpcall run (or ?handler (fn [err] err)))]
      (set object.pending previous-methods)
      (set n.pending outer)
      (if ok
          (do (when full
                (set n.compiler (fennel.scope))
                (set n.active true))
              (each [key macro-fn (pairs options.scope.macros)]
                (tset n.compiler.macros key macro-fn))
              (when outer (checkpoint n outer))
              (when session (set session.namespace name))
              (when header
                (tset ns.paths path name)
                (tset load.modules name n.exports))
              (if (and decl (not (body:find "%S"))) name
                  (unpack result 1 result.n)))
          (do (restore) (error result 0))))))

(fn ns.run [path code ?name]
  (let [session {}]
    (when ?name
      (assert (= ?name (dialect.split fennel code)) (.. path " must declare " ?name)))
    (ns.eval code path session true)
    (. (ns.space session.namespace) :exports)))

ns
