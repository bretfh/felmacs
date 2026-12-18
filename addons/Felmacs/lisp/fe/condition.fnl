(import-macros {: defmodule} :fe.macros)
(defmodule condition :fe.condition {:handlers [] :restarts [] :tags 0})

(local unpack (or table.unpack _G.unpack))

(fn pack [...] (doto [...] (tset :n (select "#" ...))))

(fn condition.protect [body cleanup]
  (let [r (pack (pcall body))]
    (cleanup)
    (if (. r 1)
        (unpack r 2 r.n)
        (error (. r 2) 0))))

(local meta {:__tostring (fn [c] (.. (tostring c.type) ": " (tostring (or c.message ""))))})

(fn condition.make [kind ?message ?fields]
  (let [c (or ?fields {})]
    (set c.type kind)
    (set c.message (or ?message c.message (tostring kind)))
    (set c.condition? true)
    (setmetatable c meta)))

(fn condition.of [err]
  (if (and (= :table (type err)) err.condition?) err
      (condition.make :error (tostring err) {:lua err})))

(fn condition.matches? [kind c]
  (or (= kind true) (= kind :condition) (= kind c.type)
      (and (= kind :error) (or (= c.type :error) c.error?))
      (accumulate [hit false _ p (ipairs (or c.parents []))] (or hit (= p kind)))))

(fn condition.with-handlers [pairs-list body]
  (let [frame {:pairs pairs-list}]
    (table.insert condition.handlers frame)
    (condition.protect body
                       (fn []
                         (for [i (length condition.handlers) 1 -1]
                           (when (= (. condition.handlers i) frame)
                             (table.remove condition.handlers i)))))))

(fn condition.signal [c]
  (let [c (condition.of c)
        saved condition.handlers]
    (for [i (length saved) 1 -1]
      (let [frame (. saved i)]
        (set condition.handlers (fcollect [k 1 (- i 1)] (. saved k)))
        (let [(ok err) (pcall (fn []
                                (each [_ [kind f] (ipairs frame.pairs)]
                                  (when (condition.matches? kind c) (f c)))))]
          (set condition.handlers saved)
          (when (not ok) (error err 0)))))
    c))

(fn condition.raise [kind-or-c ?message ?fields]
  (let [c (if (= :table (type kind-or-c))
              (condition.of kind-or-c)
              (condition.make kind-or-c ?message ?fields))]
    (set c.error? true)
    (set c.restarts (condition.compute-restarts))
    (condition.signal c)
    (when condition.debugger (condition.debugger c))
    (error c 0)))

(fn condition.with-restarts [specs body]
  (set condition.tags (+ condition.tags 1))
  (let [tag condition.tags
        frame (icollect [_ [name f doc] (ipairs specs)] {: name : f : doc : tag})]
    (each [_ r (ipairs frame)] (table.insert condition.restarts r))
    (let [depth (length condition.restarts)
          r (pack (pcall body))]
      (for [i (length condition.restarts) (- depth (length frame) -1) -1]
        (table.remove condition.restarts i))
      (if (. r 1)
          (unpack r 2 r.n)
          (let [err (. r 2)]
            (if (and (= :table (type err)) err.restart? (= err.tag tag))
                (let [chosen (accumulate [found nil _ x (ipairs frame)] (or found (when (= x.name err.name) x)))]
                  (chosen.f (unpack err.args 1 err.args.n)))
                (error err 0)))))))

(fn condition.find-restart [name]
  (accumulate [found nil _ r (ipairs condition.restarts)]
    (if (= r.name name) r found)))

(fn condition.compute-restarts []
  (let [out []
        seen {}]
    (for [i (length condition.restarts) 1 -1]
      (let [tag (. condition.restarts i :tag)]
        (when (not (. seen tag))
          (tset seen tag true)
          (each [_ r (ipairs condition.restarts)]
            (when (= r.tag tag) (table.insert out r))))))
    out))

(fn condition.invoke-restart [name ...]
  (let [r (or (condition.find-restart name) (error (.. "No restart named " (tostring name)) 2))]
    (error {:restart? true :tag r.tag :name name :args (pack ...)} 0)))

(fn condition.handler-case [body clauses]
  (let [r (pack (pcall body))]
    (if (. r 1)
        (unpack r 2 r.n)
        (let [err (. r 2)]
          (if (and (= :table (type err)) err.restart?)
              (error err 0)
              (let [c (condition.of err)
                    clause (accumulate [found nil _ [kind f] (ipairs clauses)]
                             (or found (when (condition.matches? kind c) f)))]
                (if clause (clause c) (error err 0))))))))

(let [load (require :fe.load)]
  (set load.env.raise condition.raise)
  (set load.env.signal condition.signal)
  (set load.env.invoke-restart condition.invoke-restart)
  (set load.env.make-condition condition.make))

condition
