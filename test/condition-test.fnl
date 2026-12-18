(fn [{: check : req}]
  (local fennel (req :fennel))
  (local load (req :fe.load))
  (local e (req :fe.editor))
  (local debugger (req :fe.debugger))
  (fn run [code] (fennel.eval code (load.options "condition-test")))
  (let [[done ok err] (run "(import-macros {: unwind-protect} :fe.macros)
                            (var done false)
                            (let [(ok err) (pcall (fn [] (unwind-protect (error \"no\" 0) (set done true))))]
                              [done ok err])")]
    (check "unwind-protect cleans up on error and rethrows" (and done (not ok) (= err "no"))))
  (check "unwind-protect returns the body's values"
         (= 3 (run "(import-macros {: unwind-protect} :fe.macros) (unwind-protect (+ 1 2) nil)")))
  ((. (req :fe.fs) :write) "/lib/dyn.fnl"
   "(import-macros {: defmodule : defvar} :fe.macros)
(defmodule dyn :lib.dyn)
(defvar dyn.*depth* :outer \"How deep we are.\")
(fn dyn.show [] dyn.*depth*)
dyn")
  (check "binding sets a dynamic variable for its body and restores it, even on error"
         (= "inner outer outer"
            (run "(import-macros {: binding} :fe.macros)
                  (local m (require :lib.dyn))
                  (local seen [])
                  (binding [m.*depth* :inner] (table.insert seen (m.show)))
                  (table.insert seen (m.show))
                  (pcall (fn [] (binding [m.*depth* :bad] (error :x))))
                  (table.insert seen (m.show))
                  (table.concat seen \" \")")))
  (check "handler-case catches a raised condition by type"
         (= "caught: disk full"
            (run "(import-macros {: handler-case} :fe.macros)
                  (handler-case (raise :disk-full \"disk full\")
                    (:other [c] :wrong)
                    (:disk-full [c] (.. \"caught: \" c.message)))")))
  (check "and plain Lua errors as :error"
         (= :yes (run "(import-macros {: handler-case} :fe.macros)
                       (handler-case (+ nil 1) (:error [c] :yes))")))
  (check "restart-case and invoke-restart: a handler picks how to go on"
         (= 42 (run "(import-macros {: handler-bind : restart-case} :fe.macros)
                     (fn parse [s]
                       (restart-case (or (tonumber s) (raise :bad-number (.. \"not a number: \" s)))
                         (use-value [v] v)))
                     (handler-bind [:bad-number (fn [c] (invoke-restart :use-value 42))]
                       (parse \"x\"))")))
  (check "handlers run before the stack unwinds and can decline"
         (= "seen then caught"
            (run "(import-macros {: handler-bind : handler-case} :fe.macros)
                  (var log [])
                  (handler-case
                    (handler-bind [:oops (fn [c] (table.insert log :seen))]
                      (raise :oops \"x\"))
                    (:oops [c] (table.insert log :caught)))
                  (table.concat log \" then \")")))
  (set e.recursive-edit (fn [] (e.keys-in "1")))
  (check "in the debugger, a number invokes a live restart"
         (= :skipped
            (run "(import-macros {: restart-case} :fe.macros)
                  (restart-case (raise :boom \"boom\")
                    (skip [] :skipped)
                    (retry [] :retried))")))
  (let [bt (e.get "*Backtrace*")] (check "the backtrace listed the restarts in order" (and (bt.text:find "Restarts %(press") (bt.text:find "1 skip") (bt.text:find "2 retry"))))
  (set e.recursive-edit nil)
  (e.keys-in "q"))
