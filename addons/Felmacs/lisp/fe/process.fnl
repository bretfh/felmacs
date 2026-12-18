(import-macros {: defmodule} :fe.macros)
(local editor (require :fe.editor))
(local event (require :wow.event))
(local clock (require :wow.time))
(defmodule process :fe.process {:all {}})
(local co _G.coroutine)
(local unpack (or table.unpack _G.unpack))

(fn process.await-event [name]
  "Yield until the next named event and return its arguments."
  (co.yield :event name))

(fn process.sleep [seconds]
  "Yield for a positive number of seconds."
  (assert (and (= :number (type seconds)) (> seconds 0)) "sleep expects positive seconds")
  (co.yield :sleep seconds))

(fn clear [p]
  (when p.cancel (p.cancel) (set p.cancel nil))
  (set p.wait nil))

(fn process.stop [id]
  (let [p (. process.all id)]
    (when p
      (clear p)
      (set p.status :stopped)
      (set p.thread nil)
      (set p.ready nil)
      (tset process.all id nil))))

(fn fail [p err]
  (clear p)
  (set p.status :failed)
  (set p.error (tostring err))
  (set p.thread nil)
  (editor.log (.. p.id ": " p.error)))

(fn wait [p kind arg]
  (set p.status kind)
  (set p.wait arg)
  (fn wake [...]
    (when (and (= p (. process.all p.id)) (= p.status kind))
      (clear p)
      (if p.paused
          (do (set p.status :ready) (set p.ready (doto [...] (tset :n (select "#" ...)))))
          (process.step p ...))))
  (set p.cancel
       (case kind
         :event (event.on arg p.id wake)
         :sleep (let [handle (clock.after arg (fn [] (wake)))] (fn [] (handle:Cancel)))
         _ (error "use await-event or sleep to yield"))))

(fn process.step [p ...]
  (set p.status :running)
  (let [(ok kind value) (co.resume p.thread ...)]
    (when (= p (. process.all p.id))
      (if (not ok) (fail p kind)
          (= :dead (co.status p.thread))
          (do (set p.status :done) (set p.thread nil) (set p.result kind))
          (let [(registered err) (pcall wait p kind value)]
            (when (not registered) (fail p err)))))))

(fn process.pause [id]
  "Pause at the next yield. Keep the first wakeup until resumed."
  (let [p (assert (. process.all id) "unknown process")]
    (when p.thread (set p.paused true))))

(fn process.resume [id]
  (let [p (assert (. process.all id) "unknown process")
        args p.ready]
    (set p.paused false)
    (when args (set p.ready nil) (process.step p (unpack args 1 args.n)))))

(fn process.start [id f]
  "Replace the named process, run to its first yield and return a stop function."
  (assert (and co co.create co.resume co.yield co.status) "this client lacks Lua coroutines")
  (let [p {: id :thread (co.create f)}]
    (process.stop id)
    (tset process.all id p)
    (process.step p)
    (fn [] (when (= p (. process.all id)) (process.stop id)))))

process
