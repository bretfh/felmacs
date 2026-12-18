(local [build & args] arg)
(local (stub compiler) ...)
(local {: install : read} (or stub ((assert (loadfile (.. build "/tools/wow-stub.lua"))))))

(local opts {:steps []})
(var i 1)
(while (<= i (length args))
  (let [a (. args i)]
    (case a
      "--sv" (do (set opts.sv (assert (. args (+ i 1)) "--sv needs a file")) (set i (+ i 1)))
      (where (or "--keys" "--eval"))
      (do (set i (+ i 1)) (table.insert opts.steps [a (assert (. args i) (.. a " needs an argument"))]))
      "--repl" (set opts.repl true)
      "--size" (do (set opts.size (assert (. args (+ i 1)) "--size needs rows x columns")) (set i (+ i 1)))
      "--fresh" (set opts.fresh true)
      "--screen" (set opts.screen true)
      _ (error (.. "unknown option " a))))
  (set i (+ i 1)))
(local batch (or opts.repl (< 0 (length opts.steps)) opts.screen))

(when (and (not batch) (not opts.sv) (not opts.fresh))
  (set opts.sv (.. (or (os.getenv "HOME") ".") "/.local/share/felmacs/FelmacsDB.lua")))

(fn serialize [value indent]
  (case (type value)
    :string (string.format "%q" value)
    :number (tostring value)
    :boolean (tostring value)
    :table (let [keys (icollect [k (pairs value)] k)
                 inner (.. indent "\t")]
             (table.sort keys (fn [a b] (< (tostring a) (tostring b))))
             (.. "{\n"
                 (table.concat (icollect [_ k (ipairs keys)]
                                 (let [v (. value k)]
                                   (when (not= :function (type v))
                                     (.. inner "[" (serialize k inner) "] = " (serialize v inner) ",\n")))))
                 indent "}"))
    _ "nil"))

(fn save-db []
  (let [dir (opts.sv:match "^(.+)/[^/]*$")]
    (when dir (os.execute (.. "mkdir -p -- '" (dir:gsub "'" "'\\''") "'"))))
  (let [f (assert (io.open opts.sv :wb))]
    (f:write (.. "\nFelmacsDB = " (serialize _G.FelmacsDB "") "\n"))
    (f:close)))

(let [f (and opts.sv (not opts.fresh) (io.open opts.sv))]
  (when f
    (f:close)
    ((assert (loadstring (read opts.sv))))))

(local w (install build compiler))
(when batch (w.quiet))
(local edit (w.load-addon :Felmacs))
(each [_ name (ipairs (w.addons))] (w.load-addon name))
(w.fire :PLAYER_LOGIN)
(w.run-timers)

(local req edit.addon.env.require)
(local editor (req :fe.editor))
(assert editor.current (table.concat w.printed "\n"))
(local tty (req :fe.tty))
(local fennel (req :fennel))

(set edit.addon.env.sim {:fire w.fire :units w.units :target w.target :advance w.advance})

(fn size []
  (if (and batch (not opts.size)) (values 24 80)
      opts.size
      (let [(r c) (opts.size:match "(%d+)x(%d+)")] (values (tonumber r) (tonumber c)))
      (= opts.last-size (os.time)) (values opts.rows opts.cols)
      (let [p (io.popen "stty size < /dev/tty 2>/dev/null")
            out (p:read "*a")]
        (p:close)
        (let [(r c) (out:match "(%d+)%s+(%d+)")]
          (set opts.last-size (os.time))
          (set opts.rows (or (tonumber r) 24))
          (set opts.cols (or (tonumber c) 80))
          (values opts.rows opts.cols)))))

(fn finish []
  (w.fire :PLAYER_LOGOUT)
  (when opts.sv (save-db)))

(if batch
    (do (each [_ [flag text] (ipairs opts.steps)]
          (if (= flag "--keys")
              (editor.keys-in text)
              (let [(ok value) (pcall (. (req :fe.ns) :eval) text "--eval" editor.current)]
                (when (not ok) (set opts.failed true))
                (if ok (w.real-print (fennel.view value)) (io.stderr:write (.. "error: " (tostring value) "\n")))))
          (w.run-timers))
        (when opts.repl
          (let [repl (req :fe.repl)
                ns (req :fe.ns)
                session editor.current]
            (var code "")
            (var done false)
            (while (not done)
              (io.write (if (= code "") (.. (ns.context session) "> ") "... "))
              (io.flush)
              (let [line (io.read "*l")]
                (if line
                    (do (set code (.. code line "\n"))
                        (when (repl.complete? code)
                          (each [_ result (ipairs (repl.eval code session))] (w.real-print result))
                          (w.run-timers)
                          (set code "")))
                    (set done true))))))
        (when opts.screen
          (let [(r c) (size)]
            (w.real-print (tty.text (tty.draw r c)))))
        (finish)
        (when opts.failed (os.exit 1)))
    (let [stdin io.stdin
          next-byte (fn [] (let [c (stdin:read 1)] (and c (string.byte c))))
          step (fn []
                 (let [(r c) (size)
                       g (tty.draw r c)
                       _ (io.write (tty.ansi g))
                       _ (io.flush)
                       (chord x y) (tty.decode next-byte)]
                   (if (not chord) (set tty.quit true)
                       (= chord :mouse) (when x (tty.click g x y))
                       (and (< 1 (length chord)) (not (chord:match "^[%z\1-\127]")))
                       (editor.run :self-insert chord)
                       (editor.key chord))
                   (w.run-timers)))]
      (set editor.recursive-edit
           (fn []
             (let [outer editor.recursive]
               (set editor.recursive {:done false})
               (while (and (not editor.recursive.done) (not tty.quit))
                 (step))
               (set editor.recursive outer))))
      (set _G.print (fn [...] (editor.log (table.concat (icollect [_ v (ipairs [...])] (tostring v)) " "))))
      (local p (io.popen "stty -g < /dev/tty"))
      (local saved (p:read "*l"))
      (p:close)
      (assert saved "make run needs a terminal. Try make repl or --screen.")
      (os.execute "stty raw -echo < /dev/tty")
      (io.write "\027[?1049h\027[?1006h\027[?1000h")
      (let [(ok err) (pcall (fn []
                              (while (not tty.quit) (step))))]
        (io.write "\027[?1000l\027[?1006l\027[0m\027[?1049l")
        (os.execute (.. "stty " saved " < /dev/tty"))
        (finish)
        (when (not ok) (io.stderr:write (.. (tostring err) "\n"))))))
