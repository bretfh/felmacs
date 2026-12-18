(local [build & args] arg)
(local {: install : read} ((assert (loadfile (.. build "/tools/wow-stub.lua")))))

(local opts {:sv (.. (or (os.getenv "HOME") ".") "/.local/share/felmacs/FelmacsDB.lua")})
(var i 1)
(while (<= i (length args))
  (let [a (. args i)]
    (case a
      "--sv" (do (set opts.sv (. args (+ i 1))) (set i (+ i 1)))
      "--keys" (do (set opts.keys (. args (+ i 1))) (set i (+ i 1)))
      "--eval" (do (set opts.eval (. args (+ i 1))) (set i (+ i 1)))
      "--size" (do (set opts.size (. args (+ i 1))) (set i (+ i 1)))
      "--screen" (set opts.screen true)
      _ (error (.. "unknown option " a))))
  (set i (+ i 1)))
(local batch (or opts.keys opts.eval opts.screen))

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
  (os.execute (.. "mkdir -p '" (opts.sv:match "^(.*)/[^/]*$") "'"))
  (let [f (assert (io.open opts.sv :wb))]
    (f:write (.. "\nFelmacsDB = " (serialize _G.FelmacsDB "") "\n"))
    (f:close)))

(let [f (io.open opts.sv)]
  (when f
    (f:close)
    ((assert (loadstring (read opts.sv))))))

(local w (install build))
(when batch (w.quiet))
(local edit (w.load-addon :Felmacs))
(each [_ name (ipairs (w.addons))] (w.load-addon name))
(w.fire :PLAYER_LOGIN)
(w.run-timers)

(local req edit.addon.env.require)
(local editor (req :fe.editor))
(local tty (req :fe.tty))
(local fennel (req :fennel))

(fn size []
  (if opts.size
      (let [(r c) (opts.size:match "(%d+)x(%d+)")] (values (tonumber r) (tonumber c)))
      (let [p (io.popen "stty size < /dev/tty 2>/dev/null")
            out (p:read "*a")]
        (p:close)
        (let [(r c) (out:match "(%d+)%s+(%d+)")]
          (values (or (tonumber r) 24) (or (tonumber c) 80))))))

(fn finish []
  (w.fire :PLAYER_LOGOUT)
  (save-db))

(if batch
    (do (when opts.keys (editor.keys-in opts.keys) (w.run-timers))
        (when opts.eval
          (let [load (req :fe.load)
                (ok value) (pcall fennel.eval opts.eval (load.options "--eval"))]
            (w.real-print (if ok (fennel.view value) (.. "error: " (tostring value))))))
        (when opts.screen
          (let [(r c) (size)]
            (w.real-print (tty.text (tty.draw r c)))))
        (finish))
    (let [stdin io.stdin
          next-byte (fn [] (let [c (stdin:read 1)] (and c (string.byte c))))
          step (fn []
                 (let [(r c) (size)]
                   (io.write (tty.ansi (tty.draw r c)))
                   (io.flush))
                 (let [chord (tty.decode next-byte)]
                   (if (not chord) (set tty.quit true)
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
      (os.execute "stty raw -echo < /dev/tty")
      (io.write "\027[?1049h")
      (let [(ok err) (pcall (fn []
                              (while (not tty.quit) (step))))]
        (io.write "\027[0m\027[?1049l")
        (os.execute "stty sane < /dev/tty")
        (finish)
        (when (not ok) (io.stderr:write (.. (tostring err) "\n"))))))
