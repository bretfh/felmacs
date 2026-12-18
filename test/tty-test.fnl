(fn [{: check : req}]
  (local e (req :fe.editor))
  (local buffer (req :fe.buffer))
  (local mode (req :fe.mode))
  (local tty (req :fe.tty))
  (fn decode [s]
    (let [bytes (icollect [c (s:gmatch ".")] (string.byte c))]
      (tty.decode (fn [] (table.remove bytes 1)))))
  (check "terminal bytes decode to Emacs chords"
         (and (= (decode "\001") "C-a") (= (decode "\r") "RET") (= (decode "\t") "TAB")
              (= (decode "\127") "DEL") (= (decode "\000") "C-SPC") (= (decode "\031") "C-_")
              (= (decode " ") "SPC") (= (decode "x") "x")))
  (check "ESC is the Meta prefix"
         (and (= (decode "\027x") "M-x") (= (decode "\027\024") "C-M-x") (= (decode "\027<") "M-<")
              (= (decode "\027\027") "C-g")))
  (check "escape sequences give named keys, with modifiers"
         (and (= (decode "\027[A") "<up>") (= (decode "\027[6~") "<pagedown>") (= (decode "\027[3~") "<delete>")
              (= (decode "\027OR") "<f3>") (= (decode "\027[1;5C") "C-<right>") (= (decode "\027[15~") "<f5>")))
  (check "UTF-8 arrives as one character" (= (decode "\195\169") "é"))
  (e.keys-in "C-x 1")
  (let [b (e.create "screen.fnl" "(fn f [x]\n  (+ x 1))\n")]
    (mode.set-major b :fennel)
    (e.switch b)
    (set b.point 0)
    (let [screen (tty.text (tty.draw 6 30))
          lines (icollect [l (screen:gmatch "([^\n]*)\n?")] l)]
      (check "the terminal draws the buffer, its modeline and the echo line"
             (and (= (. lines 1) "(fn f [x]") (= (. lines 2) "  (+ x 1))")
                  (: (. lines 5) :find "screen.fnl") (: (. lines 5) :find "L1 C0")))))
  (e.keys-in "C-x 3")
  (let [g (tty.draw 6 30)
        line (table.concat (icollect [_ c (ipairs (. g.cells 1))] c.ch))]
    (check "split windows sit side by side" (= (line:sub 16 24) "(fn f [x]")))
  (e.keys-in "C-x 1 M-x")
  (let [screen (tty.text (tty.draw 12 40))]
    (check "the TTY keeps its modeline above the completion list"
           (screen:find "screen%.fnl[^\n]*\n Buffer%-menu%-delete"))
    (check "the minibuffer and its completions show at the bottom"
           (and (screen:find "\nM%-x$") (screen:find "\n Buffer%-menu%-delete\n")))))
