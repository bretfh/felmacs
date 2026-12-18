(fn [{: check : req}]
  (local e (req :fe.editor))
  (local buffer (req :fe.buffer))
  (local minibuffer (req :fe.minibuffer))
  (local window (req :fe.window))
  (local b (e.create "q" "alpha beta\nGamma alpha\nbeta alpha"))
  (e.switch b)
  (e.keys-in "C-x 1")
  (set b.point 0)

  (check "completion tiers: prefix, then substring, then in order"
         (let [m (minibuffer.matches "fo" ["xfoo" "foo" "fxo" "bar" "fob"])]
           (and (= (. m 1) "fob") (= (. m 2) "foo") (= (. m 3) "xfoo") (= (. m 4) "fxo") (= (length m) 4))))

  (check "short exact-case prefixes rank before longer and fuzzy matches"
         (let [m (minibuffer.matches "se" ["secretKey" "inset" "Set" "set" "data-set" "set"])]
           (= "set secretKey Set data-set inset" (table.concat m " "))))
  (let [choice []]
    (minibuffer.read "Test: " (fn [s] (table.insert choice s))
                     (fn [] ["set" "set-mode"]) {:initial "set" :require true})
    (e.keys-in "<down> RET")
    (check "a selected candidate wins over an exact typed match" (= "set-mode" (. choice 1))))

  (e.keys-in "C-s a l p")
  (check "C-s finds as you type" (and (= b.point 3) (e.echo:find "I%-search: alp")))
  (e.keys-in "C-s")
  (check "C-s again finds the next" (= b.point 20))
  (let [hl (e.highlight b 0 (buffer.size b))]
    (check "matches are highlighted, the current one apart"
           (and (= (length hl) 4) (= (. hl 4 3) :isearch))))
  (e.keys-in "DEL")
  (check "DEL backs up a step" (= b.point 3))
  (e.keys-in "RET")
  (check "RET stays and sets the mark where it started" (and (= b.point 3) (= b.mark 0) (= nil e.overriding)))
  (e.keys-in "M-< C-s g a m")
  (check "lower case ignores case" (= b.point 14))
  (e.keys-in "C-g")
  (check "C-g goes back" (= b.point 0))
  (e.keys-in "C-s z z")
  (check "a miss says failing" (e.echo:find "^Failing"))
  (e.keys-in "C-g M-> C-r b e t")
  (check "C-r searches back" (= b.point 23))
  (e.keys-in "C-a")
  (check "another key ends the search and runs" (and (= nil e.overriding) (= b.point 23)))
  (e.keys-in "M-< C-s C-s")
  (check "C-s C-s searches for the last string again" (= b.point 9))
  (e.keys-in "RET M-< C-M-s % u")
  (check "C-M-s searches a Lua pattern" (= b.point 12))
  (e.keys-in "RET")

  (set b.point 0)
  (e.keys-in "M-% a l p h a RET A RET y n !")
  (check "M-% asks at each match: y, n, then ! for the rest"
         (and (= b.text "A beta\nGamma alpha\nbeta A") (e.echo:find "Replaced 2")))
  (e.keys-in "C-/")
  (check "one undo takes the replacements back" (= b.text "alpha beta\nGamma alpha\nbeta alpha"))
  (set b.point 0)
  (e.keys-in "M-x r e p l a c e - p a t TAB RET % a + RET < % 0 > RET")
  (check "replace-pattern uses Lua patterns and captures" (b.text:find "^<alpha> <beta>"))
  (e.keys-in "C-/")

  (e.keys-in "M-x q u e TAB")
  (check "TAB completes as far as the choices agree" (= e.minibuffer.text "query-replace"))
  (e.keys-in "C-g M-x q u e r y RET")
  (check "a prompt that needs a match takes the first one" (e.minibuffer.prompt:find "Query replace: "))
  (e.keys-in "C-g M-x x x x x RET")
  (check "and refuses one that matches nothing" (and e.minibuffer (= e.echo "No match")))
  (e.keys-in "C-g M-x s e t - m a r k RET")
  (e.keys-in "M-x M-p")
  (check "M-p brings back the last answer" (= e.minibuffer.text "set-mark"))
  (e.keys-in "C-g C-x C-f")
  (check "find-file starts in the buffer's directory" (= e.minibuffer.text "/"))
  (e.keys-in "l i s TAB")
  (check "and completes a directory at a time" (= e.minibuffer.text "/lisp/"))
  (e.keys-in "RET")
  (check "find-file opens a completed directory in Dired"
         (and (= e.current.mode :dired) (= e.current.dired-dir "/lisp") (not e.current.file)))
  (e.keys-in "C-x C-f f e RET")
  (check "find-file recognizes a directory without a trailing slash" (= e.current.dired-dir "/lisp/fe"))
  (e.keys-in "C-x C-f C-a C-k / RET")
  (check "find-file opens the root" (= e.current.dired-dir "/"))
  (e.keys-in "C-x 4 f l i s TAB <down> RET")
  (check "find-file in the other window opens the selected directory"
         (and (= e.current.dired-dir "/lisp/wow") (= 2 (length (window.leaves)))))
  (e.keys-in "C-x 1 C-x C-f C-a C-k / l i s TAB <down> TAB")
  (check "Tab enters the selected directory to continue typing"
         (= e.minibuffer.text "/lisp/wow/"))
  (e.keys-in "C-g")
  (e.switch b)
  (e.keys-in "C-x b")
  (check "C-x b offers the previous buffer" (e.minibuffer.prompt:find "default"))
  (e.keys-in "C-g")

  (set b.point 0)
  (e.keys-in "M-s o a l p h a RET")
  (let [o e.current]
    (check "occur lists matching lines in another window"
           (and (= o.name "*Occur*") (= (length (window.leaves)) 2)
                (o.text:find "3 matching lines") (o.text:find "     2:Gamma alpha")))
    (e.keys-in "n RET")
    (check "RET shows the line in its buffer" (and (= e.current b) (= (buffer.line-of b b.point) 2))))
  (e.keys-in "C-x 1"))
