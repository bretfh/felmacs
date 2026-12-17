(local open io.open)
(local exit os.exit)
(local [build sv-file] arg)

(fn read [path]
  (let [f (assert (open path))
        text (f:read "*a")]
    (f:close)
    text))

(fn toc-files [dir name]
  (icollect [line (string.gmatch (read (.. dir "/" name ".toc")) "[^\r\n]+")]
    (when (and (not= "#" (line:sub 1 1)) (line:match "%S"))
      line)))

(local frames [])
(local printed [])

(fn stub []
  (let [o {:events {} :scripts {} :text "" :shown true :height 480}]
    (fn o.RegisterEvent [self event] (tset self.events event true))
    (fn o.UnregisterEvent [self event] (tset self.events event nil))
    (fn o.SetScript [self what handler] (tset self.scripts what handler))
    (fn o.GetScript [self what] (. self.scripts what))
    (fn o.SetText [self text] (set self.text text))
    (fn o.GetText [self] self.text)
    (fn o.CreateFontString [self] (stub))
    (fn o.CreateTexture [self] (stub))
    (fn o.Show [self] (set self.shown true))
    (fn o.Hide [self] (set self.shown false))
    (fn o.IsShown [self] self.shown)
    (fn o.GetHeight [self] self.height)
    (fn o.SetFocus [self] (set self.focus true))
    (fn o.ClearFocus [self] (set self.focus false))
    (fn o.HasFocus [self] self.focus)
    (fn o.GetStringWidth [self] (* 7.8 (length self.text)))
    (setmetatable o {:__index (fn [] (fn []))})))

(local named {})
(set _G.CreateFrame (fn [kind name]
                      (let [f (stub)]
                        (table.insert frames f)
                        (when name (tset _G name f) (tset named name true))
                        f)))
(set _G.SlashCmdList {})
(set _G.UIParent (stub))
(set _G.ChatFontNormal {})
(var ctrl false)
(var alt false)
(set _G.IsControlKeyDown (fn [] ctrl))
(set _G.IsAltKeyDown (fn [] alt))
(set _G.IsShiftKeyDown (fn [] false))
(set _G.time os.time)
(set _G.InCombatLockdown (fn [] false))
(var reloads 0)
(set _G.ReloadUI (fn [] (set reloads (+ reloads 1))))
(local timers [])
(set _G.C_Timer {:After (fn [_ f] (table.insert timers f))})
(fn run-timers []
  (let [now (icollect [_ f (ipairs timers)] f)]
    (each [i (ipairs timers)] (tset timers i nil))
    (each [_ f (ipairs now)] (f))))
(local real-print print)
(set _G.print (fn [...] (let [line (table.concat (icollect [_ v (ipairs [...])] (tostring v)) " ")]
                          (table.insert printed line)
                          (real-print line))))

(when sv-file
  ((assert (loadstring (read sv-file)))))

(local wow-os {:time os.time :date os.date :clock os.clock :difftime os.difftime})
(each [_ name (ipairs [:io :package :require :debug :dofile :loadfile :module])]
  (tset _G name nil))
(set _G.os wow-os)

(local before (collect [k (pairs _G)] k true))

(fn load-addon [name]
  (let [dir (.. build "/" name)
        ns {}]
    (each [_ file (ipairs (toc-files dir name))]
      (let [chunk (assert (loadstring (read (.. dir "/" file)) (.. "@" name "/" file)))]
        (chunk name ns)))
    (each [_ frame (ipairs frames)]
      (when (. frame.events :ADDON_LOADED)
        ((. frame.scripts :OnEvent) frame :ADDON_LOADED name)))
    ns))

(load-addon :FennelHello)
(local edit (load-addon :FennelEdit))

(each [_ frame (ipairs frames)]
  (when (. frame.events :PLAYER_LOGIN)
    ((. frame.scripts :OnEvent) frame :PLAYER_LOGIN)))

(local results [])
(fn check [what ok]
  (real-print (.. (if ok "ok   " "FAIL ") what))
  (table.insert results (not (not ok))))

(fn fire [event]
  (each [_ frame (ipairs frames)]
    (when (. frame.events event)
      ((. frame.scripts :OnEvent) frame event))))

(fn printed? [pattern]
  (accumulate [found false _ line (ipairs printed)]
    (or found (not= nil (line:find pattern)))))

(local fnl SlashCmdList.FNL)

(SlashCmdList.FENNELHELLO "there")
(check "compiled addon runs" (printed? "compiled Fennel is running on Lua 5.1"))
(check "compiled slash command" (printed? "hello from compiled Fennel: there"))
(check "FennelEdit loads in a WoW-shaped Lua" (printed? "FennelEdit ready"))
(fnl "(+ 1 2)")
(check "eval" (printed? "/fnl|r 3$"))
(fnl "(let [t {:a [1 2]}] t)")
(check "fennel.view" (printed? "{:a %[1 2%]}"))
(fnl "(macro twice [x] `(do ,x ,x)) (var n 0) (twice (set n (+ n 1))) n")
(check "macros at runtime" (printed? "/fnl|r 2$"))
(fnl "(values 1 :two)")
(check "multiple values" (printed? "/fnl|r \"two\""))
(fnl "(+ 1")
(check "errors reported" (printed? "expected closing delimiter"))
(fnl "(fs.write \"/lib/greet.fnl\" \"(fn [who] (.. :hello- who))\")")
(fnl "((require :lib.greet) :bob)")
(check "require from the fs" (printed? "hello%-bob"))
(fnl "(fs.write \"/lib/greet.fnl\" \"(fn [who] (.. :goodbye- who))\")")
(fnl "((reload :lib.greet) :bob)")
(check "reload a module" (printed? "goodbye%-bob"))
(fnl "(fs.write \"/lib/m.fnl\" \"{:thrice (fn [x] `(do ,x ,x ,x))}\")")
(fnl "(import-macros {: thrice} :lib.m) (var k 0) (thrice (set k (+ k 10))) k")
(check "import-macros from the fs" (printed? "/fnl|r 30$"))
(fnl "(fs.read \"/lib/x.fnl\")")
(check "SavedVariables from push are read" (printed? "%(%+ 1 2%)"))

(let [e edit.editor
      b (e.create "t")]
  (e.switch b)
  (e.keys-in "( + SPC 1 SPC 2 )")
  (check "typing self-inserts" (= b.text "(+ 1 2)"))
  (e.keys-in "C-a C-k")
  (check "C-a C-k kills the line" (and (= b.text "") (= (. e.kill-ring 1) "(+ 1 2)")))
  (e.keys-in "C-y")
  (check "C-y yanks" (= b.text "(+ 1 2)"))
  (e.keys-in "C-/")
  (check "undo" (= b.text ""))
  (e.keys-in "C-x")
  (check "a prefix waits" (= e.echo "C-x-"))
  (e.keys-in "C-z")
  (check "undefined keys say so" (= e.echo "C-x C-z is undefined"))
  (edit.buffer.set-text b "abcd\nx\nabcd")
  (e.keys-in "M-< C-f C-f C-f C-n")
  (check "C-n clamps to a short line" (= b.point 6))
  (e.keys-in "C-n")
  (check "C-n keeps the goal column" (= b.point 10))
  (e.keys-in "C-x C-f / a . f n l RET")
  (let [a e.current]
    (check "C-x C-f visits into fennel mode" (and (= a.file "/a.fnl") (= a.mode :fennel)))
    (e.keys-in "( + SPC 4 0 SPC 2 ) C-x C-e")
    (check "C-x C-e evals the sexp before point" (= e.echo "42"))
    (e.keys-in "C-x C-s")
    (check "C-x C-s writes the fs" (= (edit.fs.read "/a.fnl") "(+ 40 2)"))
    (e.keys-in "M-x u n d TAB RET")
    (check "M-x completes and runs" (= a.text "(+ 40 2"))
    (edit.mode.define-minor :shout {:doc "Shouting."})
    (edit.keymap.bind (. edit.mode.minors :shout :keymap) "C-f" (fn [buf] (edit.buffer.insert buf "!")))
    (edit.mode.minor a :shout true)
    (e.keys-in "C-f")
    (check "a minor mode keymap wins" (= a.text "(+ 40 2!"))
    (e.keys-in "C-h m")
    (check "C-h m describes the modes" (and (= e.current.name "*Help*")
                                            (e.current.text:find "fennel mode")
                                            (e.current.text:find "shout minor mode")
                                            (e.current.text:find "C%-c C%-r")))
    (e.keys-in "x")
    (check "help buffers are read-only" (e.echo:find "read%-only"))
    (e.keys-in "q")
    (check "q leaves help" (= e.current a))
    (e.keys-in "C-h k C-a")
    (check "C-h k describes a key" (and (= e.current.name "*Help*")
                                        (e.current.text:find "beginning%-of%-line is a command")
                                        (e.current.text:find "C%-a")))
    (e.keys-in "q C-h f e v a l - b TAB RET")
    (check "C-h f describes a command" (e.current.text:find "Evaluate the whole buffer"))
    (e.keys-in "q C-x b t RET")
    (check "C-x b switches buffer" (= e.current b))))

(let [e edit.editor
      b (e.create "keep" "kept text")]
  (set b.point 4)
  (edit.mode.set-major b :fennel)
  (e.switch b)
  (fire :PLAYER_LOGOUT)
  (check "logout saves the desktop" (= edit.db.desktop.current "keep"))
  (set b.text "lost")
  (set e.current (e.get "*scratch*"))
  (fire :PLAYER_LOGIN)
  (run-timers)
  (check "the desktop survives a reload"
         (and (= b.text "kept text") (= b.point 4) (= b.mode :fennel) (= e.current b)
              (= reloads 0))))

(let [e edit.editor
      fs edit.fs
      syntax edit.syntax
      shipped (fs.read "/lisp/syntax.fnl")
      kept e.current]
  (check "the editor's own source is in the fs" (and shipped (fs.exists? "/lisp/commands.fnl")))
  (check "/lisp lists the shipped modules" (accumulate [hit false _ n (ipairs (fs.list "/lisp"))] (or hit (= n "editor.fnl"))))
  (fs.write "/lisp/syntax.fnl" (pick-values 1 (shipped:gsub "d8dee9" "ffffff")))
  (edit.env.reload :lisp.syntax)
  (check "reloading a core module changes it in place" (and (= edit.syntax syntax) (= syntax.colors.text "ffffff")))
  (fs.delete "/lisp/syntax.fnl")
  (edit.env.reload :lisp.syntax)
  (check "deleting your copy goes back to the shipped one" (= syntax.colors.text "d8dee9"))
  (each [_ m (ipairs [:editor :mode :commands :help :view :load])]
    (edit.env.reload (.. "lisp." m)))
  (check "reloading the core keeps buffers and modes" (and (= e edit.editor) (= e.current kept) (= kept.mode :fennel)))
  (e.keys-in "C-x C-f / r . f n l RET ( + SPC 2 SPC 3 ) C-x C-e")
  (check "keys work after reloading the core" (= e.echo "5"))
  (fs.write "/lisp/hi.fnl" "(local (addon ns) ...) (ns.editor.defcommand :hi (fn [] (ns.editor.message :hello)) \"Say hello.\") (ns.keymap.bind ns.editor.global \"C-c h\" :hi)")
  (e.keys-in "C-x C-f / l i s p / h i . f n l RET C-c C-c C-c h")
  (check "a new command from a buffer, bound and run" (= e.echo "hello")))

(let [s edit.syntax
      line (s.line "(fn f [x] \"s|\" :k 12) ; note" false)]
  (check "syntax colors specials, strings, keywords, numbers, comments"
         (and (line:find "|cffff9e64fn|r" 1 true) (line:find "|cff9ece6as||\"|r" 1 true)
              (line:find "|cffbb9af7:k|r" 1 true) (line:find "|cffe0af6812|r" 1 true)
              (line:find "|cff7f8c98; note|r" 1 true)))
  (let [(_ open?) (s.line "(print \"one" false)
        (two closed?) (s.line "two\" x)" open?)]
    (check "strings carry across lines" (and open? (not closed?) (two:find "|cff9ece6atwo\"|r" 1 true)))))

(fn key [k ?mods]
  (set ctrl (= ?mods :C))
  (set alt (= ?mods :M))
  (let [box _G.FennelEditInput]
    (box.scripts.OnKeyDown box k)
    (set ctrl false)
    (set alt false)))

(fn typed [text]
  (let [box _G.FennelEditInput]
    (each [c (text:gmatch ".")]
      (box.scripts.OnKeyDown box (if (c:match "%a") (c:upper) (= c " ") :SPACE c))
      (set box.text c)
      (box.scripts.OnTextChanged box true)
      (run-timers))))

(SlashCmdList.FENNELEDIT "/t.fnl")
(run-timers)
(let [e edit.editor
      box _G.FennelEditInput]
  (check "the window opens with input focus" (and _G.FennelEditWindow.shown box.focus))
  (typed "(+ 1 1)")
  (check "typing reaches the buffer" (= e.current.text "(+ 1 1)"))
  (check "the input box is emptied" (= box.text ""))
  (key :X :C) (key :E :C) (run-timers)
  (check "C-x C-e from the window" (= e.echo "2"))
  (key :A :C) (run-timers)
  (check "C-a" (= e.current.point 0))
  (key :E :C) (run-timers)
  (check "C-e" (= e.current.point 7))
  (key :X :C) (key :S :C) (run-timers)
  (check "C-x C-s from the window" (= (edit.fs.read "/t.fnl") "(+ 1 1)"))
  (key :X :M) (run-timers)
  (typed "undo")
  (check "the minibuffer reads typing" (= e.minibuffer.text "undo"))
  (key :ENTER) (run-timers)
  (check "M-x undo from the window" (= e.current.text "(+ 1 1"))
  (key :V :C)
  (set box.text " (pasted)")
  (box.scripts.OnTextChanged box true)
  (run-timers)
  (check "C-v pastes" (= e.current.text "(+ 1 1 (pasted)"))
  (key :X :C) (run-timers)
  (typed "b")
  (check "a key after a prefix is not inserted" (and e.minibuffer (= e.minibuffer.return.text "(+ 1 1 (pasted)")))
  (key :ESCAPE)
  (check "Esc quits the minibuffer" (= nil e.minibuffer))
  (key :ESCAPE)
  (check "Esc again gives the keys back" (not box.focus)))

(local leaked (icollect [k (pairs _G)]
                (when (and (not (. before k)) (not (. named k)) (not (k:match "^SLASH_")))
                  k)))
(real-print (.. "globals leaked: " (if (= 0 (length leaked)) "none" (table.concat leaked ", "))))
(each [_ ok (ipairs results)]
  (when (not ok) (exit 1)))
(when (< 0 (length leaked)) (exit 1))
