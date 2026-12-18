(fn [{: check : req : printed? : fire : addon : hooked}]
  (local e (req :fe.editor))
  (local fs (req :fe.fs))
  (local package (req :fe.package))
  (local command (req :fe.command))
  (local buffer (req :fe.buffer))
  (check "a package addon registers and is active after login" (package.active? "hello"))
  (check "its files are in the fs under /pkg, shipped" (fs.shipped? "/pkg/hello/init.fnl"))
  (SlashCmdList.FELMACS_hello__hello "Bob")
  (check "its slash command works" (printed? "Hello, Bob!"))
  (local hello (req :hello.init))
  (fire :PLAYER_TARGET_CHANGED)
  (check "target changes are quiet by default"
         (and (= 1 hello.greeted) (not (printed? "Hello, Target!"))))
  (let [previous e.current
        b (e.visit "/pkg/hello/init.fnl")]
    (e.switch b)
    (fn evaluate-setting [value]
      (let [form (.. "(def greet-targets " value ")")
            text (b.text:gsub "%(def greet%-targets %a+%)" form)
            (_ end-pos) (text:find form 1 true)]
        (buffer.reset b text)
        (buffer.goto b end-pos)
        (e.keys-in "C-x C-e")
        (fire :PLAYER_TARGET_CHANGED)))
    (evaluate-setting "true")
    (check "evaluating the setting enables target greetings" (printed? "Hello, Target!"))
    (evaluate-setting "false")
    (check "reevaluating false stops target greetings" (= 2 hello.greeted))
    (e.switch previous)
    (e.kill b))
  (local badge (. package.frames "hello/badge"))
  (e.keys-in "C-c b")
  (check "its key runs its command" (and (badge:IsShown) (e.echo:find "Greeted 2")))
  (package.reload "hello")
  (check "a reload keeps its module state and reuses its frame"
         (and (= hello (req :hello.init)) (= hello.greeted 2) (= badge (. package.frames "hello/badge"))))
  (let [before hello.greeted]
    (set hello.greet-targets true)
    (fire :PLAYER_TARGET_CHANGED)
    (check "and does not double its event handlers" (= hello.greeted (+ before 1))))

  (e.keys-in "M-x l i s t - p a c TAB RET")
  (let [m e.current]
    (check "list-packages lists them" (and (= m.name "*Packages*") (m.text:find "hello%s+0.1.0%s+active")))
    (e.keys-in "M-< n d")
    (check "d deactivates"
           (and (not (package.active? "hello")) (= false addon.db.packages.hello)
                (m.text:find "hello%s+0.1.0%s+inactive")))
    (SlashCmdList.FELMACS_hello__hello "Ann")
    (check "a deactivated package's slash command says so" (printed? "/hello belongs to package hello, which is not active"))
    (check "its commands and keys are gone" (and (= nil (command.get :hello-badge)) (not (badge:IsShown))))
    (let [before hello.greeted]
      (fire :PLAYER_TARGET_CHANGED)
      (check "and its events stop" (= hello.greeted before)))
    (e.keys-in "i")
    (check "i activates it again" (and (package.active? "hello") (= true addon.db.packages.hello)))
    (fs.write "/pkg/hello/init.fnl"
              (pick-values 1 (: (fs.read "/pkg/hello/init.fnl") :gsub "\"Hello, \"" "\"Howdy, \"")))
    (e.keys-in "r")
    (SlashCmdList.FELMACS_hello__hello "Cy")
    (check "your edit to a package file wins after r" (printed? "Howdy, Cy!"))
    (check "and the menu says it is edited" (m.text:find "active, edited"))
    (e.keys-in "D")
    (SlashCmdList.FELMACS_hello__hello "Di")
    (check "D drops your edits" (and (printed? "Hello, Di!") (not (fs.mine? "/pkg/hello/init.fnl"))))
    (e.keys-in "RET")
    (check "RET describes a package"
           (and (e.current.text:find "hello 0.1.0 is active") (e.current.text:find "Slash commands: /hello")
                (e.current.text:find "Events: PLAYER_TARGET_CHANGED"))))
  (e.keys-in "q")

  (Felmacs.register {:name "a" :version "1.2.0"} {"/pkg/a/init.fnl" "{:loaded true}"}
                       {"a.init" (fn [] (table.insert _G.order :a) {:loaded true})})
  (set _G.order [])
  (package.teardown "a")
  (Felmacs.register {:name "b" :version "1.0" :requires [["fe" "0.4"] ["a" "1.1"]]}
                       {"/pkg/b/init.fnl" "{}"} {"b.init" (fn [] (table.insert _G.order :b) {})})
  (check "a package's dependencies load first" (and (= (. _G.order 1) :a) (= (. _G.order 2) :b)))
  (Felmacs.register {:name "c" :version "1.0" :requires [["fe" "9.0"]]}
                       {"/pkg/c/init.fnl" "{}"} {"c.init" (fn [] {})})
  (check "a version it cannot have fails, with a reason"
         (and (not (package.active? "c")) (: (. package.failed "c") :find "needs fe 9.0")))
  (set _G.order nil))
