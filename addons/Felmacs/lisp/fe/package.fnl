(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local addon (require :fe.addon))
(local load (require :fe.load))
(local buffer (require :fe.buffer))
(local keymap (require :fe.keymap))
(local mode (require :fe.mode))
(local fs (require :fe.fs))
(local editor (require :fe.editor))
(local command (require :fe.command))
(defmodule package :fe.package {:contexts {} :failed {} :hooks {} :frames {}})

(set package.core-version "0.4.0")
(set addon.registered (or addon.registered {}))
(set addon.db.packages (or addon.db.packages {}))

(fn package.names []
  (doto (icollect [name (pairs addon.registered)] name) table.sort))

(fn package.active? [name] (not= nil (. package.contexts name)))

(fn package.wanted? [name] (not= false (. addon.db.packages name)))

(fn package.files [name]
  (let [prefix (.. "/pkg/" name "/")]
    (icollect [_ p (ipairs (fs.paths))]
      (when (= prefix (p:sub 1 (length prefix))) p))))

(fn package.edited [name]
  (icollect [_ p (ipairs (package.files name))] (when (fs.mine? p) p)))

(fn numbers [v]
  (icollect [n (string.gmatch (tostring v) "%d+")] (tonumber n)))

(fn package.version<= [want have]
  (let [w (numbers want)
        h (numbers have)]
    (var answer true)
    (var decided false)
    (for [i 1 (math.max (length w) (length h))]
      (when (not decided)
        (let [a (or (. w i) 0)
              b (or (. h i) 0)]
          (when (not= a b)
            (set decided true)
            (set answer (< a b))))))
    answer))

(fn package.version [name]
  (if (= name "fe") package.core-version
      (?. addon.registered name :manifest :version)))

(fn slash-key [name command]
  (pick-values 1 (: (.. "FELMACS_" name "_" command) :gsub "[^%w_]" "_")))

(fn make-context [name]
  (let [ctx {: name :events {} :slashes {} :hooked [] :frames [] :teardown []}
        events-key (.. name "/events")]
    (fn ctx.frame [self key ?kind ?parent ?template]
      (let [k (.. name "/" key)
            f (or (. package.frames k)
                  (let [f (CreateFrame (or ?kind :Frame) nil (or ?parent UIParent) ?template)]
                    (tset package.frames k f)
                    f))]
        (table.insert ctx.frames f)
        (f:Show)
        f))
    (fn ctx.on [self event f]
      (let [frame (or (. package.frames events-key)
                      (let [fr (CreateFrame :Frame)]
                        (tset package.frames events-key fr)
                        fr))]
        (when (not (. ctx.events event))
          (tset ctx.events event [])
          (frame:RegisterEvent event))
        (table.insert (. ctx.events event) f)
        (frame:SetScript :OnEvent
                         (fn [_ ev ...]
                           (let [live (. package.contexts name)]
                             (each [_ h (ipairs (or (and live (. live.events ev)) []))]
                               (let [(ok err) (pcall h ...)]
                                 (when (not ok) (editor.log (.. name " " ev ": " (tostring err)))))))))))
    (fn ctx.slash [self command f]
      (let [key (slash-key name command)]
        (tset ctx.slashes command f)
        (tset _G (.. "SLASH_" key "1") command)
        (tset SlashCmdList key
              (fn [msg]
                (let [live (. package.contexts name)
                      h (and live (. live.slashes command))]
                  (if h
                      (let [(ok err) (pcall h msg)]
                        (when (not ok) (print (.. "|cffff6060" command ": " (tostring err) "|r"))))
                      (print (.. command " belongs to package " name ", which is not active"))))))))
    (fn ctx.timer [self seconds f ?repeat]
      (let [handle (if ?repeat (C_Timer.NewTicker seconds f) (C_Timer.NewTimer seconds f))]
        (table.insert ctx.teardown (fn [] (handle:Cancel)))
        handle))
    (fn ctx.hook [self fn-name f]
      (let [entry (or (. package.hooks fn-name)
                      (let [e {:handlers {}}]
                        (hooksecurefunc fn-name (fn [...]
                                                 (each [_ h (pairs e.handlers)]
                                                   (pcall h ...))))
                        (tset package.hooks fn-name e)
                        e))]
        (tset entry.handlers name f)
        (table.insert ctx.hooked fn-name)
        (table.insert ctx.teardown (fn [] (tset entry.handlers name nil)))))
    (fn ctx.bind [self map keys command]
      (keymap.bind map keys command)
      (table.insert ctx.teardown (fn [] (keymap.bind map keys nil))))
    ctx))

(fn package.context [name]
  (or (. package.contexts name) (error (.. "package " name " is not being loaded") 2)))

(fn package.teardown [name]
  (let [ctx (. package.contexts name)]
    (when ctx
      ((. (require :fe.ns) :detach) name)
      (for [i (length ctx.teardown) 1 -1]
        (pcall (. ctx.teardown i)))
      (let [events (. package.frames (.. name "/events"))]
        (when events (events:UnregisterAllEvents)))
      (each [_ f (ipairs ctx.frames)]
        (f:Hide)
        (f:UnregisterAllEvents))
      (tset package.contexts name nil)
      (each [cname c (pairs command.commands)]
        (when (= c.owner name) (tset command.commands cname nil)))
      (let [prefix (.. name ".")]
        (each [m (pairs load.modules)]
          (when (or (= m name) (= prefix (m:sub 1 (length prefix))))
            (tset load.modules m nil)))))))

(fn package.activate [name ?seen]
  (if (package.active? name)
      true
      (let [reg (assert (. addon.registered name) (.. "no package " name))
            seen (or ?seen {})]
        (when (. seen name) (error (.. "packages require each other: " name) 0))
        (tset seen name true)
        (each [_ [dep want] (ipairs (or reg.manifest.requires []))]
          (when (and (not= dep "fe") (. addon.registered dep))
            (package.activate dep seen))
          (let [have (package.version dep)]
            (when (not (and have (package.version<= want have)))
              (error (string.format "%s needs %s %s; there is %s" name dep want (or have "none")) 0))))
        (tset package.contexts name (make-context name))
        (set command.owner name)
        (let [(ok err) (pcall load.require (or reg.manifest.main (.. name ".init")))]
          (set command.owner nil)
          (if ok
              (do (tset package.failed name nil) true)
              (do (package.teardown name)
                  (tset package.failed name (tostring err))
                  (error err 0)))))))

(fn package.reload [name]
  (package.teardown name)
  (package.activate name))

(fn report [name err]
  (editor.log (.. "package " name ": " (tostring err)))
  (print (.. "|cffff6060Felmacs package " name ": " (tostring err) "|r")))

(fn package.try [name]
  (let [(ok err) (pcall package.activate name)]
    (when (not ok)
      (tset package.failed name (tostring err))
      (report name err))
    ok))

(fn package.start []
  (each [_ name (ipairs (package.names))]
    (when (and (package.wanted? name) (not (package.active? name)))
      (package.try name))))

(define-major-mode package-menu
  {:parent :special
   :doc "Your packages. RET describes one, i activates, d deactivates, r reloads, f opens its files, D drops your edits to it, g refreshes. Installing is outside the game: git, dots, or an addon manager."})

(fn status [name]
  (.. (if (package.active? name) "active"
          (. package.failed name) "failed"
          "inactive")
      (if (< 0 (length (package.edited name))) ", edited" "")))

(fn package.render [b]
  (let [names (package.names)
        line (buffer.line-of b b.point)
        lines (doto (icollect [_ name (ipairs names)]
                      (let [m (. addon.registered name :manifest)]
                        (string.format "  %-18s %-9s %-18s %s" name (or m.version "?") (status name)
                                       (or m.description ""))))
                (table.insert 1 (string.format "  %-18s %-9s %-18s %s" "Package" "Version" "Status" "Description")))]
    (set b.read-only false)
    (buffer.reset b (table.concat lines "\n"))
    (set b.read-only true)
    (set b.modified false)
    (set b.menu-packages names)
    (buffer.goto b (or (buffer.line-offset b (math.min (math.max line 2) (length lines))) 0))))

(fn at-line [b]
  (. (or b.menu-packages []) (- (buffer.line-of b b.point) 1)))

(fn act [b f]
  (let [name (at-line b)]
    (when name
      (let [(ok err) (pcall f name)]
        (if ok nil (editor.message (.. name ": " (tostring err)))))
      (package.render b))))

(defcommand list-packages [b]
  "List your packages: active ones, inactive ones, and any that failed to load."
  (let [m (editor.create "*Packages*")]
    (mode.set-major m :package-menu)
    (package.render m)
    (editor.switch m)))

(fn package.describe [name]
  (let [reg (. addon.registered name)
        m reg.manifest
        ctx (. package.contexts name)
        lines [(.. name " " (or m.version "") " is " (status name) ".")
               ""
               (or m.description "No description.")
               ""
               (.. "Requires: " (if (< 0 (length (or m.requires [])))
                                   (table.concat (icollect [_ [d v] (ipairs m.requires)] (.. d " " v)) ", ")
                                   "nothing"))
               (.. "Main module: " (or m.main (.. name ".init")))]]
    (when (. package.failed name) (table.insert lines (.. "Failed: " (. package.failed name))))
    (when ctx
      (table.insert lines "")
      (let [spaces (require :fe.ns)
            events (collect [key (pairs ctx.events)] key true)
            slashes (collect [key (pairs ctx.slashes)] key true)
            hooks (icollect [_ k (ipairs ctx.hooked)] k)]
        (var frames (length ctx.frames))
        (each [_ n (pairs spaces.spaces)]
          (when (= n.owner name)
            (table.insert lines (.. "Namespace: " n.name))
            (each [_ d (pairs n.defs)]
              (when d.stop
                (case d.kind
                  :event (tset events d.spec true)
                  :signal (each [_ ev (ipairs d.spec)] (tset events ev true))
                  :slash (tset slashes d.spec true)
                  :hook (table.insert hooks d.spec)
                  :view (set frames (+ frames 1))
                  _ nil)))))
        (fn keys [items] (table.concat (doto (icollect [k (pairs items)] k) table.sort) " "))
        (table.insert lines (.. "Events: " (keys events)))
        (table.insert lines (.. "Slash commands: " (keys slashes)))
        (table.insert lines (.. "Hooks: " (table.concat hooks " ")))
        (table.insert lines (.. "Frames: " frames))))
    (table.insert lines "")
    (table.insert lines "Files (* your edits):")
    (each [_ p (ipairs (package.files name))]
      (table.insert lines (.. (if (fs.mine? p) "  * " "    ") p)))
    (editor.show "*Help*" (table.concat lines "\n"))))

(defcommand package-menu-describe [b]
  "Describe the package on this line: manifest, what it registered, its files."
  (let [name (at-line b)]
    (when name (package.describe name))))

(defcommand package-menu-activate [b]
  "Activate the package on this line, now and at every login."
  (act b (fn [name] (tset addon.db.packages name true) (package.activate name))))

(defcommand package-menu-deactivate [b]
  "Deactivate the package on this line: unload it and undo what it registered. It stays off at login."
  (act b (fn [name] (tset addon.db.packages name false) (package.teardown name))))

(defcommand package-menu-reload [b]
  "Reload the package on this line: undo what it registered and load it again."
  (act b package.reload))

(defcommand package-menu-files [b]
  "Open the package's files in dired."
  (let [name (at-line b)]
    (when name ((. (require :fe.dired) :open) (.. "/pkg/" name)))))

(defcommand package-menu-drop-edits [b]
  "Delete your edits to the package's files, going back to the shipped ones, and reload it."
  (act b (fn [name]
           (each [_ p (ipairs (package.edited name))] (fs.delete p))
           (when (package.active? name) (package.reload name)))))

(defcommand reload-package [b]
  "Reload a package: undo what it registered and load it again."
  ((. (require :fe.minibuffer) :read) "Reload package: "
   (fn [name] (package.reload name) (editor.message (.. "Reloaded package " name)))
   package.names {:require true}))

(defkeys (. mode.majors :package-menu :keymap)
  "RET" :package-menu-describe "i" :package-menu-activate "d" :package-menu-deactivate
  "r" :package-menu-reload "f" :package-menu-files "D" :package-menu-drop-edits
  "g" :revert-buffer "n" :next-line "p" :previous-line)

package
