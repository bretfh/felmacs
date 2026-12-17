(local (addon ns) ...)
(local {: editor : mode} ns)
(local desktop (or ns.desktop {}))
(set ns.desktop desktop)

(fn minors [b]
  (icollect [name on (pairs b.minor)] (when on name)))

(fn desktop.save []
  (set ns.db.desktop
       {:current (and editor.current (not editor.current.minibuffer?) editor.current.name)
        :open (and ns.window (ns.window.frame:IsShown) true)
        :buffers (icollect [_ name (ipairs editor.order)]
                   (let [b (. editor.buffers name)]
                     {:name b.name :file b.file :text b.text :point b.point :mark b.mark
                      :mode b.mode :minors (minors b) :modified b.modified
                      :read-only b.read-only}))}))

(fn restore [saved]
  (let [b (editor.create saved.name)
        disk (and saved.file (not saved.modified) (ns.fs.read saved.file))]
    (set b.read-only false)
    (set b.text (or disk saved.text))
    (set b.file saved.file)
    (set b.point (math.min saved.point (length b.text)))
    (set b.mark saved.mark)
    (set b.undo [])
    (mode.set-major b saved.mode)
    (each [_ m (ipairs saved.minors)] (mode.minor b m true))
    (set b.modified saved.modified)
    (set b.read-only saved.read-only)))

(fn desktop.restore []
  (let [d ns.db.desktop]
    (when d
      (each [_ saved (ipairs d.buffers)]
        (let [(ok err) (pcall restore saved)]
          (when (not ok) (ns.say (.. "|cffff6060" saved.name ": " (tostring err) "|r")))))
      (set editor.current (or (and d.current (editor.get d.current)) editor.current))
      (when d.open (ns.open nil)))))
