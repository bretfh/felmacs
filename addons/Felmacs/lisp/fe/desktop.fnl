(import-macros {: defmodule} :fe.macros)
(local addon (require :fe.addon))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local fs (require :fe.fs))
(local view (require :fe.view))
(local window (require :fe.window))
(defmodule desktop :fe.desktop)

(fn minors [b]
  (icollect [name on (pairs b.minor)] (when on name)))

(fn desktop.save []
  (set addon.db.desktop
       {:current (and editor.current (not editor.current.minibuffer?) editor.current.name)
        :open (and view.frame (view.frame.frame:IsShown) true)
        :frame (view.geometry)
        :windows (window.save)
        :buffers (icollect [_ name (ipairs editor.order)]
                   (let [b (. editor.buffers name)]
                     (when (not= name "*Messages*")
                       {:name b.name :file b.file :namespace b.namespace :text b.text :point b.point :mark b.mark
                        :mode b.mode :minors (minors b) :modified b.modified
                        :read-only b.read-only})))}))

(fn restore [saved]
  (let [b (editor.create saved.name)
        disk (and saved.file (not saved.modified) (fs.read saved.file))]
    (set b.read-only false)
    (set b.text (or disk saved.text))
    (set b.file saved.file)
    (set b.namespace saved.namespace)
    (set b.point (math.min saved.point (length b.text)))
    (set b.mark saved.mark)
    (set b.undo [[]])
    (mode.set-major b saved.mode)
    (each [_ m (ipairs saved.minors)] (mode.minor b m true))
    (set b.modified saved.modified)
    (set b.read-only saved.read-only)
    (when (= saved.mode :dired)
      ((. (require :fe.dired) :restore) b))))

(fn desktop.restore []
  (let [d addon.db.desktop]
    (when d
      (each [_ saved (ipairs d.buffers)]
        (let [(ok err) (pcall restore saved)]
          (when (not ok) (editor.log (.. saved.name ": " (tostring err))))))
      (set editor.current (or (and d.current (editor.get d.current)) editor.current))
      (let [(ok err) (pcall window.restore d.windows)]
        (when (not ok) (editor.log (.. "windows: " (tostring err)))))
      (view.place d.frame)
      (when d.open (view.open nil)))))

desktop
