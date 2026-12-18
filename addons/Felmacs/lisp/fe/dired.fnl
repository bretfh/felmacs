(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local fs (require :fe.fs))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(defmodule dired :fe.dired)

(define-major-mode dired
  {:parent :special
   :doc "A directory of the fs. RET opens, d flags for deletion, u unflags, x deletes what is flagged, R renames or moves, C copies, + makes a directory, g refreshes, ^ goes up. s marks a shipped file you have not changed, c your copy of one; deleting a copy brings the shipped file back."})

(fn under [dir]
  (let [prefix (if (= dir "/") "/" (.. dir "/"))]
    (icollect [_ p (ipairs (fs.paths))]
      (when (= prefix (p:sub 1 (length prefix))) p))))

(fn kind [path]
  (if (path:match "/$") "d"
      (and (fs.shipped? path) (fs.mine? path)) "c"
      (fs.shipped? path) "s"
      "-"))

(fn render [b]
  (let [dir b.dired-dir
        names (fs.list dir)
        entries (icollect [_ name (ipairs names)]
                  (let [path (.. (if (= dir "/") "" dir) "/" name)]
                    {: name : path :flag (?. b.dired-flags path)}))
        lines [(.. "  " dir ":")]]
    (each [_ e (ipairs entries)]
      (table.insert lines (.. (if e.flag e.flag " ") " " (kind e.path) " " e.name)))
    (let [line (buffer.line-of b b.point)]
      (set b.read-only false)
      (buffer.reset b (table.concat lines "\n"))
      (set b.read-only true)
      (set b.modified false)
      (set b.dired-entries entries)
      (buffer.goto b (or (buffer.line-offset b (math.min (math.max line 2) (math.max 1 (length lines)))) 0))
      (buffer.goto b (math.min (+ b.point 4) (buffer.line-end b))))))

(fn dired.restore [b]
  ;; Older desktops saved only the name and a snapshot of the listing.
  (set b.dired-dir (assert (b.name:match "^%*dired (/.*)%*$")))
  (set b.dired-flags {})
  (render b))

(fn dired.open [dir]
  (let [dir (fs.normalize dir)
        dir (if (and (not= dir "/") (dir:match "/$")) (dir:sub 1 -2) dir)
        name (.. "*dired " dir "*")
        b (editor.create name)]
    (set b.dired-dir dir)
    (set b.dired-flags (or b.dired-flags {}))
    (mode.set-major b :dired)
    (set b.point 0)
    (render b)
    (editor.switch b)
    b))

(fn entry [b]
  (. (or b.dired-entries []) (- (buffer.line-of b b.point) 1)))

(fn step [b n]
  (buffer.forward-line b n)
  (buffer.goto b (math.min (+ (buffer.line-start b) 4) (buffer.line-end b))))

(defcommand dired [b]
  "Open a directory of the fs as a buffer."
  (minibuffer.read "Dired (directory): " dired.open
                   (. (require :fe.files) :complete)
                   {:initial ((. (require :fe.files) :directory) b) :history :file}))

(defcommand dired-find-file [b]
  "Open the file or directory on this line."
  (let [e (entry b)]
    (when e
      (if (e.name:match "/$")
          (dired.open e.path)
          (editor.switch (editor.visit e.path))))))

(defcommand dired-up-directory [b]
  "Go to the directory above this one."
  (dired.open (or (b.dired-dir:match "^(.+)/[^/]+$") "/")))

(fn flag [b f]
  (let [e (entry b)]
    (when e
      (tset b.dired-flags e.path f)
      (render b)
      (step b 1))))

(defcommand dired-flag-file-deletion [b]
  "Flag this line's file for deletion; x deletes."
  (flag b "D"))

(defcommand dired-unmark [b]
  "Remove the flag on this line."
  (flag b nil))

(fn delete-path [path]
  (if (path:match "/$")
      (each [_ p (ipairs (under (path:sub 1 -2)))]
        (when (fs.mine? p) (fs.delete p)))
      (fs.mine? path) (fs.delete path)
      (error (.. path " is shipped; there is nothing of yours to delete") 0)))

(defcommand dired-do-flagged-delete [b]
  "Delete the flagged files. Deleting your copy of a shipped file brings the shipped one back."
  (var n 0)
  (var refused nil)
  (each [path f (pairs b.dired-flags)]
    (when (= f "D")
      (let [(ok err) (pcall delete-path path)]
        (if ok (set n (+ n 1)) (set refused err)))
      (tset b.dired-flags path nil)))
  (render b)
  (editor.message (.. (string.format "Deleted %d" n) (if refused (.. "; " refused) ""))))

(fn move-or-copy [b verb keep?]
  (let [e (entry b)]
    (when e
      (minibuffer.read (.. verb " " e.path " to: ")
                       (fn [to]
                         (let [to (fs.normalize to)]
                           (if (e.name:match "/$")
                               (let [from (e.path:sub 1 -2)]
                                 (each [_ p (ipairs (under from))]
                                   (fs.write (.. to (p:sub (+ (length from) 1))) (fs.read p))
                                   (when (and (not keep?) (fs.mine? p)) (fs.delete p))))
                               (do (fs.write to (fs.read e.path))
                                   (when (and (not keep?) (fs.mine? e.path)) (fs.delete e.path))))
                           (render b)
                           (editor.message (.. verb " " e.path " to " to))))
                       nil {:initial e.path :history :file}))))

(defcommand dired-do-rename [b]
  "Rename or move this line's file or directory."
  (move-or-copy b "Rename" false))

(defcommand dired-do-copy [b]
  "Copy this line's file or directory."
  (move-or-copy b "Copy" true))

(defcommand dired-create-directory [b]
  "Make a directory here. The fs has no empty directories, so it holds an empty .keep file."
  (minibuffer.read "Create directory: "
                   (fn [name]
                     (fs.write (.. (if (= b.dired-dir "/") "" b.dired-dir) "/" name "/.keep") "")
                     (render b))
                   nil {}))

(fn reread [b text]
  (buffer.reset b text)
  (set b.undo [[]])
  (set b.modified false))

(defcommand stash-and-revert [b]
  "Keep unsaved edits in a separate buffer and reread the file without writing it."
  (let [text (and b.file (fs.read b.file))]
    (if (not text) (editor.message "No file to reread")
        (not b.modified) (editor.run :revert-buffer)
        (let [base (.. "*edits " b.file "*")]
          (var name base)
          (var n 1)
          (while (editor.get name)
            (set n (+ n 1))
            (set name (.. base "<" n ">")))
          (let [copy (editor.create name b.text)]
            (mode.set-major copy b.mode)
            (set copy.point b.point)
            (set copy.mark b.mark)
            (set copy.namespace b.namespace)
            (set copy.undo b.undo)
            (set copy.modified true)
            (reread b text)
            (editor.message (.. "Kept edits in " name " (C-x b)")))))))

(defcommand revert-buffer [b]
  "Read the buffer again: a directory from the fs, or a file from disk when you have no changes."
  (if b.dired-dir
      (render b)
      b.menu
      ((. (require :fe.buffers) :render) b)
      b.menu-packages
      ((. (require :fe.package) :render) b)
      (and b.file b.modified)
      (editor.message "Unsaved changes. M-x stash-and-revert keeps a copy.")
      b.file
      (do (reread b (or (fs.read b.file) ""))
          (editor.message (.. "Reverted " b.file)))
      (editor.message "Nothing to revert")))

(defcommand dired-next-line [b n]
  "Move to the next file."
  (step b n))

(defcommand dired-previous-line [b n]
  "Move to the previous file."
  (step b (- n)))

(defkeys (. mode.majors :dired :keymap)
  "RET" :dired-find-file "f" :dired-find-file "^" :dired-up-directory
  "d" :dired-flag-file-deletion "u" :dired-unmark "x" :dired-do-flagged-delete
  "R" :dired-do-rename "C" :dired-do-copy "+" :dired-create-directory
  "g" :revert-buffer "n" :dired-next-line "p" :dired-previous-line
  "SPC" :dired-next-line "DEL" :dired-previous-line)

(defkeys editor.global
  "C-x d" :dired)

dired
