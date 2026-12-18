(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local fs (require :fe.fs))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(defmodule files :fe.files)

(defcommand save-buffer [b]
  "Write the buffer to its file in the fs."
  (if b.file (editor.save b) (editor.message "Buffer has no file")))

(fn files.complete [text]
  (let [dir (or (text:match "^(.*/)") "/")]
    (icollect [_ name (ipairs (fs.list dir))] (.. dir name))))

(fn files.directory [b]
  (let [dir (and b b.dired-dir)]
    (if dir (if (= dir "/") dir (.. dir "/"))
        (or (and b b.file (b.file:match "^(.*/)")) "/"))))

(fn files.open [path]
  (let [name (fs.normalize path)]
    (if (or (= name "/") (path:match "/$") (. (fs.list name) 1))
        ((. (require :fe.dired) :open) name)
        (editor.switch (editor.visit name)))))

(defcommand find-file [b]
  "Visit a file or open a directory in Dired. TAB descends into a directory."
  (minibuffer.read "Find file: "
                   files.open
                   files.complete {:initial (files.directory b) :history :file}))

(defkeys editor.global
  "C-x C-s" :save-buffer
  "C-x C-f" :find-file)

files
