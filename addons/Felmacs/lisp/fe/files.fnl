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
  (let [dir (and b b.file (b.file:match "^(.*/)"))]
    (or dir "/")))

(defcommand find-file [b]
  "Open a file from the fs, or a new one, in a buffer. Completion goes a directory at a time."
  (minibuffer.read "Find file: "
                   (fn [path] (editor.switch (editor.visit (fs.normalize path))))
                   files.complete {:initial (files.directory b) :history :file}))

(defkeys editor.global
  "C-x C-s" :save-buffer
  "C-x C-f" :find-file)

files
