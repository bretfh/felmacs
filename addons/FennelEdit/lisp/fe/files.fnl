(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local fs (require :fe.fs))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(defmodule files :fe.files)

(defcommand save-buffer [b]
  "Write the buffer to its file in the fs."
  (if b.file (editor.save b) (editor.message "Buffer has no file")))

(defcommand find-file [b]
  "Open a file from the fs, or a new one, in a buffer."
  (minibuffer.read "Find file: "
                   (fn [path] (editor.switch (editor.visit (fs.normalize path))))
                   fs.paths))

(defkeys editor.global
  "C-x C-s" :save-buffer
  "C-x C-f" :find-file)

files
