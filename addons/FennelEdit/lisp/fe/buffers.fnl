(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(defmodule buffers :fe.buffers)

(defcommand switch-to-buffer [b]
  "Switch to a buffer by name, creating it if needed."
  (minibuffer.read "Switch to buffer: "
                   (fn [name] (editor.switch (or (editor.get name) (editor.create name))))
                   (fn [] editor.order)
                   {:default (?. editor.previous :name) :history :buffer}))

(defcommand list-buffers [b]
  "Show every buffer with its mode and file."
  (editor.show "*Buffer List*"
               (table.concat
                (icollect [_ name (ipairs editor.order)]
                  (let [x (. editor.buffers name)]
                    (string.format "%s %-24s %-12s %s" (if x.modified "*" " ")
                                   name x.mode (or x.file ""))))
                "\n")))

(defcommand kill-buffer [b]
  "Close the current buffer."
  (editor.kill b))

(defcommand quit-window [b]
  "Leave this buffer for the one before it."
  (editor.quit-window))

(defkeys editor.global
  "C-x b" :switch-to-buffer
  "C-x C-b" :list-buffers
  "C-x k" :kill-buffer)

(defkeys (. mode.majors :special :keymap)
  "q" :quit-window)

buffers
