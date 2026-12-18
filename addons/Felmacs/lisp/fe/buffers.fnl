(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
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

(define-major-mode buffer-menu
  {:parent :special
   :doc "Every buffer. RET or f goes to one, d flags it to close, s to save, u unflags, x does what is flagged, g refreshes."})

(fn buffers.render [b]
  (let [names (icollect [_ name (ipairs editor.order)] (when (not= name b.name) name))
        line (buffer.line-of b b.point)
        lines (doto (icollect [_ name (ipairs names)]
                      (let [x (. editor.buffers name)]
                        (string.format "%s%s %-24s %-14s %s" (or (. b.menu-flags name) " ")
                                       (if x.modified "*" " ") name x.mode (or x.file ""))))
                (table.insert 1 "   Buffer                   Mode           File"))]
    (set b.read-only false)
    (buffer.reset b (table.concat lines "\n"))
    (set b.read-only true)
    (set b.modified false)
    (set b.menu names)
    (buffer.goto b (or (buffer.line-offset b (math.min (math.max line 2) (length lines))) 0))))

(defcommand list-buffers [b]
  "List every buffer in a menu: RET goes to one, d and s flag it to close or save, x does it."
  (let [m (editor.create "*Buffer List*")]
    (set m.menu-flags {})
    (mode.set-major m :buffer-menu)
    (buffers.render m)
    (editor.switch m)))

(fn menu-entry [b]
  (. (or b.menu []) (- (buffer.line-of b b.point) 1)))

(fn menu-flag [b f]
  (let [name (menu-entry b)]
    (when name
      (tset b.menu-flags name f)
      (buffers.render b)
      (buffer.forward-line b 1))))

(defcommand Buffer-menu-select [b]
  "Go to the buffer on this line."
  (let [name (menu-entry b)]
    (when name (editor.switch (editor.get name)))))

(defcommand Buffer-menu-delete [b]
  "Flag the buffer on this line to be closed."
  (menu-flag b "D"))

(defcommand Buffer-menu-save [b]
  "Flag the buffer on this line to be saved."
  (menu-flag b "S"))

(defcommand Buffer-menu-unmark [b]
  "Remove the flag on this line."
  (menu-flag b nil))

(defcommand Buffer-menu-execute [b]
  "Save and close the flagged buffers."
  (each [name f (pairs b.menu-flags)]
    (let [x (editor.get name)]
      (when x
        (if (= f "S") (editor.save x)
            (= f "D") (editor.kill x)))))
  (set b.menu-flags {})
  (buffers.render b))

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

(defkeys (. mode.majors :buffer-menu :keymap)
  "RET" :Buffer-menu-select "f" :Buffer-menu-select "d" :Buffer-menu-delete
  "k" :Buffer-menu-delete "s" :Buffer-menu-save "u" :Buffer-menu-unmark
  "x" :Buffer-menu-execute "g" :revert-buffer "n" :next-line "p" :previous-line)

buffers
