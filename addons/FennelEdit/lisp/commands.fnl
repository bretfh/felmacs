(local (addon ns) ...)
(local {: buffer : keymap : mode : editor : fs} ns)

(fn def [name doc f] (editor.defcommand name f doc))

(def :self-insert "Insert the character typed."
  (fn [b char] (buffer.insert b char)))
(def :newline "Insert a line break." (fn [b] (buffer.insert b "\n")))
(def :indent "Insert two spaces." (fn [b] (buffer.insert b "  ")))
(def :forward-char "Move point one character forward." (fn [b] (buffer.goto b (+ b.point 1))))
(def :backward-char "Move point one character back." (fn [b] (buffer.goto b (- b.point 1))))
(def :next-line "Move to the next line, keeping the column." (fn [b] (buffer.forward-line b 1)))
(def :previous-line "Move to the previous line, keeping the column." (fn [b] (buffer.forward-line b -1)))
(def :scroll-up "Move a screen down." (fn [b] (buffer.forward-line b (or ns.rows 20))))
(def :scroll-down "Move a screen up." (fn [b] (buffer.forward-line b (- (or ns.rows 20)))))
(def :beginning-of-line "Move to the start of the line." (fn [b] (buffer.goto b (buffer.line-start b))))
(def :end-of-line "Move to the end of the line." (fn [b] (buffer.goto b (buffer.line-end b))))
(def :beginning-of-buffer "Move to the start of the buffer, leaving the mark where point was."
  (fn [b] (set b.mark b.point) (buffer.goto b 0)))
(def :end-of-buffer "Move to the end of the buffer, leaving the mark where point was."
  (fn [b] (set b.mark b.point) (buffer.goto b (buffer.size b))))
(def :forward-word "Move past the next word." (fn [b] (buffer.forward-word b)))
(def :backward-word "Move back over the previous word." (fn [b] (buffer.backward-word b)))
(def :delete-char "Delete the character after point."
  (fn [b] (buffer.delete-region b b.point (+ b.point 1))))
(def :delete-backward-char "Delete the character before point."
  (fn [b] (buffer.delete-region b (- b.point 1) b.point)))
(def :set-mark "Set the mark at point; the region runs from mark to point."
  (fn [b] (set b.mark b.point) (editor.message "Mark set")))
(def :exchange-point-and-mark "Swap point and mark."
  (fn [b] (when b.mark (let [m b.mark] (set b.mark b.point) (buffer.goto b m)))))

(fn kill [text append?]
  (if (and append? (< 0 (length editor.kill-ring)))
      (tset editor.kill-ring 1 (.. (. editor.kill-ring 1) text))
      (table.insert editor.kill-ring 1 text))
  (when (< 60 (length editor.kill-ring)) (table.remove editor.kill-ring)))

(def :kill-line "Kill to the end of the line, or the line break at its end. Repeated kills join."
  (fn [b]
    (let [e (buffer.line-end b)
          to (if (= e b.point) (math.min (+ e 1) (buffer.size b)) e)]
      (kill (buffer.delete-region b b.point to) (= editor.last-command :kill-line)))))
(def :kill-region "Kill the text between mark and point."
  (fn [b] (let [(from to) (buffer.region b)]
            (when from (kill (buffer.delete-region b from to)) (set b.mark nil)))))
(def :copy-region "Copy the region to the kill ring without deleting it."
  (fn [b] (let [(from to) (buffer.region b)]
            (when from (kill (b.text:sub (+ from 1) to)) (set b.mark nil)
                  (editor.message "Copied")))))
(def :yank "Insert the most recent kill."
  (fn [b] (let [text (. editor.kill-ring 1)]
            (when text (set b.mark b.point) (buffer.insert b text)))))
(def :undo "Undo the last change."
  (fn [b] (when (not (buffer.undo b)) (editor.message "No further undo information"))))
(def :keyboard-quit "Cancel: drop the mark, leave the minibuffer, forget a prefix."
  (fn [b] (set b.mark nil)
    (set editor.describing nil)
    (when b.minibuffer? (editor.exit-minibuffer))
    (editor.message "Quit")))

(def :save-buffer "Write the buffer to its file in the fs."
  (fn [b] (if b.file (editor.save b) (editor.message "Buffer has no file"))))
(def :find-file "Open a file from the fs, or a new one, in a buffer."
  (fn [b] (editor.read "Find file: "
                       (fn [path] (editor.switch (editor.visit (fs.normalize path))))
                       (fn [] (icollect [path (pairs ns.db.files)] path)))))
(def :switch-to-buffer "Switch to a buffer by name, creating it if needed."
  (fn [b] (editor.read "Switch to buffer: "
                       (fn [name] (editor.switch (or (editor.get name) (editor.create name))))
                       (fn [] editor.order))))
(def :list-buffers "Show every buffer with its mode and file."
  (fn [b] (editor.show "*Buffer List*"
                       (table.concat
                        (icollect [_ name (ipairs editor.order)]
                          (let [x (. editor.buffers name)]
                            (string.format "%s %-24s %-12s %s" (if x.modified "*" " ")
                                           name x.mode (or x.file ""))))
                        "\n"))))
(def :kill-buffer "Close the current buffer." (fn [b] (editor.kill b)))
(def :quit-window "Leave this buffer for the one before it." (fn [b] (editor.quit-window)))
(def :execute-extended-command "Run a command by name, with TAB completion."
  (fn [b] (editor.read "M-x "
                       (fn [name] (editor.run name))
                       (fn [] (icollect [name (pairs editor.commands)] name)))))

(fn eval-show [b code]
  (let [(ok value) (pcall ns.fennel.eval code (ns.options (or b.file b.name)) addon ns)]
    (editor.message (if ok (ns.fennel.view value) (.. "|cffff6060" (tostring value) "|r")))))

(fn sexp-before [b]
  (let [before (b.text:sub 1 b.point)]
    (if (before:match "[%)%]}]%s*$")
        (do
          (var depth 0)
          (var pos b.point)
          (var start nil)
          (while (and (not start) (< 0 pos))
            (let [c (b.text:sub pos pos)]
              (if (c:match "[%)%]}]") (set depth (+ depth 1))
                  (c:match "[%(%[{]") (set depth (- depth 1)))
              (if (and (= depth 0) (c:match "[%(%[{]"))
                  (set start pos)
                  (set pos (- pos 1)))))
          (b.text:sub (or start 1) b.point))
        (or (before:match "[^%s%(%)%[%]{}]+$") ""))))

(def :eval-buffer "Evaluate the whole buffer as Fennel; show the last value."
  (fn [b] (eval-show b b.text)))
(def :eval-last-sexp "Evaluate the expression before point; show its value."
  (fn [b] (eval-show b (sexp-before b))))
(def :reload-module "Save this file and reload it as a module, without reloading the UI."
  (fn [b] (let [name (and b.file (-> b.file (: :gsub "^/" "") (: :gsub "%.fnl$" "") (: :gsub "/" ".")))]
            (if (not name) (editor.message "Buffer has no file")
                (do (editor.save b)
                    (let [(ok err) (pcall ns.env.reload name)]
                      (editor.message (if ok (.. "Reloaded " name) (.. "|cffff6060" (tostring err) "|r")))))))))
(def :load-init "Run /init.fnl again."
  (fn [b] (let [(ok err) (pcall ns.run "/init.fnl")]
            (editor.message (if ok "Ran /init.fnl" (.. "|cffff6060" (tostring err) "|r"))))))
(def :reload-ui "Reload the whole WoW UI; this also writes the fs to disk."
  (fn [b] (ReloadUI)))

(fn complete [b]
  (when b.complete
    (let [all (b.complete)
          hits (icollect [_ c (ipairs all)]
                 (when (= b.text (c:sub 1 (length b.text))) c))]
      (table.sort hits)
      (if (= 1 (length hits))
          (do (set b.text (. hits 1)) (buffer.goto b (length b.text)))
          (< 1 (length hits))
          (do (var prefix (. hits 1))
              (each [_ h (ipairs hits)]
                (while (not= prefix (h:sub 1 (length prefix)))
                  (set prefix (prefix:sub 1 -2))))
              (set b.text prefix)
              (buffer.goto b (length prefix))
              (editor.message (table.concat hits "  ")))
          (editor.message "No match")))))

(mode.define-major :minibuffer {:doc "Reading an answer: RET accepts, TAB completes, C-g quits."})
(def :minibuffer-complete "Complete the minibuffer text; show the choices." complete)
(def :exit-minibuffer "Accept the minibuffer text." (fn [b] (editor.exit-minibuffer b.text)))
(keymap.bind (. mode.majors :minibuffer :keymap) "RET" :exit-minibuffer)
(keymap.bind (. mode.majors :minibuffer :keymap) "TAB" :minibuffer-complete)

(mode.define-major :special {:doc "Read-only buffers made by commands: q leaves."})
(keymap.bind (. mode.majors :special :keymap) "q" :quit-window)
(mode.define-major :help {:parent :special :doc "Help text: q leaves."})

(mode.define-major :prog {:doc "The base for programming modes."})
(mode.define-major :fennel {:parent :prog :doc "Editing Fennel: syntax colors, eval and module reload."})
(mode.auto "%.fnl$" :fennel)
(let [m (. mode.majors :fennel :keymap)]
  (keymap.bind m "C-c C-c" :eval-buffer)
  (keymap.bind m "C-c C-r" :reload-module))

(set editor.lossage (or editor.lossage []))
(def :view-lossage "Show the last keys pressed; * marks keys the input box handled."
  (fn [b] (editor.message (table.concat editor.lossage " "))))

(each [keys command (pairs {"C-f" :forward-char "<right>" :forward-char
                            "C-b" :backward-char "<left>" :backward-char
                            "C-n" :next-line "<down>" :next-line
                            "C-p" :previous-line "<up>" :previous-line
                            "M-v" :scroll-down
                            "<pagedown>" :scroll-up "<pageup>" :scroll-down
                            "C-a" :beginning-of-line "<home>" :beginning-of-line
                            "C-e" :end-of-line "<end>" :end-of-line
                            "M-f" :forward-word "M-b" :backward-word
                            "M-<" :beginning-of-buffer "M->" :end-of-buffer
                            "C-d" :delete-char "<delete>" :delete-char
                            "DEL" :delete-backward-char
                            "RET" :newline "TAB" :indent
                            "C-SPC" :set-mark "C-x C-x" :exchange-point-and-mark
                            "C-k" :kill-line "C-w" :kill-region "M-w" :copy-region
                            "C-y" :yank "C-/" :undo "C-_" :undo "C-x u" :undo
                            "C-g" :keyboard-quit
                            "C-x C-s" :save-buffer "C-x C-f" :find-file
                            "C-x b" :switch-to-buffer "C-x C-b" :list-buffers
                            "C-x k" :kill-buffer
                            "M-x" :execute-extended-command
                            "C-x C-e" :eval-last-sexp "C-h l" :view-lossage})]
  (keymap.bind editor.global keys command))
