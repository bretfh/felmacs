(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local mode (require :fe.mode))
(local buffer (require :fe.buffer))
(local editor (require :fe.editor))
(local grid (require :fe.grid))
(defmodule notes :fe.notes)

(fn paint [b from to]
  (collect [i text (ipairs (fcollect [i from (math.min to (buffer.line-count b))] (buffer.line-text b i)))]
    (let [face (if (text:match "^%*+%s") :definition
                   (text:match "^%s*%- %[[xX]%]") :comment
                   (text:match "^%s*%- %[%s%]") :string
                   :default)]
      (values (+ from i -1) [[face text]]))))

(define-major-mode notes
  {:parent :fundamental :font-lock paint
   :doc "Plain notes. * starts a heading. C-c C-c toggles a task, C-c C-l lists pending tasks, C-x C-s saves."})
(mode.auto "%.notes$" :notes)

(defcommand notes [b]
  "Visit the shared /plans.notes file."
  (editor.switch (editor.visit "/plans.notes"))
  (editor.message "C-c C-c toggle task   C-c C-l pending tasks   C-x C-s save"))

(defcommand notes-toggle [b]
  "Turn this line into a task, or toggle its check mark."
  (let [line (buffer.line-text b (buffer.line-of b b.point))
        at (+ (buffer.line-start b) (length (line:match "^%s*")))
        mark (line:match "^%s*%- %[([ xX])%]")]
    (if mark
        (let [point b.point]
          (buffer.delete-region b (+ at 3) (+ at 4))
          (buffer.insert-at b (+ at 3) (if (= mark " ") "x" " "))
          (buffer.goto b point))
        (buffer.insert-at b at "- [ ] "))))

(defcommand notes-pending [b]
  "List unchecked tasks in this file. RET jumps to the selected task."
  (grid.open "*Tasks*"
    {:source (fn []
               (fcollect [i 1 (buffer.line-count b)]
                 (let [name (: (buffer.line-text b i) :match "^%s*%- %[%s%]%s*(.*)")]
                   (when name {:line i : name}))))
     :columns [["Line" :line] ["Task" :name]]
     :open (fn [row]
             (editor.switch b)
             (buffer.goto b (or (buffer.line-offset b row.line) 0)))}))

(defkeys (. mode.majors :notes :keymap) "C-c C-c" :notes-toggle "C-c C-l" :notes-pending)
notes
