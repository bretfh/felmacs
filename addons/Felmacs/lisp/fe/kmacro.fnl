(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local keymap (require :fe.keymap))
(local editor (require :fe.editor))
(local hook (require :fe.hook))
(defmodule kmacro :fe.kmacro {:last nil :map (keymap.new)})

(hook.add :key :kmacro
          (fn [chord]
            (when (and editor.recording (not editor.executing))
              (table.insert editor.recording chord))))

(fn kmacro.start []
  (if editor.recording
      (editor.message "Already defining a keyboard macro")
      (do (set editor.recording [])
          (editor.message "Defining keyboard macro..."))))

(fn kmacro.finish [drop]
  (let [keys editor.recording]
    (set editor.recording nil)
    (for [_ 1 drop] (table.remove keys))
    (set kmacro.last keys)
    (editor.message (.. "Keyboard macro defined: " (table.concat keys " ")))))

(fn kmacro.call [n]
  (if (not kmacro.last)
      (editor.message "No keyboard macro defined")
      (if editor.executing
          (error "A keyboard macro cannot call itself" 0)
          (do (set editor.executing true)
              (let [(ok err) (pcall (fn []
                                      (for [_ 1 (math.max n 1)]
                                        (each [_ chord (ipairs kmacro.last)]
                                          (editor.key chord)))))]
                (set editor.executing false)
                (when (not ok) (error err 0)))))))

(fn repeat-with [key]
  (set editor.overriding
       {:keymap kmacro.map
        :default (fn [chord]
                   (when (= chord key)
                     (kmacro.call 1)
                     (repeat-with key)
                     true))}))

(defcommand kmacro-start-macro [b]
  "Start recording the keys you type as a keyboard macro."
  (kmacro.start))

(defcommand kmacro-end-macro [b]
  "Stop recording the keyboard macro."
  (if editor.recording (kmacro.finish 2) (editor.message "Not defining a keyboard macro")))

(defcommand kmacro-end-and-call-macro [b n]
  "Run the last keyboard macro, a count of times; then e runs it again. Ends a recording first."
  (when editor.recording (kmacro.finish 2))
  (kmacro.call n)
  (repeat-with "e"))

(defcommand kmacro-start-macro-or-insert-counter [b]
  "F3: start recording a keyboard macro."
  (kmacro.start))

(defcommand kmacro-end-or-call-macro [b n]
  "F4: stop recording, or run the last keyboard macro a count of times."
  (if editor.recording
      (kmacro.finish 1)
      (kmacro.call n)))

(defkeys editor.global
  "C-x (" :kmacro-start-macro "C-x )" :kmacro-end-macro "C-x e" :kmacro-end-and-call-macro
  "<f3>" :kmacro-start-macro-or-insert-counter "<f4>" :kmacro-end-or-call-macro)

kmacro
