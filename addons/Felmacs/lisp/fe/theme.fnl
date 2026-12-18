(import-macros {: defmodule : defcommand : defcustom} :fe.macros)
(local custom (require :fe.custom))
(local editor (require :fe.editor))
(local minibuffer (require :fe.minibuffer))
(defmodule theme :fe.theme {:themes {}})

(fn theme.define [name faces]
  (tset theme.themes name faces))

(theme.define :fe-dark
  {:default "d8dee9" :background "121219f2" :border "40424f" :cursor "e6d980c0"
   :comment "7f8c98" :string "9ece6a" :keyword "ff9e64" :constant "bb9af7"
   :number "e0af68" :delimiter "6b7089" :region "4d598c99" :hl-line "ffffff0d"
   :show-paren "7aa2f766" :line-number "4c5066" :line-number-current "c0c4d6"
   :modeline "292b3d" :modeline-text "d9def2" :modeline-inactive "1a1b26"
   :modeline-inactive-text "7f8c98" :minibuffer-prompt "7aa2f7" :truncation "7f8c98"
   :isearch "e0af68aa" :lazy-highlight "7aa2f744" :completion "1e2030f2"
   :definition "82aaff" :call "82daca" :binding "c0caf5" :namespace "bb9af7"
   :ghost "818aa7" :completion-count "a1aaca" :completion-selected "f2c877"
   :error "ff6060" :warning "ffcc00"})

(theme.define :fe-light
  {:default "2e3440" :background "f5f5f0f2" :border "c0c4cc" :cursor "3060c0c0"
   :comment "8a8f98" :string "2e7d32" :keyword "b04a00" :constant "6a3fb0"
   :number "a0522d" :delimiter "9aa0aa" :region "a8c0f080" :hl-line "0000000d"
   :show-paren "3060c055" :line-number "b0b4bc" :line-number-current "40444c"
   :modeline "d8dce4" :modeline-text "2e3440" :modeline-inactive "eceef2"
   :modeline-inactive-text "8a8f98" :minibuffer-prompt "3060c0" :truncation "9aa0aa"
   :isearch "e0a040aa" :lazy-highlight "3060c033" :completion "ffffffee"
   :definition "155a99" :call "006d6a" :binding "435989" :namespace "7b3594"
   :ghost "788299" :completion-count "4e5a78" :completion-selected "9b4400"
   :error "c62828" :warning "b07000"})

(defcustom theme.name "fe-dark" "The color theme: a name in theme.themes." :type :string)

(fn theme.hex [face]
  (or (. theme.themes theme.name face)
      (. theme.themes :fe-dark face)
      (. theme.themes :fe-dark :default)))

(fn theme.rgba [face]
  (let [hex (theme.hex face)
        byte (fn [i] (/ (tonumber (hex:sub i (+ i 1)) 16) 255))]
    (values (byte 1) (byte 3) (byte 5) (if (< 6 (length hex)) (byte 7) 1))))

(fn theme.paint [face text]
  (.. "|cff" (: (theme.hex face) :sub 1 6) (pick-values 1 (text:gsub "|" "||")) "|r"))

(defcommand load-theme [b]
  "Switch the color theme; the choice is kept."
  (minibuffer.read "Load theme: "
                   (fn [name]
                     (if (. theme.themes name)
                         (do (custom.set "theme.name" name)
                             (editor.message (.. "Theme " name)))
                         (editor.message (.. "No theme " name))))
                   (fn [] (doto (icollect [name (pairs theme.themes)] name) table.sort))
                   {:require true}))

theme
