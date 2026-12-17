(import-macros {: defmodule} :fe.macros)
(local addon (require :fe.addon))
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local hook (require :fe.hook))
(defmodule view :fe.view)

(local font (.. "Interface\\AddOns\\" addon.name "\\fonts\\DejaVuSansMono.ttf"))
(local size 13)
(local line-height 16)
(local pad 10)

(local names {:ENTER "RET" :TAB "TAB" :BACKSPACE "DEL" :DELETE "<delete>" :SPACE "SPC"
              :LEFT "<left>" :RIGHT "<right>" :UP "<up>" :DOWN "<down>"
              :HOME "<home>" :END "<end>" :PAGEUP "<pageup>" :PAGEDOWN "<pagedown>"
              :ESCAPE "ESC"})

(local modifier-keys {:LCTRL true :RCTRL true :LSHIFT true :RSHIFT true
                      :LALT true :RALT true :LMETA true :RMETA true})

(local shifted {"," "<" "." ">" "/" "?" ";" ":" "'" "\"" "[" "{" "]" "}" "\\" "|"
                "-" "_" "=" "+" "`" "~" "1" "!" "2" "@" "3" "#" "4" "$" "5" "%"
                "6" "^" "7" "&" "8" "*" "9" "(" "0" ")"})

(fn view.chord [key ctrl alt shift]
  (let [named (. names key)
        letter (key:match "^%a$")
        base (or named
                 (and letter (key:lower))
                 (and shift (. shifted key))
                 key)
        s (if (and shift (or named (and letter (or ctrl alt)))) "S-" "")]
    (.. (if ctrl "C-" "") (if alt "M-" "") s base)))

(fn chord [key]
  (view.chord key (IsControlKeyDown) (IsAltKeyDown) (IsShiftKeyDown)))

(fn note [c] (editor.note (.. c "*")))

(fn shown [] (or (and editor.minibuffer editor.minibuffer.return) editor.current))

(fn texture [parent layer r g b a]
  (let [t (parent:CreateTexture nil layer)]
    (t:SetColorTexture r g b a)
    t))

(fn rows [w]
  (math.max 1 (math.floor (/ (- (w.frame:GetHeight) (* 2 pad) 40) line-height))))

(fn ensure-rows [w]
  (let [n (rows w)]
    (for [i (+ (length w.lines) 1) n]
      (let [fs (w.frame:CreateFontString nil :OVERLAY)
            hl (texture w.frame :ARTWORK 0.3 0.35 0.55 0.6)]
        (fs:SetFont font size "")
        (fs:SetJustifyH :LEFT)
        (fs:SetPoint :TOPLEFT pad (- (- pad) (* (- i 1) line-height)))
        (fs:SetPoint :RIGHT (- pad) 0)
        (fs:SetWordWrap false)
        (tset w.lines i fs)
        (tset w.regions i hl)))
    (each [i fs (ipairs w.lines)]
      (if (<= i n) (fs:Show) (do (fs:Hide) (: (. w.regions i) :Hide))))
    (set editor.rows n)
    n))

(fn x-of [w col] (+ pad (* col w.char-width)))
(fn y-of [row] (- (- pad) (* (- row 1) line-height)))

(fn render []
  (let [w view.window
        b (shown)]
    (when (and w b (w.frame:IsShown))
      (let [n (ensure-rows w)
            (line col) (buffer.line-col b)
            top (let [t (or b.top 1)]
                  (if (< line t) line
                      (<= (+ t n) line) (+ (- line n) 1)
                      t))
            font-lock (mode.inherited b.mode :font-lock)
            painted (if font-lock (font-lock b top (+ top n -1)) {})
            (from to) (buffer.region b)]
        (set b.top top)
        (for [row 1 n]
          (let [i (+ top row -1)
                text (buffer.line-text b i)
                offset (buffer.line-offset b i)
                fs (. w.lines row)
                hl (. w.regions row)]
            (fs:SetText (if (not text) ""
                            (or (. painted i) (.. "|cffd8dee9" (pick-values 1 (text:gsub "|" "||")) "|r"))))
            (if (and from text (< from (+ offset (length text) 1)) (< offset to))
                (let [a (math.max 0 (- from offset))
                      z (math.min (+ (length text) 1) (- to offset))]
                  (hl:ClearAllPoints)
                  (hl:SetPoint :TOPLEFT (x-of w a) (y-of row))
                  (hl:SetSize (math.max 2 (* (- z a) w.char-width)) line-height)
                  (hl:Show))
                (hl:Hide))))
        (w.cursor:ClearAllPoints)
        (w.cursor:SetPoint :TOPLEFT (x-of w col) (y-of (+ (- line top) 1)))
        (w.cursor:SetAlpha (if (w.input:HasFocus) 0.75 0.3))
        (w.mode:SetText (string.format " %s %s   (%s%s)   L%d C%d   %s"
                                       (if b.read-only "%%" (if b.modified "**" "--"))
                                       b.name b.mode
                                       (table.concat (icollect [m on (pairs b.minor)] (when on (.. " " m))))
                                       line col
                                       (if (w.input:HasFocus) "" "click to type")))
        (w.echo:SetText (let [m editor.minibuffer]
                          (if m (.. m.prompt (m.text:gsub "|" "||") "|cffffff00_|r")
                              (pick-values 1 (editor.echo:gsub "\n" " ")))))))))

(fn on-key [self key]
  (when (not (. modifier-keys key))
    (let [c (chord key)
          typed? (and (= 1 (length c)) (not= key :SPACE))]
      (if typed? nil
          (and (not editor.prefix) (not editor.minibuffer) (not editor.describing)
               (not (c:match "^[CM]%-")) (not (. names key)))
          nil
          (= c "C-v") (note c)
          (= c "ESC")
          (if (or editor.prefix editor.minibuffer editor.describing)
              (do (set editor.prefix nil) (set editor.keys []) (editor.key "C-g"))
              (self:ClearFocus))
          (do (set view.window.handled true)
              (C_Timer.After 0 (fn [] (set view.window.handled false)))
              (editor.key c)))
      (render))))

(fn on-text [self user]
  (let [text (self:GetText)]
    (when (not= text "")
      (self:SetText "")
      (when (and user (not view.window.handled))
        (if (= 1 (length text))
            (editor.key (if (= text " ") "SPC" text))
            (let [b editor.current]
              (buffer.boundary b)
              (if b.minibuffer?
                  (buffer.insert b (text:gsub "\n" " "))
                  (buffer.insert b text))))))
    (render)))

(set view.render render)
(set view.on-key on-key)
(set view.on-text on-text)

(fn make-window []
  (let [frame (CreateFrame :Frame "FennelEditWindow" UIParent "BackdropTemplate")
        input (CreateFrame :EditBox "FennelEditInput" frame)
        measure (frame:CreateFontString nil :OVERLAY)
        modebar (texture frame :BACKGROUND 0.16 0.17 0.24 1)
        mode (frame:CreateFontString nil :OVERLAY)
        echo (frame:CreateFontString nil :OVERLAY)
        cursor (texture frame :OVERLAY 0.9 0.85 0.5 0.75)]
    (frame:SetSize 720 480)
    (frame:SetPoint :CENTER)
    (frame:SetBackdrop {:bgFile "Interface\\Buttons\\WHITE8x8"
                        :edgeFile "Interface\\Buttons\\WHITE8x8" :edgeSize 1})
    (frame:SetBackdropColor 0.07 0.07 0.1 0.95)
    (frame:SetBackdropBorderColor 0.25 0.26 0.33 1)
    (frame:SetMovable true)
    (frame:SetResizable true)
    (frame:EnableMouse true)
    (frame:RegisterForDrag :LeftButton)
    (frame:SetScript :OnDragStart (fn [self] (self:StartMoving)))
    (frame:SetScript :OnDragStop (fn [self] (self:StopMovingOrSizing)))
    (frame:SetScript :OnMouseDown (fn [] (input:SetFocus)))
    (frame:SetScript :OnSizeChanged (fn [] (view.render)))
    (frame:SetFrameStrata :DIALOG)
    (measure:SetFont font size "")
    (measure:SetText (string.rep "M" 40))
    (input:SetAutoFocus false)
    (input:SetMultiLine false)
    (input:SetAlpha 0)
    (input:SetSize 10 10)
    (input:SetPoint :BOTTOMRIGHT)
    (input:SetScript :OnKeyDown (fn [self key] (view.on-key self key)))
    (input:SetScript :OnTextChanged (fn [self user] (view.on-text self user)))
    (input:SetScript :OnEscapePressed (fn []))
    (input:SetScript :OnEnterPressed (fn []))
    (input:SetScript :OnTabPressed (fn []))
    (input:SetScript :OnEditFocusGained (fn [] (view.render)))
    (input:SetScript :OnEditFocusLost (fn [] (view.render)))
    (modebar:SetPoint :BOTTOMLEFT 1 22)
    (modebar:SetPoint :BOTTOMRIGHT -1 22)
    (modebar:SetHeight 18)
    (each [_ [fs y] (ipairs [[mode 25] [echo 5]])]
      (fs:SetFont font 12 "")
      (fs:SetTextColor 0.85 0.87 0.95)
      (fs:SetJustifyH :LEFT)
      (fs:SetPoint :BOTTOMLEFT pad y)
      (fs:SetPoint :RIGHT (- pad) 0)
      (fs:SetWordWrap false))
    (set view.window {: frame : input : mode : echo : cursor :lines [] :regions []
                    :char-width (/ (math.max 1 (or (measure:GetStringWidth) 0)) 40)})
    (when (< view.window.char-width 2) (set view.window.char-width 7.8))
    (cursor:SetSize view.window.char-width line-height)
    (frame:Hide)
    view.window))

(hook.add :changed :view (fn [] (view.render)))
(hook.add :message :view (fn [] (view.render)))

(fn window [] (or view.window (make-window)))

(fn view.open [path]
  (let [w (window)]
    (when path (editor.switch (editor.visit ((. (require :fe.fs) :normalize) path))))
    (w.frame:Show)
    (render)
    (C_Timer.After 0 (fn [] (w.input:SetFocus) (render)))))

(fn view.toggle []
  (let [w (window)]
    (if (w.frame:IsShown) (w.frame:Hide) (view.open nil))))
view
