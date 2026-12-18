(import-macros {: defmodule : defcommand : defcustom : define-minor-mode : defkeys} :fe.macros)
(local addon (require :fe.addon))
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local hook (require :fe.hook))
(local custom (require :fe.custom))
(local suggest (require :fe.suggest))
(local theme (require :fe.theme))
(local window (require :fe.window))
(local sexp (require :fe.sexp))
(defmodule view :fe.view)

(local font (.. "Interface\\AddOns\\" addon.name "\\fonts\\DejaVuSansMono.ttf"))
(local pad 8)
(local echo-height 20)
(local modeline-height 18)

(defcustom view.font-size 13 "Text size in the editor window." :type :number)

(define-minor-mode display-line-numbers {:doc "Show line numbers at the left of the window."})
(define-minor-mode hl-line {:doc "Highlight the line point is on."})
(define-minor-mode show-paren {:doc "Highlight the bracket matching the one at point."})
(mode.add-hook :prog (fn [b] (mode.minor b :show-paren true)) :show-paren)

(local names {:ENTER "RET" :TAB "TAB" :BACKSPACE "DEL" :DELETE "<delete>" :SPACE "SPC"
              :LEFT "<left>" :RIGHT "<right>" :UP "<up>" :DOWN "<down>"
              :HOME "<home>" :END "<end>" :PAGEUP "<pageup>" :PAGEDOWN "<pagedown>"
              :ESCAPE "ESC" :F1 "<f1>" :F2 "<f2>" :F3 "<f3>" :F4 "<f4>" :F5 "<f5>" :F6 "<f6>"
              :F7 "<f7>" :F8 "<f8>" :F9 "<f9>" :F10 "<f10>" :F11 "<f11>" :F12 "<f12>"})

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

(fn texture [parent layer]
  (parent:CreateTexture nil layer))

(fn color [t face]
  (t:SetColorTexture (theme.rgba face)))

(fn place [region f x y w h]
  (region:ClearAllPoints)
  (region:SetPoint :TOPLEFT f.frame :TOPLEFT x (- y))
  (when w (region:SetSize (math.max 1 w) (math.max 1 h))))

(fn text-string [f]
  (let [s (f.frame:CreateFontString nil :OVERLAY)]
    (s:SetJustifyH :LEFT)
    (s:SetWordWrap false)
    s))

(fn sized [f s size]
  (when (not= s.size size)
    (s:SetFont font size "")
    (set s.size size))
  s)

(fn measure [f]
  (let [size view.font-size]
    (sized f f.measure size)
    (f.measure:SetText (string.rep "M" 40))
    (let [w (/ (or (f.measure:GetStringWidth) 0) 40)]
      (set f.char-width (if (< w 2) (* size 0.6) w)))
    (set f.line-height (+ size 3))
    (set f.size size)))

(fn pane [f i]
  (or (. f.panes i)
      (let [p {:rows [] :regions [] :marks [] :hl (texture f.frame :BACKGROUND) :cursor (texture f.frame :OVERLAY)
               :parens [(texture f.frame :ARTWORK) (texture f.frame :ARTWORK)]
               :modebar (texture f.frame :BORDER) :mode (text-string f)}]
        (tset f.panes i p)
        p)))

(fn hide-pane [p]
  (each [_ r (ipairs p.rows)] (r:Hide))
  (each [_ r (ipairs p.regions)] (r:Hide))
  (each [_ r (ipairs p.marks)] (r:Hide))
  (each [_ t (ipairs [p.hl p.cursor p.modebar p.mode (. p.parens 1) (. p.parens 2)])] (t:Hide)))

(fn row-of [f p i]
  (when (not (. p.rows i))
    (tset p.rows i (text-string f))
    (tset p.regions i (texture f.frame :ARTWORK)))
  (values (sized f (. p.rows i) view.font-size) (. p.regions i)))

(fn view.visible-line [runs hs cols]
  (let [out []
        total (accumulate [n 0 _ [_ t] (ipairs runs)] (+ n (length t)))
        left? (< 0 hs)
        right? (< (+ hs cols) total)
        from (if left? (+ hs 1) hs)
        upto (if right? (+ hs cols -1) (+ hs cols))]
    (when left? (table.insert out (theme.paint :truncation "$")))
    (var at 0)
    (each [_ [face text] (ipairs runs)]
      (let [s (math.max at from)
            e (math.min (+ at (length text)) upto)]
        (when (< s e)
          (table.insert out (theme.paint face (text:sub (+ (- s at) 1) (- e at)))))
        (set at (+ at (length text)))))
    (when right? (table.insert out (theme.paint :truncation "$")))
    (table.concat out)))

(fn view.paren-pair [b point]
  (let [p (sexp.near b point)
        before (b.text:sub point point)
        after (b.text:sub (+ point 1) (+ point 1))]
    (if (and (before:match "[%)%]}]") (. p.match (- point 1))) [(. p.match (- point 1)) (- point 1)]
        (and (after:match "[%(%[{]") (. p.match point)) [point (. p.match point)])))

(fn view.hscroll [col hs cols]
  (if (or (< col hs) (<= (+ hs cols -1) col))
      (math.max 0 (- col (math.floor (/ cols 2))))
      hs))

(fn modeline [w b line col]
  (string.format " %s %s   L%d C%d   (%s%s)"
                 (if b.read-only "%%" (if b.modified "**" "--"))
                 b.name line col b.mode
                 (table.concat (icollect [m on (pairs b.minor)] (when on (.. " " m))))))

(fn draw-pane [f p slot focused?]
  (let [w slot.window
        b w.buffer
        selected? (= w window.selected)
        cw f.char-width
        lh f.line-height
        rows (math.max 1 (math.floor (/ (- slot.h modeline-height) lh)))
        point (math.min (window.point w) (buffer.size b))
        (line col) (buffer.line-col b point)
        reserve (if (and selected? (> rows 1) (suggest.current b)) 1 0)
        top (let [t (window.top w)]
              (if (< line t) line
                  (<= (+ t rows) (+ line reserve)) (+ (- line rows) 1 reserve)
                  t))
        gutter (if (. b.minor :display-line-numbers) (+ (length (tostring (buffer.line-count b))) 1) 0)
        cols (math.max 2 (math.floor (/ slot.w cw)))
        text-cols (math.max 1 (- cols gutter))
        hs (view.hscroll col w.hscroll text-cols)
        font-lock (mode.inherited b.mode :font-lock)
        painted (if font-lock (font-lock b top (+ top rows -1)) {})
        (bar preview?) (when selected? (suggest.paint b painted line col top rows text-cols))
        (from to) (when selected? (buffer.region b))
        parens (when (and selected? (. b.minor :show-paren)) (view.paren-pair b point))
        x-of (fn [c] (+ slot.x (* (+ gutter (- c hs)) cw)))
        y-of (fn [row] (+ slot.y (* (- row 1) lh)))]
    (when (not editor.minibuffer) (if selected? (set b.top top) (set w.top top)))
    (set slot.rows rows)
    (set slot.gutter gutter)
    (set slot.bar bar)
    (set w.hscroll hs)
    (when selected? (set editor.rows rows))
    (for [row 1 (math.max rows (length p.rows))]
      (let [(fs region) (row-of f p row)
            i (+ top row -1)
            text (and (<= row rows) (buffer.line-text b i))]
        (if (= i bar)
            (do (color region :completion)
                (place region f slot.x (y-of row) slot.w lh)
                (region:Show)
                (place fs f (+ slot.x (* gutter cw)) (y-of row) (* cw text-cols) lh)
                (fs:SetText (view.visible-line (. painted i) 0 text-cols))
                (fs:Show))
            (not text)
            (do (fs:Hide) (region:Hide))
            (let [offset (buffer.line-offset b i)
                  number (if (< 0 gutter)
                             (theme.paint (if (= i line) :line-number-current :line-number)
                                          (string.format (.. "%" (- gutter 1) "d ") i))
                             "")]
              (place fs f slot.x (y-of row) slot.w lh)
              (fs:SetText (.. number (view.visible-line (or (. painted i) [[:default text]]) hs text-cols)))
              (fs:Show)
              (if (and from (< from (+ offset (length text) 1)) (< offset to))
                  (let [a (math.max hs (- from offset))
                        z (math.min (+ hs text-cols) (+ (length text) 1) (- to offset))]
                    (if (< a z)
                        (do (color region :region)
                            (place region f (x-of a) (y-of row) (* (- z a) cw) lh)
                            (region:Show))
                        (region:Hide)))
                  (region:Hide))))))
    (var used 0)
    (when (and selected? editor.highlight)
      (let [first (buffer.line-offset b top)
            last-line (math.min (+ top rows -1) (buffer.line-count b))
            last (+ (buffer.line-offset b last-line) (length (buffer.line-text b last-line)))]
        (each [_ [s e face] (ipairs (or (editor.highlight b first last) []))]
          (for [l (math.max top (buffer.line-of b s)) (math.min last-line (buffer.line-of b (math.max s (- e 1))))]
            (let [off (buffer.line-offset b l)
                  len (length (buffer.line-text b l))
                  a (math.max hs (- s off))
                  z (math.min (+ hs text-cols) len (- e off))]
              (when (< a z)
                (set used (+ used 1))
                (when (not (. p.marks used)) (tset p.marks used (texture f.frame :ARTWORK)))
                (let [t (. p.marks used)]
                  (color t face)
                  (place t f (x-of a) (y-of (+ (- l top) 1)) (* (- z a) cw) lh)
                  (t:Show))))))))
    (for [i (+ used 1) (length p.marks)] (: (. p.marks i) :Hide))
    (if (and selected? (. b.minor :hl-line))
        (do (color p.hl :hl-line)
            (place p.hl f slot.x (y-of (+ (- line top) 1)) slot.w lh)
            (p.hl:Show))
        (p.hl:Hide))
    (each [k t (ipairs p.parens)]
      (let [pos (and parens (. parens k))]
        (if pos
            (let [(pl pc) (buffer.line-col b pos)]
              (if (and (not= pl bar) (<= top pl) (< pl (+ top rows)) (<= hs pc) (< pc (+ hs text-cols)))
                  (do (color t :show-paren)
                      (place t f (x-of pc) (y-of (+ (- pl top) 1)) cw lh)
                      (t:Show))
                  (t:Hide)))
            (t:Hide))))
    (color p.cursor :cursor)
    (place p.cursor f (x-of col) (y-of (+ (- line top) 1)) (if preview? 2 cw) lh)
    (p.cursor:SetAlpha (if (and selected? focused?) 1 0.35))
    (p.cursor:Show)
    (color p.modebar (if selected? :modeline :modeline-inactive))
    (place p.modebar f slot.x (- (+ slot.y slot.h) modeline-height) slot.w (- modeline-height 2))
    (p.modebar:Show)
    (sized f p.mode 12)
    (place p.mode f slot.x (+ (- (+ slot.y slot.h) modeline-height) 2) slot.w (- modeline-height 4))
    (p.mode:SetText (theme.paint (if selected? :modeline-text :modeline-inactive-text)
                                 (.. (modeline w b line col) (if (and selected? (not focused?)) "   click to type" ""))))
    (p.mode:Show)))

(fn draw-completions [f width y0 hits shown start]
  (let [m editor.minibuffer
        lh f.line-height]
    (when (not f.list) (set f.list {:rows [] :bg (texture f.frame :OVERLAY) :sel (texture f.frame :OVERLAY)}))
    (if (< 0 shown)
        (do (color f.list.bg :completion)
            (place f.list.bg f pad y0 (- width (* 2 pad)) (* shown lh))
            (f.list.bg:Show))
        (f.list.bg:Hide))
    (f.list.sel:Hide)
    (for [i 1 (math.max shown (length f.list.rows))]
      (when (not (. f.list.rows i))
        (let [s (text-string f)]
          (s:SetDrawLayer :OVERLAY 7)
          (tset f.list.rows i s)))
      (let [s (sized f (. f.list.rows i) view.font-size)
            k (+ start i -1)]
        (if (<= i shown)
            (do (place s f (+ pad 4) (+ y0 (* (- i 1) lh)) (- width (* 2 pad) 8) lh)
                (s:SetText (theme.paint :default (. hits k)))
                (s:Show)
                (when (= k m.selected)
                  (color f.list.sel :region)
                  (place f.list.sel f pad (+ y0 (* (- i 1) lh)) (- width (* 2 pad)) lh)
                  (f.list.sel:Show)))
            (s:Hide))))))

(fn render []
  (let [f view.frame]
    (when (and f (f.frame:IsShown))
      (window.ensure)
      (when (not= f.size view.font-size) (measure f))
      (f.frame:SetBackdropColor (theme.rgba :background))
      (f.frame:SetBackdropBorderColor (theme.rgba :border))
      (let [width (or (f.frame:GetWidth) 720)
            height (or (f.frame:GetHeight) 480)
            focused? (f.input:HasFocus)
            (pane-height hits shown start) (window.completions (- height pad echo-height pad)
                                                               f.line-height modeline-height)
            layout (window.layout pad pad (- width (* 2 pad)) pane-height)]
        (set f.layout layout)
        (each [i slot (ipairs layout)]
          (draw-pane f (pane f i) slot focused?))
        (for [i (+ (length layout) 1) (length f.panes)]
          (hide-pane (. f.panes i)))
        (draw-completions f width (+ pad pane-height) hits shown start)
        (sized f f.echo 12)
        (f.echo:SetText (let [m editor.minibuffer]
                          (if m
                              (.. (theme.paint :minibuffer-prompt m.prompt) (theme.paint :default (m.text:sub 1 m.point))
                                  "|cffffff00_|r" (theme.paint :default (m.text:sub (+ 1 m.point))))
                              (pick-values 1 (editor.echo:gsub "\n" " ")))))))))

;; Both renderers pass coordinates relative to the top left of the display.
;; The completion strip and ghost text occupy cells but have no buffer offsets.
(fn view.click [layout x y cw lh]
  (when (and layout (not editor.minibuffer)
             (or (not editor.overriding) (= editor.overriding suggest.active)))
    (each [_ slot (ipairs layout)]
      (when (and (<= slot.x x) (< x (+ slot.x slot.w))
                 (<= slot.y y) (< y (+ slot.y (* slot.rows lh))))
        (let [w slot.window
              b w.buffer
              line (+ (window.top w) (math.floor (/ (- y slot.y) lh)))
              start (buffer.line-offset b line)
              cell (- (math.floor (+ 0.5 (/ (- x slot.x) cw))) slot.gutter)
              col (if (< cell 0) 0 (+ cell w.hscroll))
              a (and (= w window.selected) (suggest.current b))
              ghost (and a start (= start (buffer.line-start b)) (- (length (suggest.choice a)) (length a.prefix)))
              offset (when start (+ start col))]
          (when (not= line slot.bar)
            (suggest.dismiss)
            (window.select w)
            (buffer.boundary b)
            (set b.mark nil)
            (set b.goal-col nil)
            (set editor.last-command :mouse-set-point)
            (buffer.goto b (if (not start) (buffer.size b)
                               (math.min (buffer.line-end b start)
                                         (if (and ghost (> offset b.point))
                                             (math.max b.point (- offset ghost))
                                             offset))))
            (editor.changed)))))))

(fn mouse-up [frame button]
  (let [f view.frame]
    (when (and (= button :LeftButton) f.click)
      (set f.click nil)
      (let [(x y) (_G.GetCursorPosition)
            scale (frame:GetEffectiveScale)]
        (view.click f.layout (- (/ x scale) (frame:GetLeft)) (- (frame:GetTop) (/ y scale))
                    f.char-width f.line-height)))))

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
          (if (or editor.prefix editor.minibuffer editor.describing editor.overriding)
              (do (set editor.prefix nil) (set editor.keys []) (editor.key "C-g"))
              (self:ClearFocus))
          (do (set view.frame.handled true)
              (C_Timer.After 0 (fn [] (set view.frame.handled false)))
              (editor.key c)))
      (render))))

(fn on-text [self user]
  (let [text (self:GetText)]
    (when (not= text "")
      (self:SetText "")
      (when (and user (not view.frame.handled))
        (if (= 1 (length text))
            (editor.key (if (= text " ") "SPC" text))
            (let [b editor.current]
              (buffer.boundary b)
              (if b.minibuffer?
                  (buffer.insert b (text:gsub "\n" " "))
                  (buffer.insert b text))))))
    (render)))


(set view.render render)
;; Clients can report the same physical arrow through both EditBox scripts.
;; Coalesce pairs only, leaving repeated presses from one script alone.
(fn view.on-key [self key ?arrow]
  (let [f view.frame]
    (if (or (= key :LEFT) (= key :RIGHT) (= key :UP) (= key :DOWN))
        (if (and (= key f.arrow-key) (not= ?arrow f.arrow-source))
            (set f.arrow-key nil)
            (do (set f.arrow-key key)
                (set f.arrow-source ?arrow)
                (C_Timer.After 0 (fn [] (set f.arrow-key nil)))
                (on-key self key)))
        (on-key self key))))
(set view.on-text on-text)

(fn minimize-button [frame]
  (let [b (CreateFrame :Button nil frame)
        bar (texture b :ARTWORK)
        hover (texture b :HIGHLIGHT)]
    (b:SetSize 20 18)
    (b:EnableMouse true)
    (b:SetPoint :BOTTOMRIGHT -16 1)
    (bar:SetSize 11 2)
    (bar:SetPoint :CENTER)
    (bar:SetColorTexture 0.62 0.68 0.79 1)
    (hover:SetAllPoints)
    (hover:SetColorTexture 1 1 1 0.15)
    (b:SetScript :OnClick (fn [] (_G.GameTooltip:Hide) (view.minimize)))
    (b:SetScript :OnEnter (fn [self]
                             (_G.GameTooltip:SetOwner self :ANCHOR_TOP)
                             (_G.GameTooltip:SetText "Minimize Felmacs")
                             (_G.GameTooltip:Show)))
    (b:SetScript :OnLeave (fn [] (_G.GameTooltip:Hide)))
    b))

(fn make-frame []
  (let [frame (CreateFrame :Frame "FelmacsWindow" UIParent "BackdropTemplate")
        input (CreateFrame :EditBox "FelmacsInput" frame)
        grip (CreateFrame :Frame nil frame)
        f {: frame : input : grip :panes []}]
    (set view.frame f)
    (set f.measure (text-string f))
    (set f.echo (text-string f))
    (frame:SetSize 720 480)
    (frame:SetPoint :CENTER)
    (frame:SetBackdrop {:bgFile "Interface\\Buttons\\WHITE8x8"
                        :edgeFile "Interface\\Buttons\\WHITE8x8" :edgeSize 1})
    (frame:SetMovable true)
    (frame:SetResizable true)
    (when frame.SetResizeBounds (frame:SetResizeBounds 320 200))
    (frame:SetClampedToScreen true)
    (frame:EnableMouse true)
    (frame:RegisterForDrag :LeftButton)
    (frame:SetScript :OnDragStart (fn [self] (set f.click nil) (self:StartMoving)))
    (frame:SetScript :OnDragStop (fn [self] (self:StopMovingOrSizing)))
    (frame:SetScript :OnMouseDown (fn [_ button] (set f.click (= button :LeftButton)) (input:SetFocus)))
    (frame:SetScript :OnMouseUp mouse-up)
    (frame:SetScript :OnSizeChanged (fn [] (view.render)))
    (frame:SetFrameStrata :DIALOG)
    (grip:SetSize 14 14)
    (grip:SetPoint :BOTTOMRIGHT -1 1)
    (grip:EnableMouse true)
    (let [t (texture grip :OVERLAY)]
      (t:SetAllPoints)
      (t:SetColorTexture 1 1 1 0.15))
    (grip:SetScript :OnMouseDown (fn [] (frame:StartSizing :BOTTOMRIGHT)))
    (grip:SetScript :OnMouseUp (fn [] (frame:StopMovingOrSizing) (view.render)))
    (input:SetAutoFocus false)
    (input:SetMultiLine false)
    (input:SetAlpha 0)
    (input:SetSize 10 10)
    (input:SetPoint :BOTTOMRIGHT)
    (input:SetScript :OnKeyDown (fn [self key] (view.on-key self key)))
    (input:SetScript :OnArrowPressed (fn [self key] (view.on-key self key true)))
    (input:SetScript :OnTextChanged (fn [self user] (view.on-text self user)))
    (input:SetScript :OnEscapePressed (fn []))
    (input:SetScript :OnEnterPressed (fn []))
    (input:SetScript :OnTabPressed (fn []))
    (input:SetScript :OnEditFocusGained (fn [] (view.render)))
    (input:SetScript :OnEditFocusLost (fn [] (view.render)))
    (f.echo:SetPoint :BOTTOMLEFT pad 5)
    (set f.minimize (minimize-button frame))
    (f.echo:SetPoint :RIGHT -40 0)
    (measure f)
    (frame:Hide)
    f))

(fn frame [] (or view.frame (make-frame)))

(fn view.geometry []
  (let [f view.frame]
    (when f
      {:left (f.frame:GetLeft) :top (f.frame:GetTop)
       :width (f.frame:GetWidth) :height (f.frame:GetHeight)})))

(fn view.place [g]
  (when (and g g.left g.top)
    (let [f (frame)]
      (f.frame:ClearAllPoints)
      (f.frame:SetPoint :TOPLEFT UIParent :BOTTOMLEFT g.left g.top)
      (f.frame:SetSize (or g.width 720) (or g.height 480)))))

(hook.add :changed :view (fn [] (view.render)))
(hook.add :message :view (fn [] (view.render)))

(fn view.open [path]
  (let [f (frame)]
    (when path
      (when editor.minibuffer ((. (require :fe.minibuffer) :exit)))
      ((. (require :fe.files) :open) path))
    (window.ensure)
    (f.frame:Show)
    (render)
    (C_Timer.After 0 (fn [] (when (f.frame:IsShown) (f.input:SetFocus) (render))))))

(fn view.minimize []
  (let [f view.frame]
    (when f
      (f.input:ClearFocus)
      (f.frame:Hide))))

(fn view.toggle []
  (let [f (frame)]
    (if (f.frame:IsShown) (view.minimize) (view.open nil))))

(fn scale [size]
  (custom.set "view.font-size" (math.max 8 (math.min 32 size)))
  (editor.message (.. "Font size " view.font-size)))

(defcommand text-scale-increase [b n]
  "Make the text bigger; the size is kept."
  (scale (+ view.font-size n)))

(defcommand text-scale-decrease [b n]
  "Make the text smaller; the size is kept."
  (scale (- view.font-size n)))

(defcommand text-scale-reset [b]
  "Go back to the default text size."
  (scale 13))

(defkeys editor.global
  "C-x C-+" :text-scale-increase "C-x C-=" :text-scale-increase
  "C-x C--" :text-scale-decrease "C-x C-0" :text-scale-reset)

view
