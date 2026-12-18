(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local mode (require :fe.mode))
(local editor (require :fe.editor))
(local suggest (require :fe.suggest))
(local theme (require :fe.theme))
(local window (require :fe.window))
(local view (require :fe.view))
(defmodule tty :fe.tty {:quit false})

(fn rgb [hex]
  (values (tonumber (hex:sub 1 2) 16) (tonumber (hex:sub 3 4) 16) (tonumber (hex:sub 5 6) 16)))

(fn tty.color [face ?under]
  (let [hex (theme.hex face)]
    (if (< 6 (length hex))
        (let [a (/ (tonumber (hex:sub 7 8) 16) 255)
              (r g b) (rgb hex)
              (br bg bb) (rgb (or ?under (: (theme.hex :background) :sub 1 6)))
              mix (fn [x y] (math.floor (+ (* x a) (* y (- 1 a)))))]
          (string.format "%02x%02x%02x" (mix r br) (mix g bg) (mix b bb)))
        hex)))

(fn grid [rows cols]
  (let [bg (tty.color :background)
        fg (tty.color :default)]
    {: rows : cols
     :cells (fcollect [_ 1 rows]
              (fcollect [_ 1 cols] {:ch " " : fg : bg}))}))

(fn put [g row col ch fg ?bg]
  (let [line (. g.cells row)
        cell (and line (. line col))]
    (when cell
      (set cell.ch ch)
      (when fg (set cell.fg fg))
      (when ?bg (set cell.bg ?bg)))))

(fn paint-bg [g row col n face]
  (let [line (. g.cells row)]
    (when line
      (for [c col (+ col n -1)]
        (let [cell (. line c)]
          (when cell (set cell.bg (tty.color face cell.bg))))))))

(fn text [g row col s face ?limit]
  (let [fg (tty.color face)]
    (for [i 1 (math.min (length s) (or ?limit (length s)))]
      (put g row (+ col i -1) (s:sub i i) fg))))

(fn tty.plain [s]
  (pick-values 1 (: (: (s:gsub "|c%x%x%x%x%x%x%x%x" "") :gsub "|r" "") :gsub "||" "|")))

(fn chars [runs]
  (let [out []]
    (each [_ [face t] (ipairs runs)]
      (for [i 1 (length t)]
        (table.insert out [(t:sub i i) face])))
    out))

(fn draw-pane [g slot focused]
  (let [w slot.window
        b w.buffer
        selected? (= w window.selected)
        rows (math.max 1 (- slot.h 1))
        point (math.min (window.point w) (buffer.size b))
        (line col) (buffer.line-col b point)
        reserve (if (and selected? (> rows 1) (suggest.current b)) 1 0)
        top (let [t (window.top w)]
              (if (< line t) line
                  (<= (+ t rows) (+ line reserve)) (+ (- line rows) 1 reserve)
                  t))
        gutter (if (. b.minor :display-line-numbers) (+ (length (tostring (buffer.line-count b))) 1) 0)
        text-cols (math.max 1 (- slot.w gutter))
        hs (view.hscroll col w.hscroll text-cols)
        font-lock (mode.inherited b.mode :font-lock)
        painted (if font-lock (font-lock b top (+ top rows -1)) {})
        bar (when selected? (suggest.paint b painted line col top rows text-cols))
        (from to) (when selected? (buffer.region b))
        parens (when (and selected? (. b.minor :show-paren)) (view.paren-pair b point))
        x0 (+ slot.x 1)
        y0 (+ slot.y 1)]
    (when (not editor.minibuffer) (if selected? (set b.top top) (set w.top top)))
    (set slot.rows rows)
    (set slot.gutter gutter)
    (set slot.bar bar)
    (set w.hscroll hs)
    (when selected? (set editor.rows rows))
    (for [row 1 rows]
      (let [i (+ top row -1)
            t (if (= i bar) "" (buffer.line-text b i))
            y (+ y0 row -1)]
        (if (= i bar)
            (do (paint-bg g y x0 slot.w :completion)
                (var x (+ x0 gutter))
                (each [_ [face word] (ipairs (. painted i))]
                  (text g y x word face)
                  (set x (+ x (length word)))))
            t
            (let [offset (buffer.line-offset b i)
                cs (chars (or (. painted i) [[:default t]]))
                left? (< 0 hs)
                right? (< (+ hs text-cols) (length cs))]
            (when (< 0 gutter)
              (text g y x0 (string.format (.. "%" (- gutter 1) "d ") i)
                    (if (= i line) :line-number-current :line-number)))
            (for [c 0 (- text-cols 1)]
              (let [k (+ hs c 1)
                    cell (. cs k)
                    x (+ x0 gutter c)]
                (if (or (and left? (= c 0)) (and right? (= c (- text-cols 1))))
                    (put g y x "$" (tty.color :truncation))
                    cell
                    (put g y x (. cell 1) (tty.color (. cell 2))))))
            (when (and selected? (= i line) (. b.minor :hl-line))
              (paint-bg g y x0 slot.w :hl-line))
            (when (and from (< from (+ offset (length t) 1)) (< offset to))
              (let [a (math.max hs (- from offset))
                    z (math.min (+ hs text-cols) (+ (length t) 1) (- to offset))]
                (when (< a z) (paint-bg g y (+ x0 gutter (- a hs)) (- z a) :region))))
            (when (and selected? editor.highlight)
              (each [_ [s e face] (ipairs (or (editor.highlight b offset (+ offset (length t))) []))]
                (let [a (math.max hs (- s offset))
                      z (math.min (+ hs text-cols) (length t) (- e offset))]
                  (when (and (<= offset s) (< a z))
                    (paint-bg g y (+ x0 gutter (- a hs)) (- z a) face)))))))))
    (each [_ pos (ipairs (or parens []))]
      (let [(pl pc) (buffer.line-col b pos)]
        (when (and (not= pl bar) (<= top pl) (< pl (+ top rows)) (<= hs pc) (< pc (+ hs text-cols)))
          (paint-bg g (+ y0 (- pl top)) (+ x0 gutter (- pc hs)) 1 :show-paren))))
    (let [y (+ y0 rows)
          face (if selected? :modeline :modeline-inactive)
          fg (if selected? :modeline-text :modeline-inactive-text)
          label (string.format " %s %s   L%d C%d   (%s%s)"
                               (if b.read-only "%%" (if b.modified "**" "--"))
                               b.name line col b.mode
                               (table.concat (icollect [m on (pairs b.minor)] (when on (.. " " m)))))]
      (for [c 0 (- slot.w 1)]
        (put g y (+ x0 c) " " (tty.color fg) (tty.color face)))
      (text g y x0 label fg slot.w))
    (when selected?
      (set g.cursor [(+ y0 (- line top)) (+ x0 gutter (- col hs))]))))

(fn draw-echo [g]
  (let [y g.rows
        m editor.minibuffer]
    (if m
        (do (text g y 1 m.prompt :minibuffer-prompt g.cols)
            (text g y (+ 1 (length m.prompt)) m.text :default (- g.cols (length m.prompt)))
            (set g.cursor [y (+ 1 (length m.prompt) m.point)]))
        (text g y 1 (pick-values 1 (: (tty.plain editor.echo) :gsub "\n" " ")) :default g.cols))))

(fn draw-completions [g pane-rows hits shown start]
  (for [i 1 shown]
    (let [y (+ pane-rows i)
          k (+ start i -1)]
      (paint-bg g y 1 g.cols :completion)
      (text g y 2 (. hits k) :default (- g.cols 2))
      (when (= k editor.minibuffer.selected) (paint-bg g y 1 g.cols :region)))))

(fn tty.draw [rows cols]
  (window.ensure)
  (let [g (grid rows cols)
        (pane-rows hits shown start) (window.completions (- rows 1) 1 1)
        layout (window.layout 0 0 cols pane-rows)]
    (set g.layout layout)
    (each [_ slot (ipairs layout)]
      (draw-pane g slot true))
    (draw-completions g pane-rows hits shown start)
    (draw-echo g)
    g))

(fn tty.click [g x y]
  (view.click g.layout (- x 1) (- y 1) 1 1))

(fn tty.text [g]
  (table.concat (icollect [_ line (ipairs g.cells)]
                  (pick-values 1 (: (table.concat (icollect [_ c (ipairs line)] c.ch)) :gsub "%s+$" "")))
                "\n"))

(fn tty.ansi [g]
  (let [out ["\027[?25l\027[H"]]
    (var fg nil)
    (var bg nil)
    (each [r line (ipairs g.cells)]
      (table.insert out (string.format "\027[%d;1H" r))
      (each [_ c (ipairs line)]
        (when (not= c.fg fg)
          (set fg c.fg)
          (table.insert out (string.format "\027[38;2;%d;%d;%dm" (rgb fg))))
        (when (not= c.bg bg)
          (set bg c.bg)
          (table.insert out (string.format "\027[48;2;%d;%d;%dm" (rgb bg))))
        (table.insert out c.ch)))
    (let [[y x] (or g.cursor [1 1])]
      (table.insert out (string.format "\027[%d;%dH\027[?25h" y x)))
    (table.concat out)))

(local csi-keys {:A "<up>" :B "<down>" :C "<right>" :D "<left>" :H "<home>" :F "<end>"
                 :P "<f1>" :Q "<f2>" :R "<f3>" :S "<f4>"})
(local tilde-keys {"1" "<home>" "7" "<home>" "4" "<end>" "8" "<end>" "3" "<delete>"
                   "5" "<pageup>" "6" "<pagedown>" "2" "<insert>"
                   "15" "<f5>" "17" "<f6>" "18" "<f7>" "19" "<f8>" "20" "<f9>"
                   "21" "<f10>" "23" "<f11>" "24" "<f12>"})
(local control-keys {0 "C-SPC" 9 "TAB" 13 "RET" 27 "ESC" 28 "C-\\" 29 "C-]" 30 "C-^" 31 "C-_" 127 "DEL"})

(fn with-mods [key mods]
  (let [m (tonumber mods)
        bits (if m (- m 1) 0)]
    (.. (if (< 0 (% (math.floor (/ bits 4)) 2)) "C-" "")
        (if (< 0 (% (math.floor (/ bits 2)) 2)) "M-" "")
        (if (< 0 (% bits 2)) "S-" "")
        key)))

(fn meta [chord]
  (if (chord:match "^C%-") (.. "C-M-" (chord:sub 3)) (.. "M-" chord)))

(fn tty.decode [next-byte]
  (let [b (next-byte)]
    (if (not b) nil
        (= b 27)
        (let [c (next-byte)]
          (if (or (= c 91) (= c 79))
              (let [params []]
                (var f (next-byte))
                (while (and f (or (< f 64) (> f 126)))
                  (table.insert params (string.char f))
                  (set f (next-byte)))
                (let [ps (table.concat params)
                      [p1 p2] (icollect [x (ps:gmatch "[^;]+")] x)
                      final (and f (string.char f))]
                  (if (and (or (= final "M") (= final "m")) (= (ps:sub 1 1) "<"))
                      (let [(x y) (ps:match "^<0;(%d+);(%d+)$")]
                        (if (and x (= final "M")) (values :mouse (tonumber x) (tonumber y)) :mouse))
                      ;; Older terminals can ignore SGR mode but still report
                      ;; clicks. Consume the three bytes so they never get typed.
                      (and (= final "M") (= ps ""))
                      (let [button (next-byte) x (next-byte) y (next-byte)]
                        (if (and (= button 32) x y) (values :mouse (- x 32) (- y 32)) :mouse))
                      (= final "Z") "S-TAB"
                      (= final "~")
                      (with-mods (or (. tilde-keys p1) (.. "<" ps "~>")) p2)
                      (with-mods (or (. csi-keys final) (.. "<" (or final "?") ">")) p2))))
              (= c 27) "C-g"
              c (meta (tty.decode (let [pending [c]] (fn [] (or (table.remove pending 1) (next-byte))))))
              "ESC"))
        (. control-keys b) (. control-keys b)
        (< b 27) (.. "C-" (string.char (+ b 96)))
        (= b 32) "SPC"
        (< b 128) (string.char b)
        (let [n (if (<= 240 b) 3 (<= 224 b) 2 (<= 192 b) 1 0)
              bytes [b]]
          (for [_ 1 n] (table.insert bytes (next-byte)))
          (string.char ((or table.unpack _G.unpack) bytes))))))

(defcommand save-buffers-kill-terminal [b]
  "Save the desktop and the fs and leave the terminal Felmacs."
  (set tty.quit true))

(defkeys editor.global
  "C-x C-c" :save-buffers-kill-terminal)

tty
