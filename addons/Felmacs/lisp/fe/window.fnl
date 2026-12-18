(import-macros {: defmodule : defcommand : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local editor (require :fe.editor))
(local hook (require :fe.hook))
(local fs (require :fe.fs))
(local minibuffer (require :fe.minibuffer))
(defmodule window :fe.window {:root nil :selected nil})

(fn window.new [b]
  {:window? true :buffer b :point (buffer.marker b b.point) :top (or b.top 1) :hscroll 0})

(fn shown-buffer []
  (or (and editor.minibuffer editor.minibuffer.return) editor.current (editor.create "*scratch*")))

(fn window.ensure []
  (when (not window.root)
    (let [w (window.new (shown-buffer))]
      (set window.root w)
      (set window.selected w)))
  window.selected)

(fn window.leaves [?node]
  (let [node (or ?node window.root)]
    (if (not node) []
        node.window? [node]
        (let [out []]
          (each [_ child (ipairs node.children)]
            (each [_ w (ipairs (window.leaves child))] (table.insert out w)))
          out))))

(fn parent-of [node ?at]
  (let [at (or ?at window.root)]
    (when (and at (not at.window?))
      (accumulate [found nil i child (ipairs at.children)]
        (or found
            (if (= child node) [at i] (parent-of node child)))))))

(fn window.point [w]
  (if (= w window.selected) w.buffer.point w.point.pos))

(fn window.top [w]
  (if (= w window.selected) (or w.buffer.top 1) w.top))

(fn store [w]
  (when w
    (set w.point.pos w.buffer.point)
    (set w.top (or w.buffer.top 1))))

(fn window.select [w]
  (let [old window.selected]
    (when (not= old w)
      (store old)
      (set window.selected w)
      (set w.buffer.point (math.min w.point.pos (buffer.size w.buffer)))
      (set w.buffer.top w.top)
      (if editor.minibuffer
          (set editor.minibuffer.return w.buffer)
          (set editor.current w.buffer))
      (editor.changed))
    w))

(fn window.show [w b]
  (when (= w window.selected) (store w))
  (set w.buffer b)
  (set w.point (buffer.marker b b.point))
  (set w.top (or b.top 1))
  (set w.hscroll 0))

(hook.add :switch-buffer :window
          (fn [b]
            (when (not b.minibuffer?)
              (let [w (window.ensure)]
                (when (not= w.buffer b) (window.show w b))))))

(hook.add :kill-buffer :window
          (fn [dead]
            (each [_ w (ipairs (window.leaves))]
              (when (and (= w.buffer dead) (not= w window.selected))
                (window.show w (or (accumulate [found nil _ name (ipairs editor.order)]
                                     (or found (when (not= name dead.name) (editor.get name))))
                                   (editor.create "*scratch*")))))))

(fn window.split [direction]
  (let [w (window.ensure)
        _ (store w)
        new (window.new w.buffer)
        [parent i] (or (parent-of w) [])
        node {:split direction :children [w new] :ratio 0.5}]
    (set new.point.pos w.point.pos)
    (set new.top w.top)
    (if parent
        (tset parent.children i node)
        (set window.root node))
    new))

(fn window.delete [w]
  (let [[parent i] (or (parent-of w) [])]
    (if (not parent)
        (error "Attempt to delete the only window" 0)
        (let [sibling (. parent.children (if (= i 1) 2 1))
              [grand j] (or (parent-of parent) [])]
          (if grand (tset grand.children j sibling) (set window.root sibling))
          (when (= w window.selected)
            (set window.selected nil)
            (window.select (. (window.leaves sibling) 1)))))))

(fn window.other [n]
  (let [leaves (window.leaves)
        count (length leaves)
        i (accumulate [at 1 k w (ipairs leaves)] (if (= w window.selected) k at))]
    (. leaves (+ (% (+ i n -1) count) 1))))

;; Leave at least one text row and a modeline in every pane. A vertical
;; split needs enough space on both sides of its divider.
(fn min-height [node leaf]
  (if node.window? leaf
      (let [[a b] node.children
            top (min-height a leaf)
            bottom (min-height b leaf)]
        (if (= node.split :below)
            (math.ceil (math.max (/ top node.ratio) (/ bottom (- 1 node.ratio))))
            (math.max top bottom)))))

(fn window.completions [height line-height modeline-height]
  "Divide the space above the prompt between panes and the completion list."
  (let [m editor.minibuffer
        hits (and m (minibuffer.candidates m))]
    (if (or (not hits) (= 0 (length hits)))
        (values height [] 0 1)
        (let [room (- height (min-height window.root (+ line-height modeline-height)))
              capacity (math.max 0 (math.floor (/ room line-height)))
              shown (math.min (length hits) minibuffer.shown capacity)
              start (math.max 1 (+ 1 (- m.selected shown)))]
          (values (- height (* shown line-height)) hits shown start)))))

(fn window.layout [x y w h ?node ?out]
  (let [node (or ?node window.root)
        out (or ?out [])]
    (if (not node) out
        node.window? (doto out (table.insert {:window node : x : y : w : h}))
        (let [[a b] node.children
              r node.ratio]
          (if (= node.split :below)
              (let [ha (math.floor (* h r))]
                (window.layout x y w ha a out)
                (window.layout x (+ y ha) w (- h ha) b out))
              (let [wa (math.floor (* w r))]
                (window.layout x y wa h a out)
                (window.layout (+ x wa) y (- w wa) h b out)))
          out))))

(fn window.save [?node]
  (let [node (or ?node window.root)]
    (if (not node) nil
        node.window? {:buffer node.buffer.name :point (window.point node) :top (window.top node)
                      :hscroll node.hscroll :selected (= node window.selected)}
        {:split node.split :ratio node.ratio
         :children (icollect [_ c (ipairs node.children)] (window.save c))})))

(fn window.restore [saved]
  (var selected nil)
  (fn build [s]
    (if s.split
        {:split s.split :ratio s.ratio :children (icollect [_ c (ipairs s.children)] (build c))}
        (let [b (or (editor.get s.buffer) (editor.create "*scratch*"))
              w (window.new b)]
          (set w.point.pos (math.min (or s.point 0) (buffer.size b)))
          (set w.top (or s.top 1))
          (set w.hscroll (or s.hscroll 0))
          (when s.selected (set selected w))
          w)))
  (when saved
    (set window.root (build saved))
    (set window.selected nil)
    (window.select (or selected (. (window.leaves) 1)))))

(defcommand split-window-below [b]
  "Split the selected window in two, one above the other."
  (window.split :below))

(defcommand split-window-right [b]
  "Split the selected window in two, side by side."
  (window.split :right))

(defcommand other-window [b n]
  "Select the next window, or count windows on; backwards with a negative count."
  (window.select (window.other n)))

(defcommand delete-window [b]
  "Close the selected window; the buffer stays."
  (window.delete (window.ensure)))

(defcommand delete-other-windows [b]
  "Make the selected window the only one."
  (let [w (window.ensure)]
    (set window.root w)))

(fn other-or-split []
  (when (= 1 (length (window.leaves))) (window.split :below))
  (window.select (window.other 1)))

(defcommand switch-to-buffer-other-window [b]
  "Switch to a buffer in another window, splitting if there is only one."
  (minibuffer.read "Switch to buffer in other window: "
                   (fn [name]
                     (other-or-split)
                     (editor.switch (or (editor.get name) (editor.create name))))
                   (fn [] editor.order)))

(defcommand find-file-other-window [b]
  "Open a file in another window, splitting if there is only one."
  (minibuffer.read "Find file in other window: "
                   (fn [path]
                     (other-or-split)
                     (editor.switch (editor.visit (fs.normalize path))))
                   (. (require :fe.files) :complete)
                   {:initial ((. (require :fe.files) :directory) b) :history :file}))

(fn scroll-other [lines]
  (let [w (window.other 1)]
    (when (not= w window.selected)
      (let [b w.buffer
            line (math.max 1 (math.min (+ (buffer.line-of b w.point.pos) lines) (buffer.line-count b)))]
        (set w.point.pos (buffer.line-offset b line))
        (set w.top (math.max 1 (+ w.top lines)))))))

(defcommand scroll-other-window [b n]
  "Scroll the next window down a screen, or count lines."
  (scroll-other (if editor.raw-arg n (or editor.rows 20))))

(defcommand scroll-other-window-down [b n]
  "Scroll the next window up a screen, or count lines."
  (scroll-other (- (if editor.raw-arg n (or editor.rows 20)))))

(defkeys editor.global
  "C-x 2" :split-window-below "C-x 3" :split-window-right
  "C-x o" :other-window "C-x 0" :delete-window "C-x 1" :delete-other-windows
  "C-x 4 b" :switch-to-buffer-other-window "C-x 4 f" :find-file-other-window
  "C-x 4 C-f" :find-file-other-window
  "C-M-v" :scroll-other-window "C-M-S-v" :scroll-other-window-down)

window
