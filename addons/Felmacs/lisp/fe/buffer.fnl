(import-macros {: defmodule : defvar} :fe.macros)
(local hook (require :fe.hook))
(defmodule buffer :fe.buffer)

(defvar buffer.undo-limit 200 "Commands kept for undo in each buffer.")

(fn buffer.new [name ?text]
  {: name :text (or ?text "") :point 0 :mark nil :file nil
   :mode :fundamental :minor {} :locals {} :modified false
   :undo [[]] :index [0] :index-text nil :caches {}
   :markers (setmetatable {} {:__mode :k})})

(fn buffer.size [b] (length b.text))

(fn buffer.goto [b pos]
  (set b.point (math.max 0 (math.min pos (length b.text)))))

(fn invalidate [b line]
  (for [i (length b.index) (+ line 1) -1]
    (tset b.index i nil))
  (each [_ c (pairs b.caches)]
    (set c.valid (math.min c.valid (- line 1)))))

(fn buffer.sync [b]
  (when (not= b.index-text b.text)
    (when (not= nil b.index-text) (invalidate b 1))
    (let [index b.index
          text b.text]
      (var at (. index (length index)))
      (var nl (text:find "\n" (+ at 1) true))
      (while nl
        (table.insert index nl)
        (set nl (text:find "\n" (+ nl 1) true)))
      (set b.index-text text))))

(fn buffer.reset [b text]
  (set b.text text)
  (set b.index-text nil)
  (set b.index [0])
  (invalidate b 1)
  (buffer.goto b b.point)
  (when b.mark (set b.mark (math.min b.mark (length text)))))

(fn buffer.line-count [b]
  (buffer.sync b)
  (length b.index))

(fn buffer.line-of [b pos]
  (buffer.sync b)
  (let [index b.index]
    (var lo 1)
    (var hi (length index))
    (while (< lo hi)
      (let [mid (math.ceil (/ (+ lo hi) 2))]
        (if (<= (. index mid) pos) (set lo mid) (set hi (- mid 1)))))
    lo))

(fn buffer.line-offset [b line]
  (buffer.sync b)
  (. b.index line))

(fn buffer.line-text [b line]
  (let [from (buffer.line-offset b line)
        next (. b.index (+ line 1))]
    (when from
      (b.text:sub (+ from 1) (if next (- next 1) (length b.text))))))

(fn buffer.line-start [b ?pos]
  (buffer.line-offset b (buffer.line-of b (or ?pos b.point))))

(fn buffer.line-end [b ?pos]
  (let [line (buffer.line-of b (or ?pos b.point))
        next (. b.index (+ line 1))]
    (if next (- next 1) (length b.text))))

(fn buffer.line-col [b ?pos]
  (let [pos (or ?pos b.point)
        line (buffer.line-of b pos)]
    (values line (- pos (. b.index line)))))

(fn buffer.marker [b pos ?advance]
  (let [m {:pos pos :advance ?advance}]
    (tset b.markers m true)
    m))

(fn shift [pos at by advance?]
  (if (or (< at pos) (and advance? (= at pos))) (+ pos by) pos))

(fn shrink [pos from to]
  (if (<= pos from) pos
      (<= pos to) from
      (- pos (- to from))))

(fn record [b change]
  (let [group (. b.undo (length b.undo))]
    (table.insert group change)))

(fn writable [b]
  (when b.read-only (error "Buffer is read-only" 0)))

(fn change [b from to s]
  (writable b)
  (buffer.sync b)
  (hook.run :before-change b from to)
  (let [old (b.text:sub (+ from 1) to)
        line (buffer.line-of b from)]
    (set b.text (.. (b.text:sub 1 from) s (b.text:sub (+ to 1))))
    (invalidate b line)
    (set b.index-text nil)
    (buffer.sync b)
    (set b.modified true)
    (when (< from to) (record b [:delete from old]))
    (when (< 0 (length s)) (record b [:insert from s]))
    (when (< from to)
      (set b.point (shrink b.point from to))
      (when b.mark (set b.mark (shrink b.mark from to)))
      (each [m (pairs b.markers)] (set m.pos (shrink m.pos from to))))
    (when (< 0 (length s))
      (when b.mark (set b.mark (shift b.mark from (length s) false)))
      (each [m (pairs b.markers)] (set m.pos (shift m.pos from (length s) m.advance))))
    (hook.run :after-change b from (+ from (length s)) (length old))
    old))

(fn buffer.insert-at [b pos s]
  (let [pos (math.max 0 (math.min pos (length b.text)))
        at-point (= pos b.point)]
    (change b pos pos s)
    (if at-point
        (set b.point (+ pos (length s)))
        (set b.point (shift b.point pos (length s) false)))))

(fn buffer.insert [b s]
  (buffer.insert-at b b.point s))

(fn buffer.delete-region [b from to]
  (let [from (math.max 0 (math.min from to (length b.text)))
        to (math.min (length b.text) (math.max from to))]
    (if (< from to) (change b from to "") "")))

(fn buffer.set-text [b text]
  (change b 0 (length b.text) text)
  (buffer.goto b b.point))

(fn buffer.boundary [b]
  (when (< 0 (length (. b.undo (length b.undo))))
    (table.insert b.undo [])
    (when (< buffer.undo-limit (length b.undo))
      (table.remove b.undo 1)
      (when b.pending-undo (set b.pending-undo (- b.pending-undo 1))))))

(fn revert [b group]
  (for [i (length group) 1 -1]
    (let [[kind pos text] (. group i)]
      (if (= kind :insert)
          (do (change b pos (+ pos (length text)) "")
              (set b.point pos))
          (do (change b pos pos text)
              (set b.point (+ pos (length text))))))))

(fn buffer.undo [b continuing?]
  (when (not continuing?)
    (set b.pending-undo (- (length b.undo) 1)))
  (var i (or b.pending-undo 0))
  (while (and (< 0 i) (= 0 (length (. b.undo i))))
    (set i (- i 1)))
  (when (< 0 i)
    (revert b (. b.undo i))
    (tset (. b.undo (length b.undo)) :undo-of i)
    (set b.pending-undo (- i 1))
    true))

(fn buffer.undo-redo [b continuing?]
  (when (not continuing?)
    (set b.pending-redo (- (length b.undo) 1)))
  (var i (or b.pending-redo 0))
  (while (and (< 0 i) (not (and (. b.undo i :undo-of) (not (. b.undo i :redone)))))
    (set i (- i 1)))
  (when (< 0 i)
    (revert b (. b.undo i))
    (tset (. b.undo i) :redone true)
    (set b.pending-redo (- i 1))
    true))

(fn buffer.char-after [b ?pos]
  (let [pos (or ?pos b.point)]
    (when (< pos (length b.text)) (b.text:sub (+ pos 1) (+ pos 1)))))

(fn buffer.char-before [b ?pos]
  (let [pos (or ?pos b.point)]
    (when (< 0 pos) (b.text:sub pos pos))))

(fn buffer.forward-line [b n]
  (let [col (or b.goal-col (- b.point (buffer.line-start b)))
        line (math.max 1 (math.min (+ (buffer.line-of b b.point) n) (buffer.line-count b)))
        start (buffer.line-offset b line)]
    (buffer.goto b (math.min (+ start col) (buffer.line-end b start)))
    (set b.goal-col col)))

(fn word? [c] (and c (c:match "[%w_%-]")))

(fn buffer.forward-word [b]
  (while (and (buffer.char-after b) (not (word? (buffer.char-after b))))
    (buffer.goto b (+ b.point 1)))
  (while (word? (buffer.char-after b))
    (buffer.goto b (+ b.point 1))))

(fn buffer.backward-word [b]
  (while (and (buffer.char-before b) (not (word? (buffer.char-before b))))
    (buffer.goto b (- b.point 1)))
  (while (word? (buffer.char-before b))
    (buffer.goto b (- b.point 1))))

(fn buffer.region [b]
  (when b.mark
    (values (math.min b.mark b.point) (math.max b.mark b.point))))

buffer
