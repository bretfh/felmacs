(local (addon ns) ...)
(local buffer (or ns.buffer {}))

(fn buffer.new [name ?text]
  {: name :text (or ?text "") :point 0 :mark nil :file nil
   :mode :fundamental :minor {} :locals {} :modified false :undo []})

(fn buffer.size [b] (length b.text))

(fn buffer.goto [b pos]
  (set b.point (math.max 0 (math.min pos (length b.text)))))

(fn buffer.snapshot [b]
  (table.insert b.undo {:text b.text :point b.point})
  (when (< 200 (length b.undo)) (table.remove b.undo 1)))

(fn buffer.set-text [b text]
  (buffer.snapshot b)
  (set b.text text)
  (set b.modified true)
  (buffer.goto b b.point))

(fn writable [b]
  (when b.read-only (error "Buffer is read-only" 0)))

(fn buffer.insert [b s]
  (writable b)
  (buffer.snapshot b)
  (set b.text (.. (b.text:sub 1 b.point) s (b.text:sub (+ b.point 1))))
  (set b.point (+ b.point (length s)))
  (set b.modified true))

(fn buffer.delete-region [b from to]
  (let [from (math.max 0 (math.min from to (length b.text)))
        to (math.min (length b.text) (math.max from to))
        gone (b.text:sub (+ from 1) to)]
    (when (< from to)
      (writable b)
      (buffer.snapshot b)
      (set b.text (.. (b.text:sub 1 from) (b.text:sub (+ to 1))))
      (set b.modified true)
      (if (< to b.point) (set b.point (- b.point (- to from)))
          (< from b.point) (set b.point from)))
    gone))

(fn buffer.char-after [b ?pos]
  (let [pos (or ?pos b.point)]
    (when (< pos (length b.text)) (b.text:sub (+ pos 1) (+ pos 1)))))

(fn buffer.char-before [b ?pos]
  (let [pos (or ?pos b.point)]
    (when (< 0 pos) (b.text:sub pos pos))))

(fn buffer.line-start [b ?pos]
  (var pos (or ?pos b.point))
  (while (and (< 0 pos) (not= "\n" (b.text:sub pos pos)))
    (set pos (- pos 1)))
  pos)

(fn buffer.line-end [b ?pos]
  (let [at (b.text:find "\n" (+ (or ?pos b.point) 1) true)]
    (if at (- at 1) (length b.text))))

(fn buffer.line-col [b ?pos]
  (let [pos (or ?pos b.point)
        start (buffer.line-start b pos)]
    (var line 1)
    (each [_ (string.gmatch (b.text:sub 1 start) "\n")]
      (set line (+ line 1)))
    (values line (- pos start))))

(fn buffer.forward-line [b n]
  (let [col (or b.goal-col (- b.point (buffer.line-start b)))]
    (var pos (buffer.line-start b))
    (if (< 0 n)
        (for [_ 1 n]
          (let [e (buffer.line-end b pos)]
            (when (< e (length b.text)) (set pos (+ e 1)))))
        (for [_ 1 (- n)]
          (when (< 0 pos) (set pos (buffer.line-start b (- pos 1))))))
    (buffer.goto b (math.min (+ pos col) (buffer.line-end b pos)))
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

(fn buffer.lines [b]
  (icollect [line (string.gmatch (.. b.text "\n") "([^\n]*)\n")] line))

(fn buffer.undo [b]
  (let [last (table.remove b.undo)]
    (when last
      (set b.text last.text)
      (set b.point last.point)
      (set b.modified true)
      true)))

(set ns.buffer buffer)
