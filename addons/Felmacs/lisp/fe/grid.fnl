(import-macros {: defmodule : defcommand : define-major-mode : defkeys} :fe.macros)
(local buffer (require :fe.buffer))
(local editor (require :fe.editor))
(local mode (require :fe.mode))
(local hook (require :fe.hook))
(local minibuffer (require :fe.minibuffer))
(local event (require :wow.event))
(defmodule grid :fe.grid)

(define-major-mode data-table
  {:parent :special
   :doc "RET inspects the row. s chooses a sort column, / filters, g refreshes, q leaves."})

(fn text [value]
  (if (= nil value) "-" (pick-values 1 (: (tostring value) :gsub "[\n\r\t]" " "))))

(fn cell [row getter]
  (if (= :function (type getter)) (getter row) (. row getter)))

(fn grid.row [b]
  (?. b.grid :rows (- (buffer.line-of b b.point) 2) :value))

(fn grid.render [b]
  (let [g b.grid
        spec g.spec
        line (buffer.line-of b b.point)
        previous (grid.row b)
        id (and previous spec.id (cell previous spec.id))
        heads (icollect [i [title] (ipairs spec.columns)]
                (.. title (if (= i g.sort) (if g.reverse " v" " ^") "")))
        widths (icollect [_ label (ipairs heads)] (length label))
        rows []]
    (each [index row (ipairs (spec.source))]
      (let [raw {}
            fields (icollect [i [_ getter] (ipairs spec.columns)]
                     (let [v (cell row getter)]
                       (tset raw i v)
                       (text v)))]
        (when (: (: (table.concat fields " ") :lower) :find g.filter 1 true)
          (each [i field (ipairs fields)]
            (tset widths i (math.max (. widths i) (math.min 52 (length field)))))
          (table.insert rows {:value row : fields : raw : index}))))
    (when g.sort
      (table.sort rows
        (fn [a b]
          (let [x (. a.raw g.sort)
                y (. b.raw g.sort)
                l (if (= :number (type x)) x (text x))
                r (if (= :number (type y)) y (text y))]
            (if (= l r) (< a.index b.index)
                (not= (type l) (type r)) (= :number (type l))
                g.reverse (> l r) (< l r))))))
    (fn format-row [fields]
      (table.concat
        (icollect [i field (ipairs fields)]
          (let [w (. widths i)]
            (if (> (length field) w) (.. (field:sub 1 (- w 1)) "~")
                (= i (length fields)) field
                (.. field (string.rep " " (- w (length field)))))))
        "  "))
    (let [lines [(format-row heads) (table.concat (icollect [_ w (ipairs widths)] (string.rep "-" w)) "  ")]]
      (var at (math.max 3 (math.min line (+ 2 (length rows)))))
      (each [i row (ipairs rows)]
        (when (and id (= id (cell row.value spec.id))) (set at (+ 2 i)))
        (table.insert lines (format-row row.fields)))
      (when (= 0 (length rows)) (table.insert lines "(no rows)"))
      (set g.rows rows)
      (buffer.reset b (table.concat lines "\n"))
      (buffer.goto b (buffer.line-offset b at))
      (set b.modified false))))

(fn grid.close [b]
  (when b.grid
    (set b.grid.closed true)
    (each [_ cancel (ipairs b.grid.stops)] (cancel))
    (when b.grid.spec.close (b.grid.spec.close) (set b.grid.spec.close nil))
    (set b.grid.stops [])))

(hook.add :kill-buffer :close-table grid.close)

(fn grid.open [name spec]
  "Open a sortable table. Each column is [title field-or-getter]."
  (let [b (editor.create name)]
    (grid.close b)
    (mode.set-major b :data-table)
    (set b.grid {: spec :filter "" :rows [] :stops []})
    (set b.read-only true)
    (grid.render b)
    (local state b.grid)
    (fn refresh []
      (when (and (not state.queued) (not state.closed))
        (set state.queued true)
        (C_Timer.After 0.1
          (fn []
            (set state.queued false)
            (when (and (not state.closed) (= b.grid state) (= b (editor.get name)))
              (let [(ok err) (pcall grid.render b)]
                (if ok (editor.changed) (editor.log (tostring err)))))))))
    (each [_ ev (ipairs (or spec.refresh []))]
      (table.insert b.grid.stops (event.on ev (.. "grid/" name) refresh)))
    (when spec.interval
      (let [timer (C_Timer.NewTicker spec.interval refresh)]
        (table.insert b.grid.stops (fn [] (timer:Cancel)))))
    (editor.switch b)
    (editor.message (.. "RET inspect   s sort   / filter   g refresh   q quit" (or spec.help "")))
    b))

(defcommand table-sort [b]
  "Select a column. Choose the same column again to reverse the order."
  (let [g b.grid
        names (icollect [_ [name] (ipairs g.spec.columns)] name)]
    (minibuffer.read "Sort by: "
      (fn [choice]
        (each [i name (ipairs names)]
          (when (= choice name)
            (set g.reverse (and (= i g.sort) (not g.reverse)))
            (set g.sort i)))
        (grid.render b))
      (fn [] names) {:require true})))

(defcommand table-filter [b]
  "Show rows containing this text. Empty matches all rows."
  (minibuffer.read "Filter: " (fn [s] (set b.grid.filter (s:lower)) (grid.render b))
                   nil {:initial b.grid.filter}))

(defcommand table-open-row [b]
  "Open the row at point."
  (let [row (grid.row b)]
    (when row ((or b.grid.spec.open (. (require :fe.inspector) :open)) row))))

(defcommand table-action [b]
  "Invoke a table-specific action at point."
  (let [f (?. b.grid :spec :actions editor.last-chord)
        row (grid.row b)]
    (when (and f row) (f row) (grid.render b))))

(defcommand table-refresh [b] "Read the rows again." (grid.render b))
(defcommand table-quit [b] "Stop refreshing and leave this table." (grid.close b) (editor.quit-window))

(defkeys (. mode.majors :data-table :keymap)
  "RET" :table-open-row "s" :table-sort "/" :table-filter "g" :table-refresh "q" :table-quit
  "n" :next-line "p" :previous-line "k" :table-action "r" :table-action "SPC" :table-action)
grid
