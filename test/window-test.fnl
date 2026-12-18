(fn [{: check : req : fire : addon}]
  (local e (req :fe.editor))
  (local buffer (req :fe.buffer))
  (local window (req :fe.window))
  (local view (req :fe.view))
  (local theme (req :fe.theme))
  (local custom (req :fe.custom))
  (local b (e.create "w" "line one\nline two\nline three"))
  (e.switch b)
  (e.keys-in "C-x 1")
  (set b.point 0)
  (e.keys-in "C-x 2")
  (check "C-x 2 splits into two windows on one buffer"
         (and (= (length (window.leaves)) 2) (= (. (window.leaves) 2 :buffer) b)))
  (e.keys-in "C-n C-n")
  (local [top bottom] (window.leaves))
  (check "the selected window moves" (= b.point 18))
  (e.keys-in "C-x o")
  (check "C-x o selects the other window, with its own point"
         (and (= window.selected bottom) (= b.point 0) (= (window.point top) 18)))
  (e.keys-in "C-e")
  (e.keys-in "C-x o")
  (check "and each window keeps its point" (and (= b.point 18) (= (window.point bottom) 8)))
  (e.keys-in "C-a x")
  (check "an edit moves the other window's point" (= (window.point bottom) 8))
  (e.keys-in "C-x o C-a y")
  (check "on either side" (= (window.point top) 20))
  (e.keys-in "C-x 3")
  (check "C-x 3 splits side by side" (= (length (window.leaves)) 3))
  (let [layout (window.layout 0 0 100 100)]
    (check "the layout tiles the frame"
           (and (= (length layout) 3)
                (= (. layout 1 :w) 100) (= (. layout 1 :h) 50)
                (= (. layout 2 :y) 50) (= (. layout 2 :w) 50)
                (= (. layout 3 :x) 50) (= (. layout 3 :y) 50))))
  (e.keys-in "C-x 0")
  (check "C-x 0 deletes the selected window" (= (length (window.leaves)) 2))
  (let [other (e.create "other" "x")]
    (e.keys-in "C-x 4 b o t h e r RET")
    (check "C-x 4 b shows a buffer in the other window"
           (and (= e.current other) (= window.selected.buffer other) (= (length (window.leaves)) 2))))
  (fire :PLAYER_LOGOUT)
  (e.keys-in "C-x 1")
  (check "C-x 1 leaves one window" (= (length (window.leaves)) 1))
  (window.restore addon.db.desktop.windows)
  (check "the layout comes back from the desktop"
         (and (= (length (window.leaves)) 2) (= e.current.name "other")
              (= 1 (accumulate [n 0 _ w (ipairs (window.leaves))] (if (= w.buffer b) (+ n 1) n)))))
  (e.keys-in "C-x 1")

  (check "lines are cut at the window edge with $"
         (and (= (view.visible-line [[:default "abcdefghij"]] 0 5) (.. (theme.paint :default "abcd") (theme.paint :truncation "$")))
              (= (view.visible-line [[:default "abcdefghij"]] 3 5)
                 (.. (theme.paint :truncation "$") (theme.paint :default "efg") (theme.paint :truncation "$")))
              (= (view.visible-line [[:comment "ab"] [:string "cd"]] 0 10)
                 (.. (theme.paint :comment "ab") (theme.paint :string "cd")))))
  (check "the window scrolls sideways to keep point in view"
         (and (= (view.hscroll 3 0 10) 0) (= (view.hscroll 12 0 10) 7) (= (view.hscroll 2 7 10) 0)))
  (let [p (e.create "p.fnl" "(a [b] c)")]
    (check "show-paren pairs the bracket before or after point"
           (and (= (. (view.paren-pair p 9) 1) 0) (= (. (view.paren-pair p 3) 2) 5)
                (= nil (view.paren-pair p 1)))))
  (let [f (e.create "f.fnl")]
    ((. (req :fe.mode) :set-major) f :fennel)
    (check "show-paren is on in prog modes" (. f.minor :show-paren)))
  (e.keys-in "M-x d i s p l a y - l i n e TAB RET")
  (check "minor modes have toggle commands" (. e.current.minor :display-line-numbers))
  (e.keys-in "M-x l o a d - t h e m e RET f e - l i g h t RET")
  (check "load-theme switches faces and keeps the choice"
         (and (= theme.name "fe-light") (= (. addon.db.custom "theme.name") "fe-light")
              (not= (theme.hex :default) "d8dee9")))
  (custom.set "theme.name" "fe-dark")
  (e.keys-in "C-x C-+ C-x C-+")
  (check "C-x C-+ makes the text bigger and keeps it" (= (. addon.db.custom "view.font-size") 15))
  (e.keys-in "C-x C-0"))
