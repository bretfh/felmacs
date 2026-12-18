(import-macros {: defmodule} :fe.macros)
(defmodule ui :wow.ui {:views {}})

;; One frame per view. Child objects are reused by type and position or :key.
(fn ui.hide [id]
  (let [v (. ui.views id)]
    (when v (v.frame:Hide))))

(fn ui.render [id tree ?owner]
  "Render a panel of text, bars and nested columns. Return its frame."
  (let [[kind opts] tree
        _ (assert (= :panel kind) "view must return [:panel options ...]")
        v (or (. ui.views id)
              (let [frame (CreateFrame :Frame nil UIParent)
                    v {: frame :nodes {}}]
                (tset ui.views id v)
                (when ?owner
                  (let [pkg (require :fe.package)]
                    (tset pkg.frames (.. ?owner "/" (id:match "[^.]+$")) frame)))
                v))
        frame v.frame
        width (or opts.width 180)
        [x y] (or opts.offset [0 0])
        seen {}]
    (fn draw [node path top]
      (let [[tag props text] node
            key (.. tag "/" (or props.key path))]
        (if (or (= tag :column) (= tag :panel))
            (faccumulate [height 0 i 3 (length node)]
              (let [at (+ height (if (= i 3) 0 (or props.gap 4)))]
                (+ at (draw (. node i) (.. path "/" i) (+ top at)))))
            (let [height (or props.height (if (= tag :text) 18 10))
                  widget (or (. v.nodes key)
                             (case tag
                               :text (frame:CreateFontString nil :OVERLAY :GameFontNormal)
                               :bar (let [bar (CreateFrame :StatusBar nil frame)]
                                      (bar:SetStatusBarTexture "Interface\\TargetingFrame\\UI-StatusBar")
                                      bar)
                               _ (error (.. "unknown widget " tag))))]
              (assert (not (. seen key)) (.. "duplicate widget " key))
              (tset seen key true)
              (tset v.nodes key widget)
              (widget:ClearAllPoints)
              (widget:SetPoint :TOPLEFT frame :TOPLEFT 0 (- top))
              (widget:SetSize width height)
              (if (= tag :text)
                  (do (widget:SetFontObject (or props.font :GameFontNormal))
                      (widget:SetText (tostring (or text ""))))
                  (let [[r g b] (or props.color [0.25 0.85 0.45])]
                    (widget:SetMinMaxValues 0 (math.max 1 (or props.max 1)))
                    (widget:SetValue (or props.value 0))
                    (widget:SetStatusBarColor r g b)))
              (widget:Show)
              height))))
    (let [height (draw tree "" 0)]
      (each [key widget (pairs v.nodes)]
        (when (not (. seen key)) (widget:Hide)))
      (frame:ClearAllPoints)
      (frame:SetPoint (or opts.anchor :TOP) x y)
      (frame:SetSize width (math.max 1 height))
      (if (= false opts.shown) (frame:Hide) (frame:Show))
      (set v.tree tree)
      frame)))

ui
