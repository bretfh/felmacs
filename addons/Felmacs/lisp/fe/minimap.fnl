(import-macros {: defmodule} :fe.macros)
(local addon (require :fe.addon))
(local view (require :fe.view))
(defmodule minimap :fe.minimap)

(local map _G.Minimap)

(fn minimap.place []
  (let [{: x : y} (or addon.db.minimap {:x -0.7071 :y -0.7071})
        button minimap.button]
    (button:ClearAllPoints)
    (button:SetPoint :CENTER map :CENTER
                     (* x (+ 5 (/ (map:GetWidth) 2)))
                     (* y (+ 5 (/ (map:GetHeight) 2))))))

(fn drag []
  ;; Cursor coordinates are in screen pixels. Store only the direction so
  ;; the button stays on the rim when the map is resized.
  (let [(cx cy) (map:GetCenter)
        (px py) (_G.GetCursorPosition)
        scale (map:GetEffectiveScale)]
    (when (and cx cy)
      (let [x (- (/ px scale) cx)
            y (- (/ py scale) cy)
            r (math.sqrt (+ (* x x) (* y y)))]
        (when (> r 0)
          (set addon.db.minimap {:x (/ x r) :y (/ y r)})
          (minimap.place))))))

(fn make-button []
  (let [b (CreateFrame :Button "FelmacsMinimapButton" map)
        bg (b:CreateTexture nil :BACKGROUND)
        rim (b:CreateTexture nil :OVERLAY)
        glyph (b:CreateFontString nil :ARTWORK)]
    (b:SetSize 31 31)
    (b:SetFrameLevel (+ (map:GetFrameLevel) 8))
    (b:EnableMouse true)
    (b:RegisterForClicks :LeftButtonUp)
    (b:RegisterForDrag :LeftButton)
    (b:SetHighlightTexture "Interface\\Minimap\\UI-Minimap-ZoomButton-Highlight")
    (bg:SetTexture "Interface\\Minimap\\UI-Minimap-Background")
    (bg:SetSize 24 24)
    (bg:SetPoint :CENTER)
    (rim:SetTexture "Interface\\Minimap\\MiniMap-TrackingBorder")
    (rim:SetSize 53 53)
    (rim:SetPoint :TOPLEFT)
    (glyph:SetFont (.. "Interface\\AddOns\\" addon.name "\\fonts\\DejaVuSansMono.ttf") 17 "OUTLINE")
    (glyph:SetText "|cffb6ff75λ|r")
    (glyph:SetPoint :CENTER 0 1)
    (map:HookScript :OnSizeChanged (fn [] (minimap.place)))
    b))

(when map
  (let [b (or minimap.button (make-button))]
    (set minimap.button b)
    (b:SetScript :OnClick (fn [] (view.toggle)))
    (b:SetScript :OnEnter
                 (fn [self]
                   (let [tip _G.GameTooltip]
                     (tip:SetOwner self :ANCHOR_LEFT)
                     (tip:SetText "Felmacs")
                     (tip:AddLine "Click to toggle the editor. Drag to move.")
                     (tip:Show))))
    (b:SetScript :OnLeave (fn [] (_G.GameTooltip:Hide)))
    (b:SetScript :OnDragStart (fn [self] (_G.GameTooltip:Hide) (self:SetScript :OnUpdate drag)))
    (b:SetScript :OnDragStop (fn [self] (self:SetScript :OnUpdate nil)))
    (b:SetScript :OnHide (fn [self] (self:SetScript :OnUpdate nil)))
    (minimap.place)))

minimap
