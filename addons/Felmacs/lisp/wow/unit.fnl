(import-macros {: defmodule} :fe.macros)
(defmodule unit :wow.unit)
(fn unit.exists? [id] (not (not (_G.UnitExists id))))
(fn unit.name [id] "The unit's name, or nil if missing." (pick-values 1 (_G.UnitName id)))
(fn unit.level [id] (_G.UnitLevel id))
(fn unit.health [id] (_G.UnitHealth id))
(fn unit.max-health [id] (_G.UnitHealthMax id))
(fn unit.dead? [id] (not (not (_G.UnitIsDeadOrGhost id))))
(fn unit.hostile? [id] (not (not (_G.UnitCanAttack :player id))))
(fn unit.health-percent [id]
  "Current health on a 0..100 scale, or nil if unavailable."
  (when (unit.exists? id)
    (let [max (unit.max-health id)
          hp (unit.health id)]
      (when (and max hp (> max 0)) (/ (* hp 100) max)))))
(fn unit.snapshot [id]
  "Read a unit into a fresh table, or nil when there is no such unit."
  (when (unit.exists? id)
    {:name (unit.name id) :level (unit.level id)
     :health (unit.health id) :max-health (unit.max-health id)
     :dead (unit.dead? id) :hostile (unit.hostile? id)}))
unit
