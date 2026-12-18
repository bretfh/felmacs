(import-macros {: defmodule} :fe.macros)
(defmodule clock :wow.time)
(fn clock.after [seconds f] "Run once. Cancel with handle:Cancel." (C_Timer.NewTimer seconds f))
(fn clock.every [seconds f] "Repeat until handle:Cancel." (C_Timer.NewTicker seconds f))
clock
