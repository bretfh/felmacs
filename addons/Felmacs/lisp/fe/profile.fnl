(import-macros {: defmodule} :fe.macros)
(defmodule profile :fe.profile {:stats {}})

(local unpack (or table.unpack _G.unpack))
(fn pack [...] (doto [...] (tset :n (select "#" ...))))

(fn milliseconds []
  (if _G.debugprofilestop (_G.debugprofilestop)
      (and _G.os _G.os.clock) (* 1000 (_G.os.clock))
      _G.GetTime (* 1000 (_G.GetTime))
      (* 1000 (time))))

(fn profile.wrap [d f]
  (fn [...]
    (if (or (not profile.owner) (not= d.owner profile.owner)) (f ...)
        (let [stats (or (. profile.stats d.id) {:id d.id :kind d.kind :count 0 :total 0 :peak 0})
              start (milliseconds)
              results (pack (pcall f ...))
              elapsed (math.max 0 (- (milliseconds) start))]
          (set stats.count (+ 1 stats.count))
          (set stats.total (+ stats.total elapsed))
          (set stats.peak (math.max stats.peak elapsed))
          (tset profile.stats d.id stats)
          (if (. results 1) (unpack results 2 results.n)
              (error (. results 2) 0))))))

profile
