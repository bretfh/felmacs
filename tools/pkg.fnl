(local fennel (require :fennel))
(local [dir out globals] arg)

(fn read [path]
  (let [f (assert (io.open path :rb))
        text (f:read "*a")]
    (f:close)
    text))

(fn sources []
  (let [p (io.popen (.. "cd '" dir "' && find . -name '*.fnl' | sort"))
        found (icollect [line (p:lines)] (line:sub 2))]
    (p:close)
    found))

(fn long [text]
  (var eq "=")
  (while (text:find (.. "]" eq "]") 1 true) (set eq (.. eq "=")))
  (.. "[" eq "[\n" text "]" eq "]"))

(fn module-name [path]
  (pick-values 1 (: (path:gsub "^/" "") :gsub "%.fnl$" "")))

(set fennel.macro-path (.. dir "/?.fnl;" fennel.macro-path))
(local allowed (doto (icollect [k (pairs _G)] k)
                 (table.insert :require)))
(each [g (globals:gmatch "[^,]+")] (table.insert allowed g))

(local out-lines ["local _, ns = ..." "ns.shipped = {"])
(local compiled ["ns.compiled = {}"])
(each [_ path (ipairs (sources))]
  (let [text (read (.. dir path))
        fs-path (.. "/" (dir:match "[^/]+$") path)]
    (table.insert out-lines (string.format "[%q] = %s," fs-path (long text)))
    (when (not (path:match "macros%.fnl$"))
      (let [name (pick-values 1 (: (module-name path) :gsub "/" "."))
            code (fennel.compileString text {:filename fs-path :allowedGlobals allowed :useMetadata true})]
        (table.insert compiled (string.format "ns.compiled[%q] = function(...)\n%s\nend" name code))))))
(table.insert out-lines "}")

(let [f (assert (io.open out :wb))]
  (f:write (table.concat out-lines "\n") "\n" (table.concat compiled "\n") "\n")
  (f:close))
