(local fennel (require :fennel))
(local [mode dir out a4 a5] arg)
(local dialect (fennel.dofile "addons/Felmacs/lisp/fe/dialect.fnl"))

(fn read [path]
  (let [f (assert (io.open path :rb))
        text (f:read "*a")]
    (f:close)
    text))

(fn write [path text]
  (os.execute (.. "mkdir -p '" (path:match "^(.*)/[^/]*$") "'"))
  (let [f (assert (io.open path :wb))]
    (f:write text)
    (f:close)))

(fn sources [root]
  (let [p (io.popen (.. "cd '" root "' && find . -name '*.fnl' | sort"))
        found (icollect [line (p:lines)] (line:sub 2))]
    (p:close)
    found))

(fn long [text]
  (var eq "=")
  (while (text:find (.. "]" eq "]") 1 true) (set eq (.. eq "=")))
  (.. "[" eq "[\n" text "]" eq "]"))

(fn lua-value [v]
  (case (type v)
    :string (string.format "%q" v)
    :number (tostring v)
    :boolean (tostring v)
    :table (.. "{"
               (table.concat (icollect [k x (pairs v)]
                               (.. "[" (lua-value k) "]=" (lua-value x)))
                             ",")
               "}")
    _ "nil"))

(fn bundle [root fs-prefix module-prefix opts]
  (let [shipped []
        compiled []]
    (each [_ path (ipairs (sources root))]
      (let [text (read (.. root path))
            fs-path (.. fs-prefix path)]
        (table.insert shipped (string.format "[%q] = %s," fs-path (long text)))
        (when (not (or (path:match "macros%.fnl$") (= path "/package.fnl")))
          (let [name (.. module-prefix (pick-values 1 (: (: (path:gsub "^/" "") :gsub "%.fnl$" "") :gsub "/" ".")))
                (space _ body) (dialect.split fennel text)
                code (fennel.compileString (if space (.. dialect.prefix body) text) (doto {:filename fs-path :useMetadata true :correlate true}
                                                  (tset :allowedGlobals opts.allowed)))]
            ;; Namespaces need a per-namespace environment at runtime.
            (when (not space)
              (table.insert compiled (string.format "compiled[%q] = %s" name (long code))))))))
    (values (table.concat shipped "\n") (table.concat compiled "\n"))))

(case mode
  :core (let [globals a4
              allowed (doto (icollect [k (pairs _G)] k) (table.insert :require))]
          (each [g (globals:gmatch "[^,]+")] (table.insert allowed g))
          (set fennel.macro-path (.. dir "/?.fnl;" fennel.macro-path))
          (let [(shipped compiled) (bundle dir (.. "/" (dir:match "[^/]+$")) "" {: allowed})]
            (write out (.. "local _, ns = ...\nns.shipped = {\n" shipped "\n}\nns.compiled = {}\nlocal compiled = ns.compiled\n"
                           compiled "\n"))))
  :package (let [core-lisp a4
                 interface a5
                 manifest (fennel.eval (read (.. dir "/package.fnl")))
                 name (assert manifest.name "package.fnl needs a :name")
                 folder (.. "Felmacs-" name)]
             (set fennel.macro-path (.. core-lisp "/?.fnl;" fennel.macro-path))
             (table.insert fennel.macro-searchers 1
                           (fn [module]
                             (let [rest (module:match (.. "^" (pick-values 1 (name:gsub "%p" "%%%0")) "%.(.+)$"))
                                   path (and rest (.. dir "/" (pick-values 1 (rest:gsub "%." "/")) ".fnl"))
                                   f (and path (io.open path))]
                               (when f
                                 (f:close)
                                 (values (fn [] (fennel.eval (read path) {:env :_COMPILER :filename path})) path)))))
             (let [(shipped compiled) (bundle dir (.. "/pkg/" name) (.. name ".") {:allowed false})]
               (write (.. out "/" folder "/" folder ".toc")
                      (table.concat [(.. "## Interface: " interface)
                                     (.. "## Title: Felmacs: " name)
                                     (.. "## Notes: " (or manifest.description ""))
                                     (.. "## Version: " (or manifest.version "0"))
                                     "## Dependencies: Felmacs"
                                     "package.lua" ""] "\n"))
               (write (.. out "/" folder "/package.lua")
                      (.. "local shipped = {\n" shipped "\n}\nlocal compiled = {}\n" compiled "\n"
                          "Felmacs.register(" (lua-value manifest) ", shipped, compiled)\n"))
               (print (.. "built " folder))))
  _ (error "usage: pkg core DIR OUT GLOBALS | pkg package DIR BUILD CORE-LISP INTERFACE"))
