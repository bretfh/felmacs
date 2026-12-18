(local [verb sv-file root] arg)

(fn read [path]
  (let [f (io.open path :rb)]
    (when f
      (let [text (f:read "*a")]
        (f:close)
        text))))

(fn write [path text]
  (os.execute (.. "mkdir -p '" (path:match "^(.*)/[^/]*$") "'"))
  (let [f (assert (io.open path :wb))]
    (f:write text)
    (f:close)))

(fn load-sv [path]
  (let [text (read path)
        env {}]
    (when text
      (let [chunk (assert (loadstring text path))]
        (setfenv chunk env)
        (chunk)))
    (or env.FennelEditDB {})))

(fn serialize [value indent]
  (case (type value)
    :string (string.format "%q" value)
    :number (tostring value)
    :boolean (tostring value)
    :table (let [keys (icollect [k (pairs value)] k)
                 inner (.. indent "\t")]
             (table.sort keys (fn [a b] (< (tostring a) (tostring b))))
             (.. "{\n"
                 (table.concat (icollect [_ k (ipairs keys)]
                                 (.. inner "[" (serialize k inner) "] = "
                                     (serialize (. value k) inner) ",\n")))
                 indent "}"))
    _ "nil"))

(fn disk-files [dir]
  (let [p (io.popen (.. "cd '" dir "' 2>/dev/null && find . -type f | sort"))
        out (p:read "*a")]
    (p:close)
    (icollect [line (out:gmatch "[^\n]+")]
      (line:sub 2))))

(fn package-dirs [repo]
  (let [dirs {}
        p (io.popen (.. "ls -d '" repo "'/packages/*/ 2>/dev/null"))]
    (each [dir (p:lines)]
      (let [manifest (read (.. dir "package.fnl"))
            name (and manifest (manifest:match ":name%s+\"([^\"]+)\""))]
        (when name (tset dirs name dir))))
    (p:close)
    dirs))

(fn destination [repo dirs path]
  (let [core (path:match "^/lisp/(.+)$")
        (pkg rest) (path:match "^/pkg/([^/]+)/(.+)$")]
    (if core (.. repo "/addons/FennelEdit/lisp/" core)
        (and pkg (. dirs pkg)) (.. (. dirs pkg) rest)
        (.. repo "/fs" path))))

(case verb
  :pull (let [db (load-sv sv-file)
              files (or db.files {})
              dirs (package-dirs root)]
          (var n 0)
          (each [path file (pairs files)]
            (let [to (destination root dirs path)]
              (when (not= (read to) file.text)
                (write to file.text)
                (set n (+ n 1))
                (print (.. "pulled " path " -> " to)))))
          (each [_ path (ipairs (disk-files (.. root "/fs")))]
            (when (not (. files path))
              (print (.. "only on disk fs" path))))
          (print (.. n " changed from " sv-file)))
  :push (let [db (load-sv sv-file)
              old (or db.files {})
              files {}]
          (each [_ path (ipairs (disk-files root))]
            (let [text (read (.. root path))
                  was (. old path)]
              (tset files path {:text text
                                :modified (if (and was (= was.text text)) was.modified (os.time))})))
          (set db.files files)
          (write sv-file (.. "\nFennelEditDB = " (serialize db "") "\n"))
          (print (.. "pushed " (length (disk-files root)) " files to " sv-file)))
  _ (error "usage: sv pull|push SVFILE ROOT"))
