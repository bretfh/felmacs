(local (addon ns) ...)
(local syntax (or ns.syntax {}))

(local colors {:text "d8dee9" :comment "7f8c98" :string "9ece6a" :keyword "bb9af7"
               :special "ff9e64" :number "e0af68" :delimiter "6b7089"})

(local specials {})
(each [s (string.gmatch "fn lambda let local var set global if when unless do each for while case match case-try match-try collect icollect accumulate fcollect faccumulate macro macros import-macros require-macros tset values and or not quote hashfn partial -> ->> -?> -?>> doto require include with-open pick-values pick-args comment" "%S+")]
  (tset specials s true))

(fn escape [s] (s:gsub "|" "||"))

(fn paint [color text]
  (.. "|cff" (. colors color) (escape text) "|r"))

(fn syntax.line [line in-string]
  (let [out []]
    (var i 1)
    (var str in-string)
    (let [n (length line)]
      (while (<= i n)
        (let [c (line:sub i i)]
          (if str
              (let [stop (do (var j i)
                             (var found nil)
                             (while (and (not found) (<= j n))
                               (let [d (line:sub j j)]
                                 (if (= d "\\") (set j (+ j 2))
                                     (= d "\"") (set found j)
                                     (set j (+ j 1)))))
                             found)]
                (table.insert out (paint :string (line:sub i (or stop n))))
                (set i (+ (or stop n) 1))
                (when stop (set str false)))
              (= c ";") (do (table.insert out (paint :comment (line:sub i)))
                            (set i (+ n 1)))
              (= c "\"") (do (set str true)
                             (table.insert out (paint :string "\""))
                             (set i (+ i 1)))
              (c:match "[%(%)%[%]{}]") (do (table.insert out (paint :delimiter c))
                                           (set i (+ i 1)))
              (c:match "%s") (let [ws (line:match "^%s+" i)]
                               (table.insert out ws)
                               (set i (+ i (length ws))))
              (let [word (line:match "^[^%s%(%)%[%]{}\";]+" i)
                    color (if (word:match "^:") :keyword
                              (word:match "^%-?%d") :number
                              (. specials word) :special
                              :text)]
                (table.insert out (paint color word))
                (set i (+ i (length word)))))))
      (values (table.concat out) str))))

(fn syntax.lines [lines upto]
  (let [out []]
    (var str false)
    (for [i 1 (math.min upto (length lines))]
      (let [(painted still) (syntax.line (. lines i) str)]
        (tset out i painted)
        (set str still)))
    out))

(fn syntax.plain [line] (paint :text line))

(set syntax.colors colors)
(set ns.syntax syntax)
