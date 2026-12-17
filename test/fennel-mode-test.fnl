(fn [{: check : req}]
  (local fm (req :fe.fennel-mode))
  (let [line (fm.line "(fn f [x] \"s|\" :k 12) ; note" false)]
    (check "syntax colors specials, strings, keywords, numbers, comments"
           (and (line:find "|cffff9e64fn|r" 1 true) (line:find "|cff9ece6as||\"|r" 1 true)
                (line:find "|cffbb9af7:k|r" 1 true) (line:find "|cffe0af6812|r" 1 true)
                (line:find "|cff7f8c98; note|r" 1 true))))
  (let [(_ open?) (fm.line "(print \"one" false)
        (two closed?) (fm.line "two\" x)" open?)]
    (check "strings carry across lines" (and open? (not closed?) (two:find "|cff9ece6atwo\"|r" 1 true)))))
