(fn [{: check : req}]
  (local fm (req :fe.fennel-mode))
  (fn face-of [runs text]
    (accumulate [found nil _ [face t] (ipairs runs)]
      (or found (when (= t text) face))))
  (let [runs (fm.line "(fn f [x] \"s|\" :k 12) ; note" false)]
    (check "font-lock gives faces: keyword, string, constant, number, comment"
           (and (= (face-of runs "fn") :keyword) (= (face-of runs "\"s|\"") nil)
                (= (face-of runs "s|\"") :string) (= (face-of runs ":k") :constant)
                (= (face-of runs "12") :number) (= (face-of runs "; note") :comment))))
  (let [(_ open?) (fm.line "(print \"one" false)
        (two closed?) (fm.line "two\" x)" open?)]
    (check "strings carry across lines" (and open? (not closed?) (= (face-of two "two\"") :string)))))
