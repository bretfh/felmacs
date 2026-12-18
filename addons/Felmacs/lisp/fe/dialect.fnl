;; Shared by the addon packager and the live evaluator. Keep the preamble on
;; the first line so Fennel's source locations still match the user's file.
(local names "def defn defn- defvar defonce defcustom defcommand defevent defslash defhook defkey deftimer defsignal defview defprocess defclass defgeneric defmethod deftable watch deftest macroexpand")
(local prefix (.. "(import-macros {" (names:gsub "%S+" ": %0") "} :fe.core-macros) "))

(fn header? [text]
  (let [s (text:gsub ";[^\n]*" "")]
    (or (s:match "^%s*%(ns%s") (s:match "^%s*%(in%-ns%s"))))

(fn split [fennel text]
  (when (header? text)
    (let [(_ form) ((fennel.parser text))
          src (fennel.ast-source form)
          name (. form 2)]
      (assert (or (fennel.sym? name) (= :string (type name))) "expected a namespace name")
      (values (tostring name) form
              (.. (string.rep "\n" (- src.endline 1)) (text:sub (+ 1 src.byteend)))))))

{: names : prefix : header? : split}
