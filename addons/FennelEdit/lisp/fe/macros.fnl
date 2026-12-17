(fn where [form]
  (let [src (ast-source form)]
    {:file (or src.filename "?") :line (or src.line 0)}))

(fn split [name]
  (let [parts (assert-compile (multi-sym? name) "expected table.field" name)
        n (length parts)]
    (values (sym (table.concat parts "." 1 (- n 1))) (. parts n))))

(fn defmodule [name module-name defaults]
  `(local ,name ((. (require :fe.load) :module) ,module-name ,(or defaults {}))))

(fn defcommand [name args doc ...]
  (assert-compile (= :string (type doc)) "commands need a docstring" name)
  `((. (require :fe.command) :define) ,(tostring name) (fn ,args ,...) ,doc ,(where name)))

(fn defvar [name value doc]
  (let [(tbl key) (split name)]
    `((. (require :fe.custom) :defvar) ,tbl ,key (fn [] ,value) ,doc
      ,(doto (where name) (tset :name (tostring name))))))

(fn defcustom [name value doc ...]
  (let [(tbl key) (split name)
        meta (doto (where name) (tset :name (tostring name)))]
    (each [i v (ipairs [...])]
      (when (= 1 (% i 2)) (tset meta v (. [...] (+ i 1)))))
    `((. (require :fe.custom) :defcustom) ,tbl ,key (fn [] ,value) ,doc ,meta)))

(fn define-major-mode [name spec]
  `((. (require :fe.mode) :define-major) ,(tostring name) ,spec ,(where name)))

(fn define-minor-mode [name spec]
  `((. (require :fe.mode) :define-minor) ,(tostring name) ,spec ,(where name)))

(fn defkeys [map ...]
  (let [m (gensym :map)
        args [...]
        binds (fcollect [i 1 (length args) 2]
                `((. (require :fe.keymap) :bind) ,m ,(. args i) ,(. args (+ i 1))))]
    (let [out `(let [,m ,map])]
      (each [_ b (ipairs binds)] (table.insert out b))
      out)))

{: defmodule : defcommand : defvar : defcustom : define-major-mode : define-minor-mode : defkeys}
