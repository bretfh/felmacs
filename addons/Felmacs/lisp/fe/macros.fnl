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

(fn spread [form items]
  (each [_ x (ipairs items)] (table.insert form x))
  form)

(fn cond-fn [name] `(. (require :fe.condition) ,name))

(fn unwind-protect [body ...]
  `(,(cond-fn :protect) (fn [] ,body) (fn [] ,...)))

(fn place [target]
  (if (multi-sym? target)
      (let [(tbl key) (split target)] [tbl key])
      [`(. (require :fe.load) :env) (tostring target)]))

(fn binding [bindings ...]
  (let [saves (sequence)
        sets []
        restores []]
    (for [i 1 (length bindings) 2]
      (let [[tbl key] (place (. bindings i))
            old (gensym :old)
            t (gensym :tbl)]
        (table.insert saves t)
        (table.insert saves tbl)
        (table.insert saves old)
        (table.insert saves `(. ,t ,key))
        (table.insert sets `(tset ,t ,key ,(. bindings (+ i 1))))
        (table.insert restores `(tset ,t ,key ,old))))
    (spread `(let ,saves)
            (doto sets
              (table.insert `(,(cond-fn :protect) (fn [] ,...) ,(spread `(fn []) restores)))))))

(fn handler-bind [handlers ...]
  (let [pairs-list []]
    (for [i 1 (length handlers) 2]
      (table.insert pairs-list `[,(. handlers i) ,(. handlers (+ i 1))]))
    `(,(cond-fn :with-handlers) ,pairs-list (fn [] ,...))))

(fn handler-case [body ...]
  (let [clauses (icollect [_ clause (ipairs [...])]
                  (let [[kind args & forms] clause]
                    `[,kind ,(spread `(fn ,args) forms)]))]
    `(,(cond-fn :handler-case) (fn [] ,body) ,clauses)))

(fn restart-case [body ...]
  (let [specs (icollect [_ clause (ipairs [...])]
                (let [[name args & forms] clause
                      doc (when (and (< 1 (length forms)) (= :string (type (. forms 1)))) (. forms 1))]
                  `[,(tostring name) ,(spread `(fn ,args) forms) ,doc]))]
    `(,(cond-fn :with-restarts) ,specs (fn [] ,body))))

{: defmodule : defcommand : defvar : defcustom : define-major-mode : define-minor-mode : defkeys
 : unwind-protect : binding : handler-bind : handler-case : restart-case}
