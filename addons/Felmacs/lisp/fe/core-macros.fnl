;; The evaluator supplies __define in the namespace environment. Keep all
;; lifecycle decisions there, including whether an initializer should run.
(fn definition [kind name value doc ?spec]
  (assert-compile (and (sym? name) (not (multi-sym? name))) "expected a simple name" name)
  (let [src (ast-source name)]
    `(__define ,kind ,(tostring name) (fn [] ,value) ,doc ,(or ?spec {})
              ,(or src.filename "?") ,(or src.line 1))))

(fn function [kind name args ...]
  (let [doc (when (and (< 1 (select "#" ...)) (= :string (type ...))) (pick-values 1 ...))]
    (definition kind name `(fn ,args ,...) doc)))

(fn defn [name args ...] (function :fn name args ...))
(fn defn- [name args ...] (function :private name args ...))
(fn def [name value ?doc] (definition :def name value ?doc))
(fn defvar [name value ?doc] (definition :var name value ?doc))
(fn defonce [name value ?doc] (definition :once name value ?doc))
(fn defcustom [name value doc ?spec] (definition :custom name value doc ?spec))
(fn defcommand [name args doc ...]
  (assert-compile (= :string (type doc)) "command needs a docstring" name)
  (function :command name args doc ...))
(fn defevent [name event args ...]
  (definition :event name `(fn ,args ,...) nil event))
(fn defslash [name slash args ...]
  (definition :slash name `(fn ,args ,...) nil slash))
(fn defhook [name hook args ...]
  (definition :hook name `(fn ,args ,...) nil hook))
(fn defkey [name keys command] (definition :key name command nil keys))
(fn deftimer [name seconds ...]
  (definition :timer name `(fn [] ,...) nil seconds))
(fn defsignal [name events ...]
  (definition :signal name `(fn [] ,...) nil events))
(fn defview [name signals ...]
  (definition :view name `(fn [] ,...) nil signals))
(fn defclass [name supers slots]
  (assert-compile (<= (length supers) 1) "classes have at most one parent" name)
  (let [fields (icollect [_ field (ipairs slots)] (tostring field))
        parent (when (. supers 1) `(assert ,(. supers 1) "unknown superclass"))]
    (definition :class name `[,parent ,fields] nil)))

(fn defgeneric [name args ?doc]
  (definition :generic name (length args) ?doc))

(fn defmethod [name params ...]
  (assert-compile (and (> (length params) 0) (= 0 (% (length params) 2)))
                  "expected [argument class ...]" name)
  (let [args (sequence (sym "call-next-method"))
        classes (sequence)
        names [(tostring name)]]
    (for [i 1 (length params) 2]
      (table.insert args (. params i))
      (table.insert classes (. params (+ i 1)))
      (table.insert names (tostring (. params (+ i 1)))))
    (let [src (ast-source name)]
      `(__define :method ,(table.concat names "@") (fn [] (fn ,args ,...)) nil
                 {:generic ,name :classes ,classes} ,(or src.filename "?") ,(or src.line 1)))))

(fn watch [form] `(__watch ,(view form) (fn [] ,form)))
(fn deftable [name spec]
  (definition :table name `(fn [] ((. (require :fe.grid) :open) ,(.. "*" (tostring name) "*") ,spec))
              (.. "Browse the " (tostring name) " table.")))
(fn defprocess [name args ...] (definition :process name `(fn ,args ,...) nil))
(fn deftest [name ...] (definition :test name `(fn [] ,...) nil))
(fn expand [form] (view (macroexpand form)))

{: def : defn : defn- : defvar : defonce : defcustom : defcommand : defevent
 : defslash : defhook : defkey : deftimer : defsignal : defview : defclass : defgeneric : defmethod : watch : deftable : defprocess : deftest :macroexpand expand}
