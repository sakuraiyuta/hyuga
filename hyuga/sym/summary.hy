(require hyrule * :readers *)
(require hyrule.argmove [-> ->>])
(import hyrule.collections [walk])

(import hy.models [Expression Keyword List String Symbol])
(import toolz.itertoolz *)

(import hyuga.log *)
(import hyuga.sym.helper *)

(defn get-defn-summary
  [form]
  (setv ret {"name" ""
             "type" "defn"
             "docs" ""
             "decorators" None
             "args" ""
             "pos" None})
  (if (-> form second (isinstance List))
    (do
      (.update ret {"decorator" (second form)})
      (.update ret {"name" (->> form (nth 2) fix-hy-symbol)})
      (.update ret {"pos" #((getattr (nth 2 form) "start_line")
                            (getattr (nth 2 form) "start_column"))})
      (.update ret {"args" (nth 3 form)})
      (when (isinstance (nth 4 form) String)
        (.update ret {"docs" (->> (nth 4 form) str)})))
    (do
      (.update ret {"name" (-> form second fix-hy-symbol)})
      (.update ret {"pos" #((getattr (second form) "start_line")
                            (getattr (second form) "start_column"))})
      (.update ret {"args" (->> form (nth 2))})
      (when (isinstance (nth 3 form) String)
        (.update ret {"docs" (-> (nth 3 form) str)}))))
  ret)

(defn get-defclass-methods
  [forms ret]
  "TODO: doc"
  ;; TODO: split static/object method and keep info
  (walk #%(when (isinstance %1 Expression)
            (let [summary (get-defn-summary %1)
                  methods (get ret "methods")]
              (.append methods summary)
              (.update ret {"methods" methods}))
            %1)
        #%(return %1)
        forms))

(defn get-defclass-summary
  [form]
  "TODO: doc"
  (setv ret {"name" (-> form second fix-hy-symbol)
             "type" "defclass"
             "docs" ""
             "inherits" (nth 2 form)
             "methods" []
             "pos" #((getattr (second form) "start_line")
                     (getattr (second form) "start_column"))})
  (let [doc-exists? (isinstance (nth 3 form) String)
        method-forms (if doc-exists?
                       (drop 3 form)
                       (drop 2 form))]
    (when doc-exists?
      (.update ret {"docs" (-> (nth 3 form) str)}))
    (get-defclass-methods method-forms ret))
  ;; TODO: get properties in __init__ if exists
  ret)

(defn get-setv-summary
  [form]
  "TODO: doc"
  {"name" (-> form second fix-hy-symbol)
   "type" "setv"
   "value" (nth 2 form)
   "docs" (->> form (nth 2) fix-hy-symbol)
   "pos" #((getattr (second form) "start_line")
           (getattr (second form) "start_column"))})

(defn get-import-includes
  [names]
  "Convert the name list of an import entry (e.g. `[x y]`) to Python names."
  (->> names
       (walk #%(-> %1 fix-hy-symbol)
             #%(return %1))
       hy.eval
       (filter #%(not (= ":as" %1)))
       (map sym-hy->py)
       list))

(defn get-import-summaries
  [form]
  "Return a summary for each module imported by an `import` form.

  e.g. `(import a b.c [x y] d :as e)` returns the summaries of `a`, `b.c` and `d`."
  (setv ret []
        alias-next? False)
  (for [elem (drop 1 form)]
    (cond
      ;; the alias name after `:as`
      alias-next?
      (setv alias-next? False)

      (isinstance elem List)
      (when ret
        (.update (get ret -1) {"includes" (get-import-includes elem)}))

      ;; a module name: `a` is a Symbol, `b.c` is read as `(. b c)`
      (or (and (isinstance elem Symbol)
               (not (= elem (Symbol "*"))))
          (isinstance elem Expression))
      (.append ret {"name" (fix-hy-symbol elem)
                    "type" "import"
                    "pos" #((getattr elem "start_line")
                            (getattr elem "start_column"))
                    "includes" None})

      ;; `*`, `:as` and other options: load all symbols of the module
      True
      (do
        (when (= elem (Keyword "as"))
          (setv alias-next? True))
        (when ret
          (.update (get ret -1) {"includes" "*"})))))
  ret)

(defn get-import-summary
  [form]
  "Return the summary of the first module imported by an `import` form."
  (first (get-import-summaries form)))

(defn get-require-summary
  [form]
  "TODO: doc"
  ;; TODO: implement require form parser
  (setv ret {"name" (-> form second fix-hy-symbol)
             "type" "require"
             "pos" #((getattr (second form) "start_line")
                     (getattr (second form) "start_column"))
             "includes" []})
  ret)

(defn get-defmacro-summary
  [form]
  "TODO: doc"
  ;; TODO: implement defmacro form parser
  (setv ret {"name" (-> form second fix-hy-symbol)
             "type" "defmacro"
             "pos" #((getattr (second form) "start_line")
                     (getattr (second form) "start_column"))
             "includes" []})
  ret)

(defn get-unknown-def-summary
  [form]
  "TODO: doc"
  {"name" (-> form second fix-hy-symbol)
   "type" (-> form first fix-hy-symbol)
   "pos" #((getattr (second form) "start_line")
           (getattr (second form) "start_column"))})

(defn get-form-summary
  [form]
  (let [hytype (-> form first str)]
    (branch (= hytype it)
            "defn" (get-defn-summary form)
            "defclass" (get-defclass-summary form)
            "defmacro" (get-defmacro-summary form)
            "setv" (get-setv-summary form)
            "import" (get-import-summary form)
            "require" (get-require-summary form)
            else (cond
                   (.startswith hytype "def")
                   (get-unknown-def-summary form)
                   True None))))
