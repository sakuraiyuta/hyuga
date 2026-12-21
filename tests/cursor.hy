(import pytest)
(import types [SimpleNamespace])

(import hyuga.cursor [cursor-prefix])

(defn fake-server
  [source]
  (SimpleNamespace
    :workspace (SimpleNamespace
                 :get_text_document (fn [uri] (SimpleNamespace :source source)))))

(defn [(pytest.mark.parametrize
         #("source" "cn" "expected")
         [#("(" 1 "")
          #("  (" 3 "")
          #("(se" 3 "se")
          #("(print (" 8 "")
          #("(foo " 5 None)
          #("" 0 None)])]
  test_cursor-prefix
  [source cn expected]
  (assert (= (cursor-prefix (fake-server source) "file:///dummy.hy" 0 cn)
             expected)))
