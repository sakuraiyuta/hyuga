(import os [makedirs])
(import os.path [join])

(import hyuga.uri.helper)
(import hyuga.uri.helper [get-venv get-poetry-venv get-site-packages])

(defn make-venv
  [base]
  (let [site-packages (join base "lib" "python3.12" "site-packages")]
    (makedirs site-packages)
    site-packages))

(defn without-poetry
  [monkeypatch]
  (monkeypatch.setattr hyuga.uri.helper "which" (fn [_] None)))

(defn with-poetry-venv
  [monkeypatch venv-path]
  (monkeypatch.setattr hyuga.uri.helper "which" (fn [_] "/usr/bin/poetry"))
  (monkeypatch.setattr hyuga.uri.helper "get_poetry_venv" (fn [_] venv-path)))

(defn test_get-venv-without-poetry-and-dot-venv
  [tmp-path monkeypatch]
  (without-poetry monkeypatch)
  (assert (is (get-venv f"file://{tmp-path}") None)))

(defn test_get-venv-dot-venv
  [tmp-path monkeypatch]
  (without-poetry monkeypatch)
  (let [site-packages (make-venv (join tmp-path ".venv"))]
    (assert (= (get-venv f"file://{tmp-path}") site-packages))))

(defn test_get-venv-poetry-without-env-falls-back-to-dot-venv
  [tmp-path monkeypatch]
  (with-poetry-venv monkeypatch None)
  (let [site-packages (make-venv (join tmp-path ".venv"))]
    (assert (= (get-venv f"file://{tmp-path}") site-packages))))

(defn test_get-venv-poetry-env-first
  [tmp-path monkeypatch]
  (let [poetry-site-packages (make-venv (join tmp-path "poetry-env"))]
    (with-poetry-venv monkeypatch (join tmp-path "poetry-env"))
    (make-venv (join tmp-path ".venv"))
    (assert (= (get-venv f"file://{tmp-path}") poetry-site-packages))))

(defn test_get-site-packages-without-site-packages
  [tmp-path]
  (makedirs (join tmp-path "lib" "python3.12"))
  (assert (is (get-site-packages (str tmp-path)) None)))

(defn test_get-poetry-venv-missing-root
  [tmp-path]
  (assert (is (get-poetry-venv (join tmp-path "missing")) None)))
