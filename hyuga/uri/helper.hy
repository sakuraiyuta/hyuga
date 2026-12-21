(require hyrule * :readers *)
(require hyrule.argmove [-> ->>])
(import os [listdir getcwd])
(import os.path [isdir join :as path-join])
(import re [sub])
(import subprocess)
(import shutil [which])
(import toolz.itertoolz *)
(import hyuga.log [logger])

(defn remove-uri-prefix
  [uri]
  (sub "^[a-z]+://" "" uri))

(defn get-poetry-venv
  [root-path]
  "Return the path of the poetry venv for `root-path`, or None if there is none."
  (try
    (let [result (subprocess.run
                   ["poetry" "env" "info" "-p"]
                   :cwd root-path
                   :stdout subprocess.PIPE
                   :stderr subprocess.DEVNULL)
          venv-path (.strip (result.stdout.decode "utf-8"))]
      (when (and (= result.returncode 0) venv-path)
        venv-path))
    (except [e OSError]
      (logger.debug f"get-poetry-venv: failed to run poetry. root-path={root-path}, e={e}")
      None)))

(defn get-site-packages
  [venv-path]
  "Return the site-packages directory in `venv-path`, or None if there is none."
  (let [lib-path (path-join venv-path "lib")]
    (when (isdir lib-path)
      (for [python-dir (sorted (listdir lib-path))]
        (let [site-packages (path-join lib-path python-dir "site-packages")]
          (when (isdir site-packages)
            (return site-packages)))))
    None))

(defn get-venv
  [root-uri]
  "Return the site-packages directory of the project venv, or None if not found.

  The poetry venv is tried first if poetry is installed, then `.venv` in the project root."
  (let [root-path (if (is-not root-uri None)
                      (remove-uri-prefix root-uri)
                      (getcwd))
        candidates [(when (which "poetry")
                      (get-poetry-venv root-path))
                    (path-join root-path ".venv")]]
    (for [venv-path candidates]
      (when venv-path
        (let [site-packages (get-site-packages venv-path)]
          (when site-packages
            (return site-packages)))))
    (logger.debug f"get-venv: venv not found. root-path={root-path}")
    None))
