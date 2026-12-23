(defpackage #:magazine
  (:use #:cl)
  (:local-nicknames (#:model #:magazine/model)
                    (#:docs #:magazine/docs)
                    (#:pub #:magazine/publish))
  (:export #:publish))

(in-package #:magazine)

(defun publish ()
  "Read content/magazine/ and content/docs/ again and write
static/magazine/published/.

The server publishes by itself whenever an org file changes, so this is only
needed to force it."
  (model:take-changes)
  (docs:take-changes)
  (pub:publish-docs)
  (pub:publish-site))
