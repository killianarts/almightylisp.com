(require :asdf)

;; Limit `asdf's search for systems to this project's root, with optional
;; untracked local overrides in `dev-sources.lisp' (ignored by build/deploy).
(let ((dev-sources (probe-file (merge-pathnames "dev-sources.lisp" (uiop:getcwd)))))
  (asdf:initialize-source-registry
   `(:source-registry
     ,@(when dev-sources
         (uiop:read-file-forms dev-sources))
     (:tree ,(uiop:getcwd))
     :ignore-inherited-configuration)))

(asdf:load-system "almightylisp")
