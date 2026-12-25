(defpackage #:magazine/commands
  (:use #:cl)
  (:local-nicknames (#:intel #:magazine/intel)
                    (#:pub #:magazine/publish)))

(in-package #:magazine/commands)

;;;; The magazine's management commands. They run beside the server, in a
;;;; process of their own, on the same database.

(shiso:define-command "intel-fetch"
    (:description "Fetch Intel's updates into the desk's queue. A timer runs this on the server.")
  (multiple-value-bind (added problems) (pub:fetch-intel :wait t)
    (format t "~&Added ~d update~:p to the queue.~%~{Not reached: ~a~%~}" added problems)))

(shiso:define-command "intel-import"
    (:description "Bring in the files Intel was kept in before the database. What the database has already is left as it is."
     :usage "DIRECTORY"
     :args directories)
  (unless (= 1 (length directories))
    (error "Name the directory the files are in: intel-import DIRECTORY"))
  (destructuring-bind (&key projects blogs updates published bad)
      (intel:import-intel (uiop:parse-native-namestring (first directories) :ensure-directory t))
    (format t "~&Added ~d project~:p, ~d blog~:p and ~d update~:p, ~d of them published.~%~{Couldn't read: ~a~%~}"
            projects blogs updates published bad))
  (pub:publish-intel :wait t))
