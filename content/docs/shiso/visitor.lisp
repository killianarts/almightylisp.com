;;;; A visitor for these pages: reads a page of the server on port 8080 with curl,
;;;; and sends its form back as a browser does, with the page's CSRF token and its
;;;; session cookie. Pages load it from a hidden "# RUN:" line.

(in-package :cl-user)

(defvar *cookies* (namestring (merge-pathnames (format nil "shiso-cookies-~a" (random 1000000 (make-random-state t)))
                                               (uiop:temporary-directory))))

(defun curl (path &rest arguments)
  (remove #\Return
          (uiop:run-program (append (list "curl" "-s" "--max-time" "8" "-b" *cookies* "-c" *cookies*)
                                    arguments
                                    (list (format nil "http://127.0.0.1:8080~a" path)))
                            :output :string :ignore-error-status t)))

(defun token (html)
  (let ((start (search "value=\"" html :start2 (or (search "_csrf_token" html) (error "No token in ~a" html)))))
    (subseq html (+ start 7) (position #\" html :start (+ start 7)))))

(defun post (path &rest names-and-values)
  "Read the form at PATH, fill it in, and send it. Returns the answer, with its headers."
  (apply #'curl path "-i"
         "--data-urlencode" (format nil "_csrf_token=~a" (token (curl path)))
         (loop for (name value) on names-and-values by #'cddr
               append (list "--data-urlencode" (format nil "~a=~a" name value)))))
