;;;; Runs an app from these pages with no window, for the snippets that click and
;;;; type. Pages load it from a hidden "# RUN:" line. The app, its events and the
;;;; machine interface are the library's own; only the measuring of text is its
;;;; tests' stand-in, in which every character is 8 points wide.

(in-package :cl-user)

(defun windowless-session (constructor &key (width 360) (height 320))
  (let* ((state (almighty-bolt/internals:make-kept-state))
         (app (almighty-bolt/internals:with-kept-state (state)
                (almighty-bolt/app:make-app-instance constructor)))
         (context (almighty-bolt/test-support/fake-context:make-fake-context
                   :width (float width) :height (float height)))
         (list (almighty-bolt/internals:make-display-list :capacity 8192)))
    (flet ((draw () (almighty-bolt/internals:settle-frame app context list)))
      (draw)
      (almighty-bolt/machine:make-session
       :app (lambda () app)
       :deliver (lambda (event)
                  (almighty-bolt/internals:handle-event app event)
                  (draw))
       :settle #'draw
       :on-main #'funcall))))
