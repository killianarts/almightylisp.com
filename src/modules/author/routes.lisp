(defpackage #:author/routes
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:controllers #:author/controllers)))

(in-package #:author/routes)

(s:define-module author
  (:cache :page)
  (:urls (:GET "/" #'controllers:index "index")
         ;; A form carries its session's CSRF token: no cache may keep it.
         ((:GET :POST) "/create" 'controllers:author-create "create" :cache :no-store)))
