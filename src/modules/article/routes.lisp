(defpackage #:article/routes
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:controllers #:article/controllers)))

(in-package #:article/routes)

(s:define-module article
  (:cache :page)
  (:urls (:GET "/" #'controllers:index "index")
         ;; A form carries its session's CSRF token: no cache may keep it.
         ((:GET :POST) "/create" 'controllers:article-create "create" :cache :no-store)))
