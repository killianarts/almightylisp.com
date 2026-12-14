(defpackage #:magazine/sitemaps
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:model #:magazine/model)))

(in-package #:magazine/sitemaps)

;;;; The magazine's sections of the sitemap, which Shiso serves at
;;;; /sitemap.xml (shiso-sitemaps, mounted in src/main.lisp). The book's
;;;; section is in the book module.

(s:define-sitemap pages
  "The magazine's own pages."
  :routes ("magazine:index" "magazine:archive" "magazine:intel"))

(s:define-sitemap articles
  "Every published article, as of when it was published."
  :items #'model:magazine-articles
  :location (lambda (article)
              (s:url "magazine:article" :slug (model:article-slug article)))
  :lastmod #'model:article-date)
