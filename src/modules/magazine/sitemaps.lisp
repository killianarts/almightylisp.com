(defpackage #:magazine/sitemaps
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:model #:magazine/model)
                    (#:docs #:magazine/docs)))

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

;; The docs' sitemaps, left out until the docs are public (DOCS:*PUBLIC*):
;; remove the #+(or) in front of each, and add "magazine:projects" to PAGES.

;; Each library's page at its one address: a project's is under /projects.
#+(or)
(s:define-sitemap libraries
  "Our projects, and the other libraries documented here."
  :items #'docs:libraries
  :location #'docs:library-path
  :lastmod #'docs:library-date)

#+(or)
(s:define-sitemap docs
  "Every page of the docs, as of the date it gives."
  :items #'docs:all-pages
  :location #'docs:page-path
  :lastmod #'docs:page-date)
