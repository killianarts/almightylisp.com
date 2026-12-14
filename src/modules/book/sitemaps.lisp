(defpackage #:book/sitemaps
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:catalog #:book/catalog)))

(in-package #:book/sitemaps)

;;;; The book's section of the sitemap (see the magazine's sitemaps.lisp):
;;;; its first page, then its chapters, as catalog.lisp lists them.

(s:define-sitemap book
  "The book's first page and every chapter."
  :items (lambda () (cons nil (catalog:chapter-slugs)))
  :location (lambda (slug)
              (if slug
                  (s:url "book:book-chapter" :book-name catalog:*book-name* :slug slug)
                  (s:url "book:book-index" :book-name catalog:*book-name*))))
