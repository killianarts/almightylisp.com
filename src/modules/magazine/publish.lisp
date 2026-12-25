(defpackage #:magazine/publish
  (:use #:cl)
  (:local-nicknames (#:model #:magazine/model)
                    (#:docs #:magazine/docs)
                    (#:intel #:magazine/intel)
                    (#:og #:magazine/og-image)
                    (#:hhc #:magazine/hypermedia/components))
  (:export #:publish-site #:publish-docs #:publish-intel #:fetch-intel))

(in-package #:magazine/publish)

(defun publish-site (&optional (articles (model:magazine-articles))
                       (series (model:magazine-series)))
  "Write every magazine page to static/magazine/published/, removing pages of
articles that are gone, and draw the articles' preview images that aren't
drawn yet into its og/ folder. The running site renders the same pages from
the org files; this is the static copy. Returns the directory."
  ;; Before the pages: an article's page points at its image once it is drawn.
  ;; An image that can't be drawn doesn't keep the pages from being written.
  (handler-case (og:ensure-images articles series)
    (error (condition)
      (warn "Preview images not drawn: ~a" condition)))
  (let ((updates (intel:published-updates))
        (watching (intel:watch-count)))
    (press:publish-pages
     (model:publish-directory)
     (list* (list "index" (hhc:page-home articles series updates watching))
            (list "archive" (hhc:page-archive articles series))
            (list "intel" (hhc:page-intel updates watching))
            (mapcar (lambda (article)
                      (list (model:article-slug article) (hhc:page-article article articles series)))
                    articles)))))

;;; Intel is on two pages, / and /intel, which carry the "intel" cache tag
;;; (routes.lisp). The database has it, so the running site shows a change at
;;; once; the static copy and Cloudflare's have to be told.

(defun publish-intel (&key wait)
  "Write the static pages again, then tell Cloudflare that the pages with
Intel on them have changed. WAIT is PURGE-CDN's: true in a command, which
would otherwise end before the purge is sent."
  (handler-case (publish-site)
    (error (condition)
      (warn "Magazine publish failed: ~a" condition)))
  (shiso:purge-cdn :tags '("intel") :wait wait))

(defun fetch-intel (&key wait)
  "Fetch Intel's updates. Nobody has written a line for them yet, but the
site shows the followed projects' commits, so the pages have changed too.
Returns what INTEL:FETCH-UPDATES does."
  (multiple-value-prog1 (intel:fetch-updates)
    (publish-intel :wait wait)))

;;; The docs' pages go in folders of their own beside the magazine's, laid out
;;; as their addresses are: published/projects/shiso.html is /projects/shiso.

(defun docs-publish-directories ()
  (list (merge-pathnames "projects/" (model:publish-directory))
        (merge-pathnames "docs/" (model:publish-directory))))

(defun html-files (directory)
  (append (directory (merge-pathnames "*.html" directory))
          (mapcan #'html-files (uiop:subdirectories directory))))

(defun publish-docs (&optional (libraries (docs:libraries)))
  "Write /projects, every library's page and every page of the docs to
static/magazine/published/, and delete the pages of those that are gone.
Returns how many pages there are.

While the docs are private (DOCS:*PUBLIC*) nothing is written: a static file
under static/ is served to anyone. A copy left from earlier is deleted."
  (unless docs:*public*
    (dolist (directory (docs-publish-directories))
      (dolist (file (html-files directory))
        (delete-file file)))
    (return-from publish-docs 0))
  (let ((written nil))
    (flet ((write-at (address html)
             ;; ADDRESS is /projects/shiso; its file is that path under published/.
             (let* ((parts (remove "" (uiop:split-string address :separator "/") :test #'string=))
                    (directory (merge-pathnames
                                (make-pathname :directory (list* :relative (or (butlast parts)
                                                                               parts)))
                                (model:publish-directory))))
               (push (truename
                      (press:write-page directory
                                        (if (rest parts) (car (last parts)) "index")
                                        html))
                     written))))
      (write-at (docs:projects-path)
                (hhc:page-projects (docs:projects libraries) (docs:other-libraries libraries)))
      (dolist (library libraries)
        (write-at (docs:library-path library) (hhc:page-library library))
        (dolist (page (docs:library-pages library))
          (write-at (docs:page-path page) (hhc:page-doc page)))))
    (dolist (directory (docs-publish-directories))
      (dolist (file (html-files directory))
        (unless (member (truename file) written :test #'equal)
          (delete-file file))))
    (length written)))
