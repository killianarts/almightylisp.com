(defpackage #:magazine/docs
  (:use #:cl)
  (:local-nicknames (#:model #:magazine/model))
  (:export
   ;; Libraries
   #:library #:library-name #:library-code #:library-title #:library-headline-lines
   #:library-subtitle #:library-summary #:library-version #:library-status
   #:library-license #:library-platforms #:library-needs #:library-source
   #:library-roadmap #:library-verified #:library-project #:library-sections
   #:library-pages #:library-date #:project-p
   ;; Pages
   #:page #:page-library #:page-kind #:page-slug #:page-title #:page-title-lines
   #:page-subtitle #:page-author #:page-date #:page-verified #:page-number
   #:page-related #:page-sections
   ;; Kinds
   #:*kinds* #:kind-folder #:kind-label #:kind-name #:kind-code #:kind-summary
   ;; The loaded docs
   #:libraries #:projects #:other-libraries #:find-library #:find-page
   #:pages-of-kind #:page-serial #:page-place #:neighbour #:related-pages
   #:all-pages #:take-changes
   ;; Whether the public may see them
   #:*public*
   ;; Links
   #:resolve-link #:library-path #:page-path #:projects-path
   ;; Parsing, for tests and tools
   #:parse-library #:parse-page #:load-docs #:docs-directory))

(in-package #:magazine/docs)

(defparameter *public* nil
  "True when the docs are ready for the public. Until then they are for staff
only: the routes in routes.lisp ask for a staff login and are never cached,
no page links to them, the sitemaps leave them out, and no static copy is
written (see PUBLISH-DOCS). To make them public, set this to T, and take
:guard and :cache off the docs' routes in routes.lisp.")

;;;; The docs: Common Lisp libraries, and their documentation in the four
;;;; kinds Diataxis names, read from org files.
;;;
;;; content/docs/README.org is the writers' guide. In short: a folder in
;;; content/docs/ is a library, and its library.org describes it. A page is
;;; content/docs/<library>/<kind>/<slug>.org.
;;;
;;; A library with a #+PROJECT number is one of Almighty Lisp's own. Its page
;;; is /projects/<library>, with the text of its library.org as an overview.
;;; Any other library's page is /docs/<library>, and lists its docs. Both
;;; kinds of library keep their pages at /docs/<library>/<kind>/<slug>, so
;;; there is one model, one page template and one address for a page.
;;;
;;; Everything is checked as it is read, links included: a mistake is an
;;; error that names the file.

(defstruct library
  name code title headline-lines subtitle summary version status license
  platforms needs source roadmap verified
  ;; Its place on /projects, from 1, or NIL for a library that isn't ours.
  project
  sections pages pathname)

(defstruct page
  library kind slug title title-lines subtitle author date verified
  ;; Its place among the library's pages of its kind, from 1.
  number
  ;; (kind-folder . slug) of pages on the same subject.
  related
  sections pathname)

(defun project-p (library)
  (and (library-project library) t))

;;; The four kinds, in the order the contents lists them.

(defparameter *kinds*
  '(("tutorials" "Tutorial" "Tutorials" "TU"
     "Learn by building something, with every step and its result.")
    ("how-to" "How-to" "How-to guides" "HT"
     "Get one task done, and see what goes wrong.")
    ("reference" "Reference" "Reference" "RF"
     "Look something up: every name, argument and default.")
    ("explanation" "Explanation" "Explanation" "EX"
     "Understand how it works, and why it is made that way."))
  "Folder, #+TYPE, plural name, serial code and purpose of each kind.")

(defun kind-entry (folder)
  (or (assoc folder *kinds* :test #'string=)
      (error "~s isn't a kind of documentation." folder)))

(defun kind-folder (kind) (first kind))
(defun kind-label (folder) (second (kind-entry folder)))
(defun kind-name (folder) (third (kind-entry folder)))
(defun kind-code (folder) (fourth (kind-entry folder)))
(defun kind-summary (folder) (fifth (kind-entry folder)))

;;; Addresses. They are written out here, where links are checked as the files
;;; are read, which can be before the routes are defined (routes.lisp has the
;;; same three).

(defun projects-path () "/projects")

(defun library-path (library)
  (format nil "~a/~a" (if (project-p library) "/projects" "/docs") (library-name library)))

(defun page-path (page)
  (format nil "/docs/~a/~a/~a" (library-name (page-library page)) (page-kind page)
          (page-slug page)))

;;; Reading

(defparameter *library-keywords*
  '("CODE" "TITLE" "HEADLINE" "SUBTITLE" "SUMMARY" "VERSION" "STATUS" "LICENSE"
    "PLATFORMS" "NEEDS" "SOURCE" "ROADMAP" "VERIFIED" "PROJECT"))

(defparameter *page-keywords*
  '("TITLE" "SUBTITLE" "AUTHOR" "DATE" "TOPIC" "TYPE" "LIBRARY" "VERIFIED"
    "NUMBER" "RELATED"))

(defun docs-directory ()
  (merge-pathnames "content/docs/" (model:project-root)))

(defun check-keywords (document allowed where)
  (loop for name being the hash-keys of (press:document-keywords document)
        unless (member name allowed :test #'string=)
          do (warn "~a: #+~a isn't a keyword here; it is ignored." where name)))

(defun check-intro (document)
  (when (press:document-intro document)
    (error "Text before the first heading: ~s" (first (press:document-intro document)))))

(defun required (document name)
  (or (press:document-keyword document name) (error "#+~a is required." name)))

(defun count-from-1 (document name)
  "The number #+NAME gives, or NIL when it isn't there."
  (let ((text (press:document-keyword document name)))
    (when text
      (or (let ((n (ignore-errors (parse-integer text)))) (and n (plusp n) n))
          (error "#+~a must be a number from 1; got ~s." name text)))))

(defun parse-library (text &key name pathname)
  "The library in TEXT, a library.org. NAME is its folder's. A project's has
a body, its overview; another library's is keywords alone."
  (let ((document (press:parse-org text)))
    (check-keywords document *library-keywords* (or pathname name))
    (check-intro document)
    (flet ((value (key) (press:document-keyword document key)))
      (let ((project (count-from-1 document "PROJECT"))
            (code (string-upcase (required document "CODE")))
            (title (required document "TITLE")))
        (when (find code *kinds* :key #'fourth :test #'string=)
          (error "#+CODE ~a is a kind's code; choose another." code))
        (if project
            (dolist (key '("HEADLINE" "SUBTITLE" "VERSION" "LICENSE" "PLATFORMS" "NEEDS"
                           "SOURCE" "VERIFIED"))
              (required document key))
            (when (press:document-sections document)
              (error "Only a project's library.org has a body; give it #+PROJECT, or move the text to a page.")))
        (make-library
         :name name :code code :title title
         :headline-lines (press:split-breaks (or (value "HEADLINE") title))
         :subtitle (or (value "SUBTITLE") (required document "SUMMARY"))
         :summary (required document "SUMMARY")
         :version (required document "VERSION")
         :status (value "STATUS") :license (value "LICENSE")
         :platforms (value "PLATFORMS") :needs (value "NEEDS")
         :source (required document "SOURCE") :roadmap (value "ROADMAP")
         :verified (value "VERIFIED")
         :project project
         :sections (model:prepare-sections (press:document-sections document))
         :pathname pathname)))))

(defun parse-page-reference (text)
  "(kind . slug) of TEXT, a page as kind/slug."
  (let ((slash (position #\/ text)))
    (unless slash
      (error "~s isn't a page: write it as how-to/some-page." text))
    (cons (kind-folder (kind-entry (subseq text 0 slash))) (subseq text (1+ slash)))))

(defun parse-page (text &key library kind slug pathname)
  "The page in TEXT. LIBRARY is a library, KIND its folder's name."
  (let ((document (press:parse-org text)))
    (check-keywords document *page-keywords* (or pathname slug))
    (check-intro document)
    (unless (string-equal (required document "TYPE") (kind-label kind))
      (error "#+TYPE is ~a, but the file is in ~a/, for ~a."
             (required document "TYPE") kind (kind-label kind)))
    (unless (string= (required document "LIBRARY") (library-name library))
      (error "#+LIBRARY is ~a, but the file is in ~a/."
             (required document "LIBRARY") (library-name library)))
    (unless (model:safe-slug-p slug)
      (error "The filename ~s must be letters, digits and hyphens, and not archive or index." slug))
    (unless (press:document-sections document)
      (error "The page has no sections."))
    (let ((lines (press:split-breaks (required document "TITLE"))))
      (make-page
       :library library :kind kind :slug slug
       :title-lines lines :title (press:join-lines lines)
       :subtitle (required document "SUBTITLE")
       :author (required document "AUTHOR")
       :date (press:parse-date (required document "DATE"))
       :verified (required document "VERIFIED")
       :number (or (count-from-1 document "NUMBER") (error "#+NUMBER is required."))
       :related (mapcar #'parse-page-reference
                        (press:split-words (press:document-keyword document "RELATED" "")))
       :sections (model:prepare-sections (press:document-sections document))
       :pathname pathname))))

(defun read-text (file)
  (uiop:read-file-string file :external-format :utf-8))

(defun read-kind (library kind directory)
  "LIBRARY's pages of KIND, in order: numbered 1, 2, 3 with none left out."
  (let ((pages (sort (press:load-files
                      (press:org-files (merge-pathnames (format nil "~a/" kind) directory))
                      (lambda (file)
                        (parse-page (read-text file) :library library :kind kind
                                                     :slug (pathname-name file) :pathname file)))
                     #'< :key #'page-number)))
    (loop for page in pages
          for n from 1
          unless (= n (page-number page))
            do (error "~a's ~a pages should be numbered 1 to ~d, each once; ~a is ~d."
                      (library-name library) kind (length pages) (page-slug page)
                      (page-number page)))
    pages))

(defun read-library (directory)
  (let ((file (merge-pathnames "library.org" directory))
        (name (car (last (pathname-directory directory)))))
    (unless (probe-file file)
      (error "~a has no library.org." (uiop:native-namestring directory)))
    (dolist (sub (uiop:subdirectories directory))
      (kind-entry (car (last (pathname-directory sub)))))
    (let ((library (first (press:load-files
                           (list file)
                           (lambda (file)
                             (parse-library (read-text file) :name name :pathname file))))))
      (setf (library-pages library)
            (loop for kind in *kinds*
                  append (read-kind library (kind-folder kind) directory)))
      library)))

;;; Links. In a page of the docs, or a project's overview, [[target][label]]
;;; takes any of:
;;;
;;;   *Some heading                 a section of the same page
;;;   how-to/parse-a-timestring     a page of the same library
;;;   lack/how-to/write-a-middleware   a page of another
;;;   /projects/shiso, https://...  an address, as written
;;;   a-slug                        an article of the magazine

(defun split-target (target)
  "TARGET's parts between slashes, and what follows its #, if anything."
  (let* ((hash (position #\# target))
         (path (subseq target 0 hash)))
    (values (loop with start = 0
                  for slash = (position #\/ path :start start)
                  collect (subseq path start slash)
                  while slash
                  do (setf start (1+ slash)))
            (when hash (subseq target hash)))))

(defun resolve-link (target library)
  "The address of TARGET in a page of LIBRARY's docs, or NIL when it isn't one
of the docs' own ways to write a link, and so is an article's."
  (cond ((zerop (length target)) nil)
        ((char= (char target 0) #\*) (format nil "#~a" (press:slugify (subseq target 1))))
        ((or (char= (char target 0) #\/) (search "://" target)) target)
        (t (multiple-value-bind (parts fragment) (split-target target)
             (case (length parts)
               (2 (format nil "/docs/~a/~{~a~^/~}~@[~a~]" (library-name library) parts fragment))
               (3 (format nil "/docs/~{~a~^/~}~@[~a~]" parts fragment)))))))

(defun map-links (function sections)
  "Call FUNCTION with the target of every link in SECTIONS."
  (labels ((inlines (list)
             (dolist (inline list)
               (cond ((stringp inline))
                     ((eq (first inline) :code))
                     ((eq (first inline) :link) (funcall function (second inline)))
                     (t (inlines (second inline))))))
           (text (text) (inlines (press:parse-inlines text)))
           (walk (block)
             (ecase (first block)
               (:p (text (second block)))
               ((:h :src))
               (:table (mapc #'text (second block))
                (dolist (row (third block)) (mapc #'text row)))
               (:list (loop for (paragraphs sublists) in (third block)
                            do (mapc #'text paragraphs)
                               (mapc #'walk sublists)))
               ((:note :quote) (mapc #'text (third block))))))
    (dolist (section sections)
      (mapc #'walk (model:section-blocks section)))))

(defun section-ids (sections)
  (mapcar #'model:section-id sections))

(defun check-links (libraries)
  "Signal an error for a link to a page of the docs, or a section of one, that
isn't there. Links elsewhere on the site, and off it, aren't followed."
  (let ((known (make-hash-table :test #'equal)))
    ;; Address to the ids of its sections.
    (setf (gethash (projects-path) known) nil)
    (dolist (library libraries)
      (setf (gethash (library-path library) known)
            (append (mapcar #'kind-folder *kinds*) (section-ids (library-sections library))))
      (dolist (page (library-pages library))
        (setf (gethash (page-path page) known) (section-ids (page-sections page)))))
    (flet ((check (sections library own-path pathname)
             (map-links
              (lambda (target)
                (let ((address (resolve-link target library)))
                  (when (and address
                             (or (char= (char address 0) #\#)
                                 (uiop:string-prefix-p "/docs" address)
                                 (uiop:string-prefix-p "/projects" address)))
                    (let* ((hash (position #\# address))
                           (path (if (eql hash 0) own-path (subseq address 0 hash)))
                           (id (when hash (subseq address (1+ hash)))))
                      (multiple-value-bind (ids found) (gethash path known)
                        (unless (and found (or (null id) (member id ids :test #'string=)))
                          (error "~a links to [[~a]], which isn't there."
                                 (uiop:native-namestring pathname) target)))))))
              sections)))
      (dolist (library libraries)
        (check (library-sections library) library (library-path library)
               (library-pathname library))
        (dolist (page (library-pages library))
          (check (page-sections page) library (page-path page) (page-pathname page))
          (loop for (kind . slug) in (page-related page)
                unless (find-page library kind slug)
                  do (error "~a: #+RELATED names ~a/~a, which isn't there."
                            (uiop:native-namestring (page-pathname page)) kind slug)))))))

(defun load-docs ()
  "Every library, projects first in their order, then the rest by name."
  (let* ((all (mapcar #'read-library (uiop:subdirectories (docs-directory))))
         (projects (sort (remove-if-not #'project-p all) #'< :key #'library-project))
         (others (sort (remove-if #'project-p all) #'string< :key #'library-name))
         (libraries (append projects others)))
    (model:check-unique libraries #'library-code "Two libraries use the code ~a.")
    (model:check-unique projects #'library-project "Two projects are number ~d.")
    (check-links libraries)
    libraries))

;;; The loaded docs

(defvar *docs*
  (press:make-collection :directories (list (docs-directory)) :recursive t :load #'load-docs))

(defun libraries ()
  (press:collection-items *docs*))

(defun take-changes ()
  "True once after the org files change: time to publish again."
  (press:take-changes *docs*))

(defun projects (&optional (libraries (libraries)))
  (remove-if-not #'project-p libraries))

(defun other-libraries (&optional (libraries (libraries)))
  (remove-if #'project-p libraries))

(defun find-library (name &optional (libraries (libraries)))
  (find name libraries :key #'library-name :test #'string=))

(defun find-page (library kind slug)
  (find-if (lambda (page) (and (string= kind (page-kind page)) (string= slug (page-slug page))))
           (library-pages library)))

(defun all-pages (&optional (libraries (libraries)))
  (mapcan (lambda (library) (copy-list (library-pages library))) libraries))

(defun pages-of-kind (library kind)
  (remove kind (library-pages library) :key #'page-kind :test-not #'string=))

(defun library-date (library)
  "When the newest of LIBRARY's pages is dated, or NIL when it has none."
  (first (sort (mapcar #'page-date (library-pages library)) #'press:date>)))

(defun page-serial (page)
  "LT-HT-04: the library, the kind, and the page's place in it."
  (format nil "~a-~a-~2,'0d" (library-code (page-library page)) (kind-code (page-kind page))
          (page-number page)))

(defun page-place (page)
  "How-to 4 of 7."
  (format nil "~a ~d of ~d" (kind-label (page-kind page)) (page-number page)
          (length (pages-of-kind (page-library page) (page-kind page)))))

(defun neighbour (page offset)
  "The page OFFSET places after PAGE in the library's whole order, or NIL."
  (let* ((pages (library-pages (page-library page)))
         (index (+ offset (position page pages))))
    (when (<= 0 index (1- (length pages)))
      (nth index pages))))

(defun related-pages (page)
  "PAGE's #+RELATED pages, or without any the first page of each other kind."
  (let ((library (page-library page)))
    (if (page-related page)
        (loop for (kind . slug) in (page-related page) collect (find-page library kind slug))
        (loop for kind in *kinds*
              for first = (unless (string= (kind-folder kind) (page-kind page))
                            (first (pages-of-kind library (kind-folder kind))))
              when first collect first))))
