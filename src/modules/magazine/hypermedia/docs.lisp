(in-package #:magazine/hypermedia/components)

;;;; Projects and docs (Figma: Almighty Documentation, Docs C · Field manual).
;;;
;;; Three pages on the magazine's sheet, for the libraries docs.lisp reads
;;; from content/docs/:
;;;
;;;   page-projects   /projects: a card for each of our projects, then the
;;;                   other libraries documented here
;;;   page-library    a library's own page: its lede, its overview when it is
;;;                   a project, and the hub, its docs in their four kinds
;;;   page-doc        one page of the docs
;;;
;;; The last two are the article page's bands: the lede with the contents
;;; beside it, the sections, and the end band. Where a series' parts go are
;;; the library's four kinds of documentation, and where the rest of a series
;;; goes are the pages before and after, and the same subject in the other
;;; kinds.

(defun project-count (n)
  (format nil "~d project~:p" n))

(defun page-count (n)
  (format nil "~d page~:p" n))

(defun kind-anchor (library kind)
  "Where the hub on LIBRARY's page lists its pages of KIND."
  (format nil "~a#~a" (docs:library-path library) kind))

;;; The lede

(defun render-docs-lede (title-lines tags dek spec &rest links)
  "A headline over its TAGS, then the DEK beside SPEC. TAGS are the outlined
one and the filled one. LINKS, each (label href), are buttons under the spec;
without any, a hazard plate."
  (ah:</>
   (header :class "neo-lead art-lede"
     (render-crop-marks)
     (render-headline title-lines :class "art-headline")
     (div :class "series-tags"
       (span :class "series-tag outline" (format nil "[ ~a ]" (first tags)))
       (span :class "series-tag filled" (second tags))
       (span :class "series-tag slashes" :aria-hidden t "//////////////"))
     (render-hatch)
     (div :class "neo-lead-row"
       (p :class "neo-dek" (render-inlines dek))
       (div :class "neo-lead-meta"
         (render-spec spec :class "spec byline-spec")
         (if links
             (loop for (label href) in links
                   collect (ah:</> (a :class "neo-cta" :href href label)))
             (ah:</> (span :class "hazard-plate" :aria-hidden t))))))))

;;; The contents: the four kinds, with the pages of each under it on the
;;; library's page, and on a page of the docs, those of its own kind.

(defun render-kind-rows (library kind number &key open page)
  (cons (render-contents-row (two-digits number) (docs:kind-name kind)
                             :href (kind-anchor library kind))
        (when open
          (loop for one in (docs:pages-of-kind library kind)
                for here = (eq one page)
                collect (render-contents-row
                         (princ-to-string (docs:page-number one)) (docs:page-title one)
                         :href (unless here (docs:page-path one))
                         :class (if here "contents-row sub current" "contents-row sub"))))))

(defun render-docs-contents (library &optional page)
  (ah:</>
   (nav :class "contents-panel in-series" :aria-label "Documentation"
     (render-crop-marks '("tr" "bl"))
     (p :class "contents-title"
       (span (if page
                 (ah:</> (a :href (docs:library-path library) (docs:library-title library)))
                 "Documentation"))
       (span :class "contents-folio"
         (if page
             (docs:page-place page)
             (page-count (length (docs:library-pages library))))))
     (ol :class "contents-list"
       (loop for kind in (mapcar #'docs:kind-folder docs:*kinds*)
             for n from 1
             append (render-kind-rows library kind n
                                      :page page
                                      :open (or (null page)
                                                (string= kind (docs:page-kind page))))))
     (render-hatch))))

(defun render-docs-head (lede contents side)
  (ah:</>
   (ac-band :class "art-head-band" :marks :foot :side side
     (div :class "art-head"
       lede
       (div :class "art-side"
         (render-book-ad)
         contents)))))

(defun render-docs-pieces (sections side)
  (ah:</>
   (ac-band :class "pieces-band" :side side
     (div :class "piece-list"
       (loop for section in sections
             for number from 1
             collect (render-piece section number (length sections)))))))

;;; A library's page

(defun docs-cell (page &key (number (docs:page-number page)) meta current)
  (render-index-cell (two-digits number) (docs:page-title page)
                     (or meta (docs:page-serial page))
                     :class (when current "current")
                     :href (unless current (docs:page-path page))))

(defun render-hub (library)
  "LIBRARY's docs: an index for each kind."
  (loop for kind in (mapcar #'docs:kind-folder docs:*kinds*)
        for pages = (docs:pages-of-kind library kind)
        when pages
          collect (render-index
                   :class "docs-index"
                   :id kind
                   :name (docs:kind-name kind)
                   :body (ah:</> (p :class "series-summary" (docs:kind-summary kind)))
                   :cells (mapcar #'docs-cell pages))))

(defun library-spec (library)
  (remove nil
          (list (list "Version" (docs:library-version library))
                (when (docs:library-status library)
                  (list "Status" (docs:library-status library)))
                (when (docs:library-platforms library)
                  (list "Runs on" (docs:library-platforms library)))
                (when (docs:library-needs library)
                  (list "Needs" (docs:library-needs library)))
                (when (docs:library-license library)
                  (list "License" (docs:library-license library))))))

(defun docs-title (&rest parts)
  (format nil "~{~a~^ — ~}" (append parts (list "Almighty Lisp"))))

(defun toc-script ()
  (ah:</> (script :src (asset "js/magazine-toc.js") :defer t)))

(defun page-library (library)
  "LIBRARY's page: a project's overview, then the hub."
  (let* ((sections (docs:library-sections library))
         (project (docs:project-p library))
         (pages (page-count (length (docs:library-pages library))))
         (*docs-library* library)
         (*marked-bands* 0))
    (ah:render-to-string
     (ah:</>
      (ac-sheet-page
        :title (docs-title (if project
                               (docs:library-title library)
                               (format nil "~a documentation" (docs:library-title library))))
        :description (og:plain-text (docs:library-summary library))
        :path (docs:library-path library)
        :page-class "page-article page-docs" :sheet-id "top"
        :scripts (when sections (toc-script))
        (render-docs-head
         (apply #'render-docs-lede
                (docs:library-headline-lines library)
                (list (format nil "~:[Library~;Project~]: ~a" project (docs:library-title library))
                      (format nil "Version ~a" (docs:library-version library)))
                (docs:library-subtitle library)
                (library-spec library)
                (remove nil
                        (list (list "Source code" (docs:library-source library))
                              (when (docs:library-roadmap library)
                                (list "Roadmap" (docs:library-roadmap library))))))
         (render-docs-contents library)
         (list (joined (docs:library-code library) (docs:library-title library))
               (joined "Documentation" pages)))
        (when sections
          (render-docs-pieces sections
                              (list (joined "Almighty Lisp" "Projects")
                                    (joined (docs:library-title library)
                                            (docs:library-version library)))))
        (when sections
          (render-toc-strip sections (docs:library-title library)
                            (joined "Project" (docs:library-code library))))
        (render-article-end "Documentation" pages (render-hub library)
                            :action "All projects  >>>" :action-href (docs:projects-path)))))))

;;; A page of the docs

(defun docs-end-cells (page)
  "The page before, this one, the page after, then the same subject in the
other kinds."
  (let* ((previous (docs:neighbour page -1))
         (next (docs:neighbour page 1))
         (kind (lambda (page) (docs:kind-label (docs:page-kind page))))
         (entries (append
                   (when previous
                     (list (list previous (joined (funcall kind previous) "Previous"))))
                   (list (list page (joined (funcall kind page) "You are here")))
                   (when next
                     (list (list next (joined (funcall kind next) "Next"))))
                   (loop for related in (docs:related-pages page)
                         unless (member related (list previous page next))
                           collect (list related (joined (funcall kind related)
                                                         (docs:page-serial related)))))))
    (loop for (one meta) in entries
          for n from 1
          collect (docs-cell one :number n :meta meta :current (eq one page)))))

(defun render-docs-end (page)
  (let ((library (docs:page-library page))
        (next (docs:neighbour page 1)))
    (render-article-end
     (if next "Keep going..." "Complete")
     (docs:page-place page)
     (render-index
      :name (docs:library-title library)
      :body (ah:</>
             (<>
               (p :class "series-summary" (render-inlines (docs:library-summary library)))
               (p (a :class "previously-link" :href (docs:library-path library)
                    (format nil "All of ~a" (docs:library-title library))))))
      :cells (docs-end-cells page))
     :jp "series"
     :action (if next
                 (format nil "Next: ~a  >>>" (docs:page-serial next))
                 "Last page")
     :action-href (when next (docs:page-path next)))))

(defun page-doc (page)
  (let* ((library (docs:page-library page))
         (sections (docs:page-sections page))
         (kind (docs:kind-label (docs:page-kind page)))
         (*docs-library* library)
         (*marked-bands* 0))
    (ah:render-to-string
     (ah:</>
      (ac-sheet-page
        :title (docs-title (docs:page-title page)
                           (format nil "~a ~a" (docs:library-title library)
                                   (string-downcase (docs:kind-name (docs:page-kind page)))))
        :description (og:plain-text (docs:page-subtitle page))
        :path (docs:page-path page)
        :page-class "page-article page-docs" :sheet-id "top"
        :scripts (toc-script)
        (render-docs-head
         (render-docs-lede (docs:page-title-lines page)
                           (list (format nil "Library: ~a" (docs:library-title library))
                                 (docs:page-place page))
                           (docs:page-subtitle page)
                           (list (list "Kind" kind)
                                 (list "Serial" (docs:page-serial page))
                                 (list "Verified" (docs:page-verified page))
                                 (list "Dated" (date-text (docs:page-date page)))))
         (render-docs-contents library page)
         (list (joined (docs:page-serial page) (date-text (docs:page-date page)))
               (joined (docs:library-title library) (docs:page-place page))))
        (render-docs-pieces sections
                            (list (joined "Almighty Docs" "Four kinds of documentation")
                                  (joined "Common Lisp" "Emacs" "Sly" "REPL: connected")))
        (render-toc-strip sections (docs:page-title page) (docs:page-serial page))
        (render-docs-end page))))))

;;; /projects

(defun render-kind-counts (library)
  "A row for each kind LIBRARY has pages of, to that kind's place in its hub."
  (loop for kind in (mapcar #'docs:kind-folder docs:*kinds*)
        for count = (length (docs:pages-of-kind library kind))
        when (plusp count)
          collect (render-part-row (two-digits count) (docs:kind-name kind)
                                   :href (kind-anchor library kind))))

(defun render-project-card (library)
  (let ((href (docs:library-path library)))
    (ah:</>
     (article :class "series-card"
       (div :class "series-bar"
         (span (joined (docs:library-code library)
                       (format nil "Version ~a" (docs:library-version library)))))
       (div :class "series-body"
         (h3 :class "series-title" (a :href href (docs:library-title library)))
         (p :class "series-summary" (render-inlines (docs:library-summary library)))
         (render-spec (remove "Version" (library-spec library) :key #'first :test #'string=))
         (ol :class "series-parts" (render-kind-counts library))
         (render-hatch))))))

(defun page-projects (projects others)
  (let ((*marked-bands* 0))
    (ah:render-to-string
     (ah:</>
      (ac-sheet-page
        :title (docs-title "Projects and documentation")
        :description "Almighty Lisp's own Common Lisp libraries, what each is for, and their documentation: tutorials, how-to guides, reference and explanation."
        :path (docs:projects-path)
        :page-class "page-projects"
        (render-section-head "archive" "Projects" (project-count (length projects))
                             :action "Open source")
        (ac-band :class "archive-band" :marks t
                 :side (list (joined "Projects" (project-count (length projects)))
                             (joined "Common Lisp" "Documentation"))
          (div :class "end-block"
            (div :class "series-cards project-cards"
              (mapcar #'render-project-card projects)
              ;; What is left of the last row.
              (ah:</> (span :class "index-fill" :aria-hidden t)))
            (when others
              (render-index
               :class "docs-index"
               :id "also-documented"
               :name "Other docs"
               :body (ah:</>
                      (p :class "series-summary"
                        "Libraries by other authors that this site is built on, with documentation in the same four kinds."))
               :cells (loop for library in others
                            for n from 1
                            collect (render-index-cell
                                     (two-digits n) (docs:library-title library)
                                     (joined (docs:library-code library)
                                             (page-count (length (docs:library-pages library))))
                                     :href (docs:library-path library))))))))))))
