(defpackage #:magazine/controllers
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:model #:magazine/model)
                    (#:docs #:magazine/docs)
                    (#:intel #:magazine/intel)
                    (#:irc #:magazine/irc)
                    (#:pub #:magazine/publish)
                    (#:og #:magazine/og-image)
                    (#:hhc #:magazine/hypermedia/components))
  (:export #:index #:archive #:archive-lab #:projects #:project #:docs-index #:library #:doc #:search-results #:article
           #:intel #:intel-desk #:intel-fetch #:intel-publish #:intel-unpublish
           #:intel-dismiss #:intel-restore
           #:intel-follow #:intel-unfollow #:intel-seen #:intel-hide
           #:intel-stream #:intel-irc-start #:intel-irc-stop
           #:og-preview #:moved #:robots-txt))

(in-package #:magazine/controllers)

;;; Cache headers: the :page policy (src/settings.lisp) and the module's
;;; :cache option (routes.lisp) give each page its headers.

(defun publish-and-purge ()
  "Write the static pages again, then tell Cloudflare that the magazine's pages
have changed."
  (pub:publish-site)
  (s:purge-cdn :tags '("magazine")))

(defun ensure-published ()
  "Publish the static pages again when an org file has changed."
  (when (model:take-changes)
    (handler-case (pub:publish-site)
      (error (condition)
        (warn "Magazine publish failed: ~a" condition)))))

(defun index ()
  (ensure-published)
  ;; Where the image is to listen to IRC, it starts with the first visit.
  (irc:ensure-started)
  (s:http-response (hhc:page-home (model:magazine-articles) (model:magazine-series)
                                  (intel:published-updates) (length (intel:watch-list)))))

(defun query-param (name)
  "The request's query parameter NAME, or NIL when it is missing or empty."
  (when s:*request*
    (let ((value (cdr (assoc name (lack/request:request-query-parameters s:*request*)
                             :test #'string=))))
      (and (stringp value) (plusp (length value)) value))))

(defun archive ()
  "The archive: ?type and ?series keep only those articles, ?open opens a
month, or \"all\" of them."
  (ensure-published)
  (s:http-response (hhc:page-archive (model:magazine-articles) (model:magazine-series)
                                     :type (query-param "type")
                                     :in (query-param "series")
                                     :open (query-param "open"))))

(defun archive-lab ()
  "The archive's candidate designs (see hypermedia/archive-lab.lisp): ?design
picks one, ?data=live lists the magazine's own articles instead of the sample."
  (s:http-response (hhc:page-archive-lab (model:magazine-articles) (model:magazine-series)
                                         :design (query-param "design")
                                         :data (query-param "data"))))

;;; Projects and docs (see docs.lisp). They are a collection of their own,
;;; published apart from the magazine's pages, so a mistake in one's files
;;; can't stop the other's pages.

(defun ensure-docs-published ()
  "Publish the docs' static pages again when one of their org files has changed."
  (when (docs:take-changes)
    (handler-case (pub:publish-docs)
      (error (condition)
        (warn "Docs publish failed: ~a" condition)))))

(defun projects ()
  (ensure-docs-published)
  (s:http-response (hhc:page-projects (docs:projects) (docs:other-libraries))))

(defun project (slug)
  "A project's page. A library that isn't ours has its page under /docs."
  (ensure-docs-published)
  (let ((library (docs:find-library slug)))
    (if (and library (docs:project-p library))
        (s:http-response (hhc:page-library library))
        (not-found))))

(defun docs-index ()
  "/docs has no page of its own: /projects lists every library."
  (s:redirect-response (docs:projects-path) :code 301))

(defun library (name)
  "The page of a library that isn't ours. A project's is its page under /projects."
  (ensure-docs-published)
  (let ((library (docs:find-library name)))
    (cond ((null library) (not-found))
          ((docs:project-p library)
           (s:redirect-response (docs:library-path library) :code 301))
          (t (s:http-response (hhc:page-library library))))))

(defun doc (name kind slug)
  (ensure-docs-published)
  (let* ((library (docs:find-library name))
         (page (and library (docs:find-page library kind slug))))
    (if page
        (s:http-response (hhc:page-doc page))
        (not-found))))

(defun search-results ()
  "The search palette's results (see hypermedia/search.lisp), for the search
the address describes: ?q in ?field, with article ?sel chosen, match ?focus
of it in focus and, with ?wide, more of the text around it. Not for a cache
to keep."
  (flet ((number-param (name)
           (let ((value (query-param name)))
             (and value (parse-integer value :junk-allowed t)))))
    (s:http-response
     (hhc:render-search-results (model:magazine-articles) (model:magazine-series)
                                :query (query-param "q")
                                :field (query-param "field")
                                :selected (number-param "sel")
                                :focus (number-param "focus")
                                :wide (and (query-param "wide") t))
     :headers '(:cache-control "no-store" :x-robots-tag "noindex"))))

;;; Intel (see intel.lisp): the page everyone gets, and the desk, which is
;;; found only where INTEL:DESK-ENABLED-P is true.

(defun intel ()
  "The Intel page: ?kind keeps one kind of update, ?show=all lists them all."
  (s:http-response (hhc:page-intel (intel:published-updates) (length (intel:watch-list))
                                   :kind (query-param "kind")
                                   :show (query-param "show"))))

(defun body-param (name)
  "The posted form's field NAME, or NIL when it is missing."
  (when s:*request*
    (let ((value (cdr (assoc name (lack/request:request-body-parameters s:*request*)
                             :test #'string=))))
      (and (stringp value) value))))

;; The site's 404 page, for an unknown address and for every (S:ABORT-WITH 404).
(s:define-error-page 404 (condition)
  (hhc:page-not-found (model:magazine-articles) (model:magazine-series)))

(defun not-found ()
  (s:abort-with 404))

(defun desk-page (&optional (view (query-param "view")))
  (multiple-value-bind (inbox about) (intel:inbox)
    (s:http-response (hhc:page-intel-desk inbox about (intel:watch-list) :view view)
                     :headers '(:cache-control "no-store"))))

(defun intel-desk ()
  "The desk: ?view is the list to show, the queue when there is none."
  (if (intel:desk-enabled-p)
      (desk-page)
      (not-found)))

(defun desk-action (action &key publishes)
  "Do ACTION, a function of the posted update's id, and send the desk back to
the list it was posted from. With PUBLISHES, the static pages are written
again: what the site shows has changed."
  (cond ((not (intel:desk-enabled-p)) (not-found))
        (t (let ((id (body-param "update")))
             (when id
               (funcall action id)
               (when publishes
                 (handler-case (publish-and-purge)
                   (error (condition)
                     (warn "Magazine publish failed: ~a" condition))))))
           (s:redirect-response (format nil "~a~@[?view=~a~]" (s:url "magazine:intel-desk")
                                        (body-param "view"))
                                :code 303))))

(defun intel-fetch ()
  "Fetch the watch list's releases and the new repositories into the queue.
The static pages are written again: a fetch changes what the site shows of
the followed projects' commits."
  (cond ((not (intel:desk-enabled-p)) (not-found))
        (t (handler-case (progn (intel:fetch-updates)
                                (publish-and-purge))
             (error (condition)
               (warn "Intel fetch failed: ~a" condition)))
           (s:redirect-response (s:url "magazine:intel-desk") :code 303))))

(defun intel-publish ()
  (desk-action (lambda (id) (intel:publish-update id (body-param "line"))) :publishes t))

(defun intel-unpublish ()
  (desk-action #'intel:unpublish-update :publishes t))

(defun intel-dismiss ()
  (desk-action #'intel:dismiss-update))

(defun intel-restore ()
  (desk-action #'intel:restore-update))

(defun intel-follow ()
  (desk-action #'intel:follow))

(defun intel-unfollow ()
  (desk-action #'intel:unfollow))

(defun intel-seen ()
  (desk-action #'intel:mark-seen))

(defun intel-hide ()
  (desk-action #'intel:hide-active))

;;; Live (see irc.lisp): the channel's newest lines, for the lists that show
;;; them to ask for again. Found while the listener runs, and on the desk.

(defun intel-stream ()
  "The newest ?n lines the listener has heard, as list items."
  (if (or (irc:running-p) (intel:desk-enabled-p))
      (let ((count (or (ignore-errors (parse-integer (or (query-param "n") ""))) 8)))
        (s:http-response (hhc:irc-lines-html (max 1 (min 300 count)))
                         :headers '(:cache-control "no-store")))
      (not-found)))

(defun irc-action (action)
  (cond ((not (intel:desk-enabled-p)) (not-found))
        (t (funcall action)
           (s:redirect-response (format nil "~a?view=live" (s:url "magazine:intel-desk"))
                                :code 303))))

(defun intel-irc-start ()
  (irc-action #'irc:start))

(defun intel-irc-stop ()
  (irc-action #'irc:stop))

(defun og-preview ()
  "Each article's social preview image, as the sites that show it will
(see hypermedia/og-preview.lisp); ?slug shows one article's. Found only
where :magazine/og-preview-enabled is true: in development."
  (cond ((not (shiso:setting :magazine/og-preview-enabled)) (not-found))
        (t (ensure-published)
           (let ((images (og:ensure-images (model:magazine-articles) (model:magazine-series))))
             (s:http-response (hhc:page-og-preview images (og:renderer-problem)
                                                   :slug (query-param "slug"))
                              :headers '(:cache-control "no-store"))))))

(defun article (slug)
  (ensure-published)
  (let* ((articles (model:magazine-articles))
         (series (model:magazine-series))
         (found (model:find-article slug articles)))
    (if found
        (s:http-response (hhc:page-article found articles series))
        (not-found))))

(defun moved (&rest splat)
  "Send an address under /magazine, where the magazine used to be, to where
its page is now: an article's to /article/:slug, any other to the same path at
the root. The path asked for is what follows the mount; its leading slashes
are cut to one, so that //host can't send a reader to another site."
  (declare (ignore splat))
  (let* ((path (string-left-trim "/" (lack/request:request-path-info s:*request*)))
         (query (lack/request:request-query-string s:*request*))
         (article (model:find-article path (model:magazine-articles))))
    (s:redirect-response (format nil "~a~@[?~a~]"
                                 (if article
                                     (s:url "magazine:article" :slug path)
                                     (concatenate 'string "/" path))
                                 (and query (plusp (length query)) query))
                         :code 301)))

;;; For search engines: where they may go. The sitemap it names is Shiso's
;;; (shiso-sitemaps, mounted in src/main.lisp; its sections are in
;;; sitemaps.lisp here and in the book module).

(defparameter *robots-disallowed*
  '("/engineering" "/login" "/intel/desk" "/projects" "/docs" "/og-preview"
    "/css-variable-test" "/change-color" "/article$" "/article/create" "/author")
  "Paths no search engine needs: the admin, the desks, and pages left from
the site's scaffolding. Pages that are only kept out of results, like the
labs and search, say so with noindex instead, so engines can still read it.")

(defun robots-txt ()
  ;; Plain text, and cached as a magazine page is, by the module's policy:
  ;; S:HTTP-RESPONSE would send it as HTML.
  (list 200 '(:content-type "text/plain; charset=utf-8")
        (list (format nil "User-agent: *~%Allow: /~%~{Disallow: ~a~%~}~%Sitemap: ~a~%"
                      *robots-disallowed* (hhc:site-url "/sitemap.xml")))))
