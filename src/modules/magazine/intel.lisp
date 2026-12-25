(defpackage #:magazine/intel
  (:use #:cl)
  (:local-nicknames (#:jzon #:com.inuoe.jzon)
                    (#:bt #:bordeaux-threads))
  (:export
   ;; What the site shows
   #:published-updates #:update-date #:watch-list #:watch-count #:blog-list
   #:published-commits
   ;; The desk
   #:*line-limit*
   #:inbox #:last-fetch #:fetch-updates #:fetch-in-background #:fetching-p
   #:publish-update #:unpublish-update #:dismiss-update #:restore-update
   ;; Sources
   #:add-project #:add-blog #:remove-project #:remove-blog
   ;; Following
   #:followed-projects #:update-key #:follow #:unfollow #:mark-seen
   ;; Active elsewhere
   #:active-projects #:hide-active
   ;; From the files Intel used to be kept in
   #:import-intel))

(in-package #:magazine/intel)

;;;; Intel: short updates about activity in Common Lisp projects.
;;;
;;; Everything is in the site's database (see "The tables"):
;;;
;;;   intel_source   the projects and the blogs to watch
;;;   intel_update   everything fetched, with what was done about it: new,
;;;                  published or dismissed. The site shows the published.
;;;   intel_commit   the followed projects' newest commits
;;;   intel_active   repositories pushed to lately that may be worth watching
;;;   intel_fetch    a row for each fetch: when, how many it added, and what
;;;                  went wrong
;;;
;;; Staff change them on the desk, at /intel/desk. `almightylisp intel-fetch`
;;; fetches from the command line, and a systemd timer runs it on the server.
;;;
;;; Projects can be followed: the desk puts a followed project's updates
;;; first, and a fetch also asks for its newest commits, so the desk can say
;;; which are new since they were last looked at. Commits are not updates:
;;; nobody writes a line for them. What the site shows of them is a count for
;;; the week and the newest one's first line.
;;;
;;; A fetch also asks GitHub which Common Lisp repositories have been pushed
;;; to lately, so that an established project nobody listed is still noticed.
;;; The desk offers those the watch list doesn't have: each can be followed,
;;; or hidden for good.
;;;
;;; Three kinds of update are fetched: a release or tag of a watched project,
;;; from its host's feed; a new Common Lisp repository, from GitHub's search;
;;; and a post on a watched blog, from its feed. Nothing is published by
;;; fetching. The desk (hypermedia/intel.lisp) lists what came in, and a
;;; person writes a line for each update worth passing on.
;;;
;;; An update is a plist:
;;;
;;;   :id       "github.com/sbcl/sbcl@sbcl-2.6.9"; names it across fetches
;;;   :kind     :release, :new or :post
;;;   :project  the name it is shown under: a project's, or a post's author's
;;;   :host     "github.com"
;;;   :url      the release's, the repository's or the post's page
;;;   :version  "2.6.9"; NIL for a new repository or a post
;;;   :date     "2026-09-26", when it was released, created or posted
;;;   :line     the one line the site prints
;;;
;;; and in the inbox also :status (:new, :published or :dismissed), :source
;;; (the release notes, the repository's description or the start of the
;;; post, as text), and for a new repository :stars.

(defparameter *line-limit* 160
  "The longest line an update is published with.")

(defparameter *release-days* 45
  "A release older than this many days is not brought into the inbox.")

(defparameter *releases-per-project* 3
  "The most releases of one project a fetch brings in.")

(defparameter *new-repository-days* 14
  "How far back a fetch looks for new repositories.")

(defparameter *new-repositories* 40
  "The most new repositories a fetch asks for, most starred first.")

(defparameter *post-days* 30
  "A post older than this many days is not brought into the inbox.")

(defparameter *posts-per-blog* 10
  "The most posts of one blog a fetch brings in.")

(defparameter *active-days* 7
  "How far back a fetch looks for repositories that have been pushed to.")

(defparameter *active-stars* 20
  "The fewest stars a repository has to be noticed for being pushed to.")

(defparameter *active-repositories* 100
  "The most such repositories a fetch asks for, the last pushed to first: as
many as GitHub gives in one answer.")

(defparameter *commits-kept* 20
  "The newest commits kept for each followed project.")

(shiso:define-setting :magazine/github-token shiso:string-setting
  "Sent with a fetch's GitHub searches, for a higher rate limit."
  :environment "GITHUB_TOKEN"
  :secret t)

;;; The tables. SHISO:START makes them. They hold dates as YYYY-MM-DD, which
;;; sorts as text, and an update's kind and status as lowercase names.

(shiso:define-model intel-source
    ((kind :field-type :text)           ; "project" or "blog"
     ;; What tells one from another: a project's github.com/sbcl/sbcl, a
     ;; blog's feed.
     (source-key :field-type :text)
     (url :field-type :text)
     (name :field-type (or :text :null))
     (followed :field-type :integer :default 0)
     ;; The hash of the last commit looked at; NULL until a fetch has asked.
     (seen :field-type (or :text :null)))
  (:table-name "intel_source")
  (:record-timestamps nil)
  (:unique-keys (kind source-key)))

(shiso:define-model intel-update
    ((update-id :field-type :text)
     (kind :field-type :text)
     (project :field-type :text)
     (host :field-type :text)
     (url :field-type :text)
     (version :field-type (or :text :null))
     (update-date :field-type :text)
     (line :field-type :text)
     (status :field-type :text)
     (source :field-type (or :text :null))
     (stars :field-type (or :integer :null))
     ;; A universal time: of one day's updates, the last published is first.
     (published-at :field-type (or :integer :null)))
  (:table-name "intel_update")
  (:record-timestamps nil)
  (:unique-keys update-id)
  (:keys (status update-date)))

(shiso:define-model intel-commit
    ((source-key :field-type :text)
     (place :field-type :integer)       ; 0 is the newest
     (commit-id :field-type :text)
     (title :field-type :text)
     (commit-date :field-type :text)
     (author :field-type :text)
     (url :field-type :text))
  (:table-name "intel_commit")
  (:record-timestamps nil)
  (:unique-keys (source-key place)))

(shiso:define-model intel-active
    ((source-key :field-type :text)
     (name :field-type :text)
     (host :field-type :text)
     (url :field-type :text)
     (description :field-type :text)
     (pushed :field-type :text)
     (stars :field-type :integer)
     (hidden :field-type :integer :default 0))
  (:table-name "intel_active")
  (:record-timestamps nil)
  (:unique-keys source-key))

(shiso:define-model intel-fetch
    ((fetched :field-type :integer)     ; a universal time
     (added :field-type :integer)
     (problems :field-type :text))      ; one a line
  (:table-name "intel_fetch")
  (:record-timestamps nil))

(defun rows (sql &rest binds)
  "The rows SQL selects, each a plist: update_id is :UPDATE-ID."
  (mito:retrieve-by-sql sql :binds binds))

(defun change (sql &rest binds)
  "Run SQL, which changes one table. Returns how many rows it changed."
  (dbi:do-sql mito:*connection* sql binds))

;; SQLite can't make a transaction that began by reading into one that writes
;; when another process has written in between, and doesn't wait: it fails. So
;; the first statement in each of these is a write, which does wait.
(defmacro in-transaction (&body body)
  `(dbi:with-transaction mito:*connection* ,@body))

(defun iso-date (universal-time)
  (multiple-value-bind (second minute hour day month year) (decode-universal-time universal-time 0)
    (declare (ignore second minute hour))
    (format nil "~4,'0d-~2,'0d-~2,'0d" year month day)))

(defun days-ago (days)
  (iso-date (- (get-universal-time) (* days 86400))))

(defun update-date (update)
  "UPDATE's date, as almighty-press formats one."
  (press:parse-date (getf update :date)))

;;; The sources: the projects and the blogs watched

(defun feed-url (host url)
  "Where HOST lists the releases or tags of the repository at URL. A URL on a
host that isn't known is taken to be a feed already."
  (cond ((string= host "github.com") (format nil "~a/releases.atom" url))
        ((search "gitlab" host) (format nil "~a/-/tags?format=atom" url))
        ((or (string= host "codeberg.org") (search "gitea" host) (search "forgejo" host))
         (format nil "~a/tags.atom" url))
        (t url)))

(defun project-key (url)
  "What names the project at URL, github.com/sbcl/sbcl, or NIL when URL
isn't a repository's address."
  (ppcre:register-groups-bind (host path) ("^https?://([^/\\s]+)/(\\S+)$" url)
    (format nil "~a/~a" host path)))

(defun make-project (url &key name followed)
  "The project at URL as a plist. With no NAME, it has its repository's."
  (let ((key (project-key url)))
    (list :url url
          :host (subseq key 0 (position #\/ key))
          :key key
          :name (or name (subseq key (1+ (position #\/ key :from-end t))))
          :feed (feed-url (subseq key 0 (position #\/ key)) url)
          :followed followed)))

(defun watch-list ()
  "The watched projects, in the order they were added."
  (loop for row in (rows "SELECT url, name, followed FROM intel_source WHERE kind = 'project' ORDER BY id")
        collect (make-project (getf row :url) :name (getf row :name)
                                              :followed (eql 1 (getf row :followed)))))

(defun watch-count ()
  "How many projects are watched."
  (getf (first (rows "SELECT count(*) AS n FROM intel_source WHERE kind = 'project'")) :n))

(defun blog-list ()
  "The watched blogs, in the order they were added. A blog with no name
gathers other people's posts (see ENTRY-POST)."
  (loop for row in (rows "SELECT url, name FROM intel_source WHERE kind = 'blog' ORDER BY id")
        for url = (getf row :url)
        collect (list :feed url
                      :host (ppcre:register-groups-bind (host) ("^https?://([^/]+)" url) host)
                      :name (getf row :name))))

(defun trimmed (text)
  (string-trim '(#\Space #\Tab #\Newline #\Return) (or text "")))

(defun add-source (kind key url name followed)
  "Watch a source that isn't watched yet. Returns :ADDED or :KNOWN."
  (if (plusp (change "INSERT INTO intel_source (kind, source_key, url, name, followed)
SELECT ?, ?, ?, ?, ? WHERE NOT EXISTS
 (SELECT 1 FROM intel_source WHERE kind = ? AND lower(source_key) = lower(?))"
                     kind key url (when (plusp (length name)) name) (if followed 1 0)
                     kind key))
      :added
      :known))

(defun add-project (url &key name followed)
  "Watch the project at URL, shown under NAME or its repository's own name.
Returns :ADDED, :KNOWN when it is watched already, or :INVALID when URL isn't
a repository's address."
  (let* ((url (ppcre:regex-replace "(\\.git)?/*$" (trimmed url) ""))
         (key (project-key url)))
    (if key
        (add-source "project" key url (trimmed name) followed)
        :invalid)))

(defun add-blog (url &key name)
  "Watch the blog whose Atom or RSS feed is at URL. Returns what ADD-PROJECT
does."
  (let ((url (trimmed url)))
    (if (ppcre:scan "^https?://[^/\\s]+(/\\S*)?$" url)
        (add-source "blog" url url (trimmed name) nil)
        :invalid)))

(defun remove-project (key)
  "Stop watching the project KEY names. Its updates stay."
  (in-transaction
    (change "DELETE FROM intel_commit WHERE lower(source_key) = lower(?)" key)
    (change "DELETE FROM intel_source WHERE kind = 'project' AND lower(source_key) = lower(?)" key)))

(defun remove-blog (feed)
  "Stop watching the blog whose feed is FEED. Its posts stay."
  (change "DELETE FROM intel_source WHERE kind = 'blog' AND source_key = ?" feed))

;;; The updates

(defun name-keyword (name)
  (intern (string-upcase name) :keyword))

(defun row-update (row)
  "ROW of intel_update as what the site prints of it."
  (list :id (getf row :update-id)
        :kind (name-keyword (getf row :kind))
        :project (getf row :project)
        :host (getf row :host)
        :url (getf row :url)
        :version (getf row :version)
        :date (getf row :update-date)
        :line (getf row :line)))

(defun published-updates ()
  "The published updates, newest first."
  (mapcar #'row-update
          (rows "SELECT update_id, kind, project, host, url, version, update_date, line
FROM intel_update WHERE status = 'published'
ORDER BY update_date DESC, published_at DESC, id DESC")))

(defun inbox ()
  "Every update, newest first, with its :status, :source and :stars."
  (loop for row in (rows "SELECT * FROM intel_update ORDER BY update_date DESC, id DESC")
        collect (append (row-update row)
                        (list :status (name-keyword (getf row :status))
                              :source (getf row :source)
                              :stars (getf row :stars)))))

(defun last-fetch ()
  "The last fetch, a plist: :fetched, a universal time, :added, and :errors,
a list of text. NIL before the first."
  (let ((row (first (rows "SELECT fetched, added, problems FROM intel_fetch ORDER BY id DESC LIMIT 1"))))
    (when row
      (list :fetched (getf row :fetched)
            :added (getf row :added)
            :errors (remove "" (uiop:split-string (getf row :problems) :separator '(#\Newline))
                            :test #'string=)))))

(defun add-update (update &key published-at)
  "Keep UPDATE unless one of the same :id is kept already. Returns true when
it is added."
  (plusp (change "INSERT OR IGNORE INTO intel_update
(update_id, kind, project, host, url, version, update_date, line, status, source, stars, published_at)
VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
                 (getf update :id)
                 (string-downcase (getf update :kind))
                 (getf update :project) (getf update :host) (getf update :url)
                 (getf update :version)
                 (getf update :date)
                 (or (getf update :line) "")
                 (string-downcase (getf update :status))
                 (getf update :source) (getf update :stars)
                 published-at)))

;;; Fetching. curl does it: one run for every feed, another for GitHub's search.

(defun curl (jobs &key headers)
  "Download each of JOBS, a list of (url . file), several at a time."
  (uiop:run-program
   (append (list "curl" "-sL" "--max-time" "25" "--parallel" "--parallel-max" "8"
                 "-A" "almightylisp-intel/1.0")
           (loop for header in headers append (list "-H" header))
           (loop for (url . file) in jobs
                 append (list "-o" (uiop:native-namestring file) url)))
   :ignore-error-status t))

(defun file-text (file)
  (if (probe-file file)
      (or (ignore-errors (uiop:read-file-string file :external-format :utf-8)) "")
      ""))

;;; Feeds are Atom or RSS, and are read with regular expressions: a title, a
;;; link, a date and some text from each entry is all that is wanted.

(defun unescape (text)
  "TEXT with its character references read."
  (flet ((named (text name character)
           (ppcre:regex-replace-all (format nil "&~a;" name) text (string character))))
    (let* ((text (ppcre:regex-replace-all
                  "&#(x?)([0-9a-fA-F]+);" text
                  (lambda (match hex digits)
                    (declare (ignore match))
                    (let ((code (ignore-errors
                                 (parse-integer digits :radix (if (string= hex "") 10 16)))))
                      (if (and code (< 0 code char-code-limit))
                          (string (code-char code))
                          "")))
                  :simple-calls t))
           (text (named text "lt" #\<))
           (text (named text "gt" #\>))
           (text (named text "quot" #\"))
           (text (named text "apos" #\'))
           (text (named text "nbsp" #\Space)))
      (named text "amp" #\&))))

(defun shortened (text limit)
  (if (> (length text) limit)
      (format nil "~a…" (string-right-trim " " (subseq text 0 (1- limit))))
      text))

(defun plain-text (html &optional (limit 700))
  "HTML as text, a line to a paragraph or list item, at most LIMIT characters."
  (let* ((text (ppcre:regex-replace-all "(?i)<li[^>]*>" html (format nil "~%- ")))
         (text (ppcre:regex-replace-all "(?i)<(br|/p|/h\\d|/li|/tr|/div|/ul|/ol)[^>]*>" text
                                        (string #\Newline)))
         (text (ppcre:regex-replace-all "<[^>]+>" text ""))
         (text (unescape text))
         (text (ppcre:regex-replace-all "[ \\t\\r]+" text " "))
         (text (ppcre:regex-replace-all " ?\\n[ \\n]*" text (string #\Newline))))
    (shortened (string-trim '(#\Space #\Newline) text) limit)))

(defun element-text (name xml)
  "What the first NAME element of XML holds, unescaped once."
  (ppcre:register-groups-bind (text)
      ((format nil "(?s)<~a(?:\\s[^>]*)?>(.*?)</~a>" name name) xml)
    (unescape (ppcre:regex-replace-all "<!\\[CDATA\\[|\\]\\]>" text ""))))

(defun feed-entries (xml)
  (or (ppcre:all-matches-as-strings "(?s)<entry[\\s>].*?</entry>" xml)
      (ppcre:all-matches-as-strings "(?s)<item[\\s>].*?</item>" xml)))

(defun entry-link (entry)
  (or (ppcre:register-groups-bind (href) ("<link[^>]*href=\"([^\"]+)\"" entry)
        (unescape href))
      (element-text "link" entry)))

(defparameter *months*
  '("jan" "feb" "mar" "apr" "may" "jun" "jul" "aug" "sep" "oct" "nov" "dec"))

(defun entry-date (entry)
  "The entry's date as YYYY-MM-DD: an Atom date, or an RSS one."
  (let ((text (or (element-text "updated" entry) (element-text "published" entry)
                  (element-text "pubDate" entry) "")))
    (or (ppcre:scan-to-strings "^\\d{4}-\\d{2}-\\d{2}" (string-trim " " text))
        (ppcre:register-groups-bind (day month year) ("(\\d{1,2}) (\\w{3}) (\\d{4})" text)
          (let ((number (position month *months* :test #'string-equal)))
            (when number
              (format nil "~a-~2,'0d-~2,'0d" year (1+ number) (parse-integer day))))))))

(defun tag-version (tag)
  "The version in TAG: sbcl-2.6.9 and v2.6.9 are both 2.6.9. A tag with no
number in it is its own version."
  (or (ppcre:register-groups-bind (version) ("(?:^|[-_/])v?(\\d[\\w.+-]*)$" tag)
        version)
      tag))

(defun entry-update (entry project)
  "The release ENTRY describes, of PROJECT, a watch-list plist."
  (let* ((link (entry-link entry))
         (date (entry-date entry))
         (tag (when link
                (quri:url-decode (subseq link (1+ (or (position #\/ link :from-end t) -1)))))))
    (when (and link date (plusp (length tag)))
      (let ((notes (plain-text (or (element-text "content" entry)
                                   (element-text "summary" entry)
                                   (element-text "description" entry)
                                   "")))
            (title (plain-text (or (element-text "title" entry) "") 120)))
        (list :id (format nil "~a@~a" (getf project :key) tag)
              :kind :release
              :project (getf project :name)
              :host (getf project :host)
              :url link
              :version (tag-version tag)
              :date date
              :line ""
              :status :new
              :source (if (plusp (length notes)) notes title))))))

(defun entry-post (entry blog)
  "The post ENTRY describes, on BLOG, a blog-list plist. It is shown under
the blog's name. A blog without one gathers other people's posts, each
titled Author: Title, and the post is shown under its author."
  (let* ((link (entry-link entry))
         (link (when link (ppcre:regex-replace "[?&]utm_.*$" link "")))
         (date (entry-date entry))
         (title (plain-text (or (element-text "title" entry) "") 200))
         (colon (search ": " title))
         (host (when link
                 (ppcre:register-groups-bind (host) ("^https?://([^/]+)" link) host))))
    (when (and link date host)
      (multiple-value-bind (author title)
          (cond ((getf blog :name) (values (getf blog :name) title))
                (colon (values (subseq title 0 colon) (subseq title (+ colon 2))))
                (t (values (if (plusp (length title)) title host) "")))
        (list :id (format nil "post:~a" link)
              :kind :post
              :project author
              :host host
              :url link
              :version nil
              :date date
              :line (shortened title *line-limit*)
              :status :new
              :source (format nil "~@[~a~%~]~a" (when (plusp (length title)) title)
                              (plain-text (or (element-text "content:encoded" entry)
                                              (element-text "content" entry)
                                              (element-text "summary" entry)
                                              (element-text "description" entry)
                                              ""))))))))

(defun recent (updates days most)
  "Those of UPDATES, newest first, dated in the last DAYS, at most MOST."
  (let* ((since (days-ago days))
         (updates (remove-if (lambda (update)
                               (or (null update) (string< (getf update :date) since)))
                             updates)))
    (subseq updates 0 (min most (length updates)))))

(defun blog-posts (blog xml)
  "BLOG's recent posts in XML, its feed. The second value is true when XML is
a feed at all."
  (let ((feed (or (search "<feed" xml) (search "<rss" xml) (search "<rdf:RDF" xml))))
    (values (when feed
              (recent (mapcar (lambda (entry) (entry-post entry blog)) (feed-entries xml))
                      *post-days* *posts-per-blog*))
            (and feed t))))

(defun project-releases (project xml)
  "PROJECT's recent releases in XML, its feed. The second value is true when
XML is a feed at all."
  (let ((since (days-ago *release-days*))
        (feed (or (search "<feed" xml) (search "<rss" xml))))
    (values (when feed
              (let ((updates (remove-if (lambda (update)
                                          (or (null update) (string< (getf update :date) since)))
                                        (mapcar (lambda (entry) (entry-update entry project))
                                                (feed-entries xml)))))
                (subseq updates 0 (min *releases-per-project* (length updates)))))
            (and feed t))))

;;; New repositories, from GitHub's search. GITHUB_TOKEN, when it is set,
;;; raises the number of searches GitHub allows; none is needed.

(defun new-repositories-url ()
  (format nil "https://api.github.com/search/repositories?q=~a&sort=stars&order=desc&per_page=~d"
          (quri:url-encode (format nil "language:\"Common Lisp\" created:>=~a fork:false"
                                   (days-ago *new-repository-days*)))
          *new-repositories*))

(defun repository-update (repository)
  (flet ((field (name)
           (let ((value (gethash name repository)))
             (unless (eq value 'null) value))))
    (let ((description (plain-text (or (field "description") "") 400)))
      (list :id (format nil "github.com/~a" (field "full_name"))
            :kind :new
            :project (field "name")
            :host "github.com"
            :url (field "html_url")
            :version nil
            :date (subseq (field "created_at") 0 10)
            :line (shortened description *line-limit*)
            :status :new
            :source (format nil "~a~%~a" (field "full_name") description)
            :stars (field "stargazers_count")))))

(defun new-repositories (json)
  "The repositories in JSON, GitHub's answer. The second value is true when
JSON is such an answer."
  (let* ((answer (ignore-errors (jzon:parse json)))
         (items (and (hash-table-p answer) (gethash "items" answer))))
    (values (when (vectorp items)
              (remove nil (map 'list (lambda (repository)
                                       (ignore-errors (repository-update repository)))
                               items)))
            (vectorp items))))

(defun download-everything (sources directory)
  "Fetch the feed of each of SOURCES, plists with a :feed, and GitHub's two
searches into DIRECTORY. Returns the files: a list in SOURCES' order, the
search for new repositories', and the search for active ones'."
  (let ((feeds (loop for index from 0 below (length sources)
                     collect (merge-pathnames (format nil "feed-~d.xml" index) directory)))
        (search (merge-pathnames "new.json" directory))
        (active (merge-pathnames "active.json" directory))
        (token (shiso:setting :magazine/github-token)))
    (when sources
      (curl (loop for source in sources
                  for file in feeds
                  collect (cons (getf source :feed) file))))
    (curl (list (cons (new-repositories-url) search)
                (cons (active-repositories-url) active))
          :headers (list* "Accept: application/vnd.github+json"
                          (when (plusp (length token))
                            (list (format nil "Authorization: Bearer ~a" token)))))
    (values feeds search active)))

(defun fetch-everything ()
  "Ask every source, and GitHub's two searches. Returns the updates found,
the followed projects' commits, a list of (key . commits), the active
repositories, and what went wrong, a list of text. The database is only read,
and before the first download, so nothing waits for a fetch."
  (let* ((projects (watch-list))
         (blogs (blog-list))
         (followed (commit-sources projects))
         (sources (append projects blogs followed))
         (directory (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "intel-~d-~36r/" (get-universal-time)
                                              (random (expt 36 6) (make-random-state t)))
                                      (uiop:temporary-directory))))
         (found nil) (commits nil) (active nil) (errors nil))
    (ensure-directories-exist directory)
    (unwind-protect
         (multiple-value-bind (feeds search active-file) (download-everything sources directory)
           (loop for source in sources
                 for file in feeds
                 do (multiple-value-bind (found-here feed)
                        (cond ((member source blogs) (blog-posts source (file-text file)))
                              ((member source followed) (project-commits (file-text file)))
                              (t (project-releases source (file-text file))))
                      (cond ((not feed)
                             (push (format nil "~a: no feed at ~a"
                                           (or (getf source :name) (getf source :host))
                                           (getf source :feed))
                                   errors))
                            ((member source followed)
                             (push (cons (getf source :key) found-here) commits))
                            (t (setf found (append found found-here))))))
           (multiple-value-bind (updates answered) (new-repositories (file-text search))
             (if answered
                 (setf found (append found updates))
                 (push "GitHub's search for new repositories gave no answer." errors)))
           (multiple-value-bind (repositories answered) (active-repositories (file-text active-file))
             (if answered
                 (setf active repositories)
                 (push "GitHub's search for active repositories gave no answer." errors))))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))
    (values found commits active (nreverse errors))))

(defun record-fetch (added errors)
  (change "INSERT INTO intel_fetch (fetched, added, problems) VALUES (?, ?, ?)"
          (get-universal-time) added (format nil "~{~a~^~%~}" errors)))

(defun fetch-updates ()
  "Fetch the watched projects' releases, the blogs' posts and the new
repositories, and add those not seen before to the queue; and the followed
projects' newest commits. Returns how many updates were added and a list of
what went wrong, as text. Two fetches at once add nothing twice."
  (multiple-value-bind (found commits active errors) (fetch-everything)
    (in-transaction
      (let ((added (count-if #'add-update found)))
        (loop for (key . newest) in commits
              do (record-commits key newest))
        (when active
          (record-active active))
        (record-fetch added errors)
        (values added errors)))))

;;; The desk's Fetch now. A fetch takes as long as the slowest host, and the
;;; server answers every visitor from one thread, so it has a thread of its
;;; own; and a connection of its own, as a transaction on the server's would
;;; take in what other requests write meanwhile.

(defvar *fetch-lock* (bt:make-lock "intel fetch"))
(defvar *fetch-thread* nil)

(defun fetching-p ()
  "True while a fetch started by FETCH-IN-BACKGROUND runs."
  (and *fetch-thread* (bt:thread-alive-p *fetch-thread*)))

(defun call-with-own-connection (function)
  (let ((mito:*connection* (dbi:connect :sqlite3
                                        :database-name (shiso:setting :database/name))))
    (unwind-protect
         (progn
           (dolist (pragma (shiso:setting :database/sqlite-pragmas))
             (mito:execute-sql (format nil "PRAGMA ~a" pragma)))
           (funcall function))
      (dbi:disconnect mito:*connection*))))

(defun fetch-in-background (function)
  "Call FUNCTION, which fetches, in a thread with a connection of its own,
unless one is running. An error is kept as what went wrong with the fetch.
Returns true when it was started."
  (bt:with-lock-held (*fetch-lock*)
    (unless (fetching-p)
      (setf *fetch-thread*
            (bt:make-thread
             (lambda ()
               (handler-case
                   (call-with-own-connection
                    (lambda ()
                      (handler-case (funcall function)
                        (error (condition)
                          (record-fetch 0 (list (remove #\Newline
                                                        (format nil "The fetch failed: ~a" condition))))))))
                 (error (condition)
                   (warn "Intel fetch failed: ~a" condition))))
             :name "intel fetch"))
      t)))

;;; Following. A followed project's commits come from its host's feed of
;;; them; GitHub is the one host whose feed of commits is known here.

(defun commit-feed-url (project)
  (when (string= (getf project :host) "github.com")
    (format nil "~a/commits.atom" (getf project :url))))

(defun commit-sources (projects)
  "The followed of PROJECTS that have a feed of commits, each with that feed
as its :feed."
  (loop for project in projects
        for feed = (and (getf project :followed) (commit-feed-url project))
        when feed
          ;; The first :feed of a plist is the one that is read.
          collect (list* :feed feed project)))

(defun entry-commit (entry)
  "The commit ENTRY describes: its hash as :id, the first line of its
message, its date, its author and its page."
  (let ((link (entry-link entry))
        (date (entry-date entry)))
    (when (and link date)
      (list :id (subseq link (1+ (or (position #\/ link :from-end t) -1)))
            :title (plain-text (or (element-text "title" entry) "") 140)
            :date date
            :author (plain-text (or (element-text "name" entry) "") 60)
            :url link))))

(defun project-commits (xml)
  "The newest commits in XML, a project's feed of them, newest first. The
second value is true when XML is a feed at all."
  (let ((feed (search "<feed" xml)))
    (values (when feed
              (let ((commits (remove nil (mapcar #'entry-commit (feed-entries xml)))))
                (subseq commits 0 (min *commits-kept* (length commits)))))
            (and feed t))))

(defun record-commits (key commits)
  "Keep COMMITS, a fetch's, newest first, as those of the project KEY names.
A project fetched for the first time has nothing new: its newest commit is
taken as seen. One that has stopped being watched meanwhile is left out."
  (when (and commits
             (plusp (change "UPDATE intel_source SET seen = coalesce(seen, ?)
WHERE kind = 'project' AND source_key = ?"
                            (getf (first commits) :id) key)))
    (change "DELETE FROM intel_commit WHERE source_key = ?" key)
    (loop for commit in commits
          for place from 0
          do (change "INSERT INTO intel_commit
(source_key, place, commit_id, title, commit_date, author, url) VALUES (?, ?, ?, ?, ?, ?, ?)"
                     key place (getf commit :id) (getf commit :title) (getf commit :date)
                     (getf commit :author) (getf commit :url)))))

(defun published-commits ()
  "What the site shows of the followed projects' commits: a plist for each
project the last week brought any, the newest first. Its :count is how many
of the commits kept are the week's, and :more is true when that is as many as
are kept, so that there may be more; :date and :line are the newest one's."
  (loop for row in (rows "SELECT s.url, s.name, count(*) AS n, c.title, c.commit_date, min(c.place) AS newest
FROM intel_source s JOIN intel_commit c ON c.source_key = s.source_key
WHERE s.kind = 'project' AND s.followed = 1 AND c.commit_date >= ?
GROUP BY s.id ORDER BY c.commit_date DESC, s.id"
                         (days-ago 7))
        ;; With min(), SQLite takes the other columns from the row it is in.
        for project = (make-project (getf row :url) :name (getf row :name))
        collect (list :key (getf project :key)
                      :project (getf project :name)
                      :host (getf project :host)
                      :url (format nil "~a/commits" (getf project :url))
                      :count (getf row :n)
                      :more (>= (getf row :n) *commits-kept*)
                      :date (getf row :commit-date)
                      :line (getf row :title))))

(defun followed-projects ()
  "The followed projects of the watch list, in its order, each with what is
known of its commits: :commits, the newest kept; :fresh, those since the
last one seen (all of them, when that one is no longer among those kept);
:checked, true once a fetch has asked; :tracked, true when the project's
host has a feed of commits at all."
  (let ((kept (make-hash-table :test 'equal)))
    (dolist (row (rows "SELECT * FROM intel_commit ORDER BY source_key, place DESC"))
      (push (list :id (getf row :commit-id) :title (getf row :title)
                  :date (getf row :commit-date) :author (getf row :author) :url (getf row :url))
            (gethash (getf row :source-key) kept)))
    (loop for row in (rows "SELECT source_key, url, name, seen FROM intel_source
WHERE kind = 'project' AND followed = 1 ORDER BY id")
          for project = (make-project (getf row :url) :name (getf row :name) :followed t)
          for commits = (gethash (getf row :source-key) kept)
          for seen = (position (getf row :seen) commits
                               :key (lambda (commit) (getf commit :id)) :test #'equal)
          collect (append project
                          (list :commits commits
                                :fresh (if seen (subseq commits 0 seen) commits)
                                :checked (and (getf row :seen) t)
                                :tracked (and (commit-feed-url project) t))))))

(defun update-key (id)
  "The project an update named ID is of: what stands before the @ of a
release's id, and all of a new repository's. A project's own key is itself."
  (subseq id 0 (position #\@ id)))

(defun follow (id)
  "Follow the project of the update named ID, or the project ID names. One
that isn't watched is, from now on."
  (let ((key (update-key id)))
    (unless (ppcre:scan "^post:" key)
      (in-transaction
        (when (zerop (change "UPDATE intel_source SET followed = 1
WHERE kind = 'project' AND lower(source_key) = lower(?)" key))
          (add-project (format nil "https://~a" key) :followed t))))))

(defun unfollow (id)
  "Stop following the project of the update named ID, or the project ID
names. It stays on the watch list, and leaves what the site shows of
commits."
  (change "UPDATE intel_source SET followed = 0
WHERE kind = 'project' AND lower(source_key) = lower(?)" (update-key id)))

(defun mark-seen (key)
  "Take the newest commit kept for the project KEY names as seen."
  (change "UPDATE intel_source SET seen = coalesce(
 (SELECT commit_id FROM intel_commit c WHERE c.source_key = intel_source.source_key ORDER BY place LIMIT 1),
 seen)
WHERE kind = 'project' AND lower(source_key) = lower(?)" key))

;;; Active elsewhere: repositories pushed to lately that the watch list
;;; doesn't have.

(defun active-repositories-url ()
  (format nil "https://api.github.com/search/repositories?q=~a&sort=updated&order=desc&per_page=~d"
          (quri:url-encode (format nil "language:\"Common Lisp\" pushed:>=~a stars:>=~d fork:false"
                                   (days-ago *active-days*) *active-stars*))
          *active-repositories*))

(defun active-repository (repository)
  (flet ((field (name)
           (let ((value (gethash name repository)))
             (unless (eq value 'null) value))))
    (list :key (format nil "github.com/~a" (field "full_name"))
          :name (field "full_name")
          :host "github.com"
          :url (field "html_url")
          :description (plain-text (or (field "description") "") 300)
          :pushed (subseq (field "pushed_at") 0 10)
          :stars (field "stargazers_count"))))

(defun active-repositories (json)
  "The repositories in JSON, GitHub's answer. The second value is true when
JSON is such an answer."
  (let* ((answer (ignore-errors (jzon:parse json)))
         (items (and (hash-table-p answer) (gethash "items" answer))))
    (values (when (vectorp items)
              (remove nil (map 'list (lambda (repository)
                                       (ignore-errors (active-repository repository)))
                               items)))
            (vectorp items))))

(defun add-active (repository &key hidden)
  (change "INSERT OR IGNORE INTO intel_active
(source_key, name, host, url, description, pushed, stars, hidden) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
          (getf repository :key) (getf repository :name) (getf repository :host)
          (getf repository :url) (getf repository :description) (getf repository :pushed)
          (getf repository :stars) (if hidden 1 0)))

(defun record-active (repositories)
  "Keep REPOSITORIES, a fetch's, in place of the last ones. What is hidden
stays hidden."
  (change "DELETE FROM intel_active WHERE hidden = 0")
  (mapc #'add-active repositories))

(defun active-projects ()
  "The repositories last found active that are neither on the watch list nor
hidden, the last pushed to first."
  (loop for row in (rows "SELECT * FROM intel_active a WHERE hidden = 0 AND NOT EXISTS
 (SELECT 1 FROM intel_source s WHERE s.kind = 'project' AND lower(s.source_key) = lower(a.source_key))
ORDER BY pushed DESC, id")
        collect (list :key (getf row :source-key) :name (getf row :name) :host (getf row :host)
                      :url (getf row :url) :description (getf row :description)
                      :pushed (getf row :pushed) :stars (getf row :stars))))

(defun hide-active (key)
  "Stop offering the repository KEY names, now and after later fetches."
  (change "UPDATE intel_active SET hidden = 1 WHERE lower(source_key) = lower(?)" key))

;;; What the desk does with an update. Each returns how many it changed: 1,
;;; or 0 when there is none by that name to do it to.

(defun clean-line (line)
  (shortened (trimmed (ppcre:regex-replace-all "\\s+" (or line "") " ")) *line-limit*))

(defun publish-update (id line)
  "Publish the update named ID with LINE, or change the line of one that is
published. An empty LINE publishes nothing."
  (let ((line (clean-line line)))
    (if (plusp (length line))
        (change "UPDATE intel_update SET line = ?, status = 'published', published_at = coalesce(published_at, ?)
WHERE update_id = ?" line (get-universal-time) id)
        0)))

(defun set-status (id from to)
  (change "UPDATE intel_update SET status = ?, published_at = NULL WHERE update_id = ? AND status = ?"
          to id from))

(defun unpublish-update (id)
  "Take the update named ID off the site and put it back in the queue, its
line kept."
  (set-status id "published" "new"))

(defun dismiss-update (id)
  "Set the update named ID aside. A later fetch doesn't bring it back."
  (set-status id "new" "dismissed"))

(defun restore-update (id)
  "Put a dismissed update back in the queue."
  (set-status id "dismissed" "new"))

;;; Importing the files Intel was kept in before the database: watch.txt and
;;; blogs.txt, one URL a line, then optionally a name, with a * before a
;;; followed project; and updates.sexp, inbox.sexp, following.sexp and
;;; active.sexp, one plist a line.

(defun read-forms (file)
  (when (probe-file file)
    (with-open-file (in file :external-format :utf-8)
      (with-standard-io-syntax
        (let ((*read-eval* nil))
          (loop for form = (read in nil in)
                until (eq form in)
                collect form))))))

(defun parse-source-line (line)
  "LINE's URL, its name or NIL, and true when a * marks it as followed. NIL
for an empty line, and for a comment, which starts with ; or #."
  (let ((line (trimmed line)))
    (unless (or (string= line "") (find (char line 0) ";#"))
      (let* ((bare (string-left-trim '(#\* #\Space #\Tab) line))
             (end (position-if (lambda (c) (find c '(#\Space #\Tab))) bare)))
        (values (subseq bare 0 end)
                (when end (trimmed (subseq bare end)))
                (char= (char line 0) #\*))))))

(defun import-sources (file add)
  "Call ADD with the URL, name and followed mark of each line of FILE.
Returns how many it added, and the lines it couldn't read."
  (let ((added 0) (bad nil))
    (when (probe-file file)
      (dolist (line (uiop:read-file-lines file :external-format :utf-8))
        (multiple-value-bind (url name followed) (parse-source-line line)
          (when url
            (ecase (funcall add url name followed)
              (:added (incf added))
              (:known)
              (:invalid (push (trimmed line) bad)))))))
    (values added (nreverse bad))))

(defun merged-updates (published inbox)
  "PUBLISHED, the site's updates, with what INBOX adds to them, then the rest
of INBOX. PUBLISHED says what is published: one that only INBOX calls so goes
back to the queue."
  (flet ((id (update) (getf update :id)))
    (append
     (loop for update in published
           for kept = (find (id update) inbox :key #'id :test #'string=)
           collect (append update (list :status :published
                                        :source (getf kept :source) :stars (getf kept :stars))))
     (loop for update in inbox
           unless (or (null (id update))        ; the line about the last fetch
                      (find (id update) published :key #'id :test #'string=))
             collect (if (eq (getf update :status) :published)
                         (list* :status :new update)
                         update)))))

(defun import-intel (directory)
  "Bring in the files in DIRECTORY, those that are there. What the database
has already is left as it is, so a second import adds only what is missing.
Returns a plist: how many :projects, :blogs, :updates and :published were
added, and :bad, the lines that couldn't be read."
  (let* ((directory (uiop:ensure-directory-pathname directory))
         (start (get-universal-time))
         (updates 0) (published 0))
    (flet ((file (name) (merge-pathnames name directory)))
      (unless (some (lambda (name) (probe-file (file name)))
                    '("watch.txt" "blogs.txt" "updates.sexp" "inbox.sexp"))
        (error "There are no Intel files in ~a" (uiop:native-namestring directory)))
      (in-transaction
        (multiple-value-bind (projects bad-projects)
            (import-sources (file "watch.txt")
                            (lambda (url name followed)
                              (add-project url :name name :followed followed)))
          (multiple-value-bind (blogs bad-blogs)
              (import-sources (file "blogs.txt")
                              (lambda (url name followed)
                                (declare (ignore followed))
                                (add-blog url :name name)))
            (loop for update in (merged-updates (read-forms (file "updates.sexp"))
                                                (read-forms (file "inbox.sexp")))
                  for place from 0
                  for site = (eq (getf update :status) :published)
                  ;; The file has the last published of a day first.
                  when (add-update update :published-at (and site (- start place)))
                    do (incf updates)
                       (when site (incf published)))
            (dolist (entry (read-forms (file "following.sexp")))
              (let ((key (getf (first (rows "SELECT source_key FROM intel_source
WHERE kind = 'project' AND lower(source_key) = lower(?) AND seen IS NULL" (getf entry :key)))
                               :source-key)))
                (when (and key (getf entry :commits))
                  (record-commits key (getf entry :commits))
                  (change "UPDATE intel_source SET seen = ? WHERE kind = 'project' AND source_key = ?"
                          (or (getf entry :seen) (getf (first (getf entry :commits)) :id)) key))))
            (dolist (form (read-forms (file "active.sexp")))
              (if (getf form :key)
                  (add-active form)
                  (dolist (key (getf form :hidden))
                    ;; Only the key was kept; a fetch doesn't bring it back.
                    (add-active (list :key key :name key :host "" :url "" :description ""
                                      :pushed "" :stars 0)
                                :hidden t))))
            (list :projects projects :blogs blogs :updates updates :published published
                  :bad (append bad-projects bad-blogs))))))))
