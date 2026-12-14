(defpackage #:book/controllers
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:catalog #:book/catalog))
  (:export #:essentials-chapter #:chapter))

(in-package #:book/controllers)
(defparameter *books-directory*
  (asdf:system-relative-pathname "book" "books/"))

(defun read-chapter-file (book-name slug)
  "Read html/<slug>.html from books/<book-name>/html/."
  (let ((path (merge-pathnames
               (make-pathname :directory `(:relative ,book-name "html")
                              :name slug :type "html")
               *books-directory*)))
    (when (probe-file path)
      (uiop:read-file-string path))))

;;; What the served HTML gains: a title and description that say what the
;;; page teaches, its canonical address and link preview tags, and on the
;;; book's first page, the editions for sale. See catalog.lisp.

(defun escape (text)
  "TEXT made safe inside HTML text and attribute values."
  (with-output-to-string (out)
    (loop for char across text
          do (case char
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (t (write-char char out))))))

(defun json-string (text)
  "TEXT as a JSON string, safe inside a <script> element."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across text
          do (case char
               (#\" (write-string "\\\"" out))
               (#\\ (write-string "\\\\" out))
               (#\< (write-string "\\u003c" out))
               (#\Newline (write-string "\\n" out))
               (t (write-char char out))))
    (write-char #\" out)))

(defun book-json-ld ()
  "The book, its editions and their prices, as schema.org JSON-LD."
  (format nil "<script type=\"application/ld+json\">{\"@context\":\"https://schema.org\",\"@type\":\"Book\",\"name\":~a,\"description\":~a,\"url\":~a,\"author\":{\"@type\":\"Person\",\"name\":\"Micah Killian\"},\"inLanguage\":\"en\",\"isAccessibleForFree\":true,\"workExample\":[{\"@type\":\"Book\",\"bookFormat\":\"https://schema.org/EBook\",\"offers\":{\"@type\":\"Offer\",\"price\":\"~d\",\"priceCurrency\":\"USD\",\"url\":~a,\"availability\":\"https://schema.org/InStock\"}},{\"@type\":\"Book\",\"bookFormat\":\"https://schema.org/Hardcover\",\"offers\":{\"@type\":\"Offer\",\"price\":\"~d\",\"priceCurrency\":\"USD\",\"url\":~a,\"availability\":\"https://schema.org/InStock\"}}]}</script>"
          (json-string catalog:*book-title*)
          (json-string catalog:*book-description*)
          (json-string (catalog:site-url catalog:*book-path*))
          catalog:*ebook-price* (json-string catalog:*ebook-href*)
          catalog:*hardcover-price* (json-string catalog:*hardcover-href*)))

(defun head-tags (title description path &key book-page-p)
  "The <head> tags for a book page. TITLE is its title as the HTML has it,
already escaped."
  (let ((url (catalog:site-url path)))
    (format nil "<meta name=\"description\" content=\"~a\"><link rel=\"canonical\" href=\"~a\"><meta property=\"og:site_name\" content=\"Almighty Lisp\"><meta property=\"og:type\" content=\"~a\"><meta property=\"og:title\" content=\"~a\"><meta property=\"og:description\" content=\"~a\"><meta property=\"og:url\" content=\"~a\"><meta property=\"og:image\" content=\"~a\"><meta name=\"twitter:card\" content=\"summary_large_image\"><meta name=\"twitter:site\" content=\"@almighty_lisp\">~@[~a~]"
            (escape description) (escape url)
            (if book-page-p "book" "article")
            (or title "") (escape description) (escape url)
            (escape (catalog:site-url "/static/assets/images/x-posts-preview-image.png"))
            (when book-page-p (book-json-ld)))))

(defun editions-html ()
  "The ways to read the book, for the top of its first page."
  (format nil "<section class=\"book-editions\" aria-labelledby=\"book-editions-heading\"><h2 id=\"book-editions-heading\">Read it free, or keep a copy</h2><p>Every chapter is free to read right here. If you'd like the book offline or on your desk, the ebook and hardcover help keep it going.</p><ul><li><a href=\"~a\">Start reading free</a><span>All 16 chapters, in your browser</span></li><li><a href=\"~a\">Buy the ebook ($~d)</a><span>PDF, to keep and read offline</span></li><li><a href=\"~a\">Buy the hardcover ($~d)</a><span>The whole book, in print</span></li></ul></section>"
          (escape (format nil "~a/~a" catalog:*book-path* (first (catalog:chapter-slugs))))
          (escape catalog:*ebook-href*) catalog:*ebook-price*
          (escape catalog:*hardcover-href*) catalog:*hardcover-price*))

(defun replace-once (html old new)
  "HTML with its first OLD replaced by NEW; HTML as it was without one."
  (let ((start (search old html)))
    (if start
        (concatenate 'string (subseq html 0 start) new (subseq html (+ start (length old))))
        html)))

(defun page-title (html)
  "HTML's title, escaped as the HTML has it, naming the site as
CATALOG:*SITE-NAME* where the compiled book says ALMIGHTYLISP.COM."
  (let* ((start (search "<title>" html))
         (end (and start (search "</title>" html :start2 start))))
    (when end
      (let ((title (subseq html (+ start (length "<title>")) end)))
        (replace-once title "ALMIGHTYLISP.COM" (escape catalog:*site-name*))))))

(defun with-title (html title)
  "HTML with TITLE, already escaped, as its title."
  (let* ((start (search "<title>" html))
         (end (and start (search "</title>" html :start2 start))))
    (if end
        (concatenate 'string (subseq html 0 start) "<title>" title (subseq html end))
        html)))

(defun sidebar-html ()
  "The editions for sale, for the sidebar of every book page, under its
contents and above the theme picker. It borrows the sidebar's own heading and
link styles (see book-navigation.css)."
  (format nil "<div class=\"book-navigation__buy\"><p class=\"book-navigation__chapter-name-heading\"><span>Buy the Book</span></p><a class=\"book-navigation__section-link\" href=\"~a\"><span class=\"book-navigation__section-link-text\">Ebook (PDF)</span> <small class=\"book-navigation__buy-price\">$~d</small></a><a class=\"book-navigation__section-link\" href=\"~a\"><span class=\"book-navigation__section-link-text\">Hardcover</span> <small class=\"book-navigation__buy-price\">$~d</small></a></div>"
          (escape catalog:*ebook-href*) catalog:*ebook-price*
          (escape catalog:*hardcover-href*) catalog:*hardcover-price*))

(defun with-sidebar (html)
  (replace-once html "<form id=\"theme-select-form\">"
                (concatenate 'string (sidebar-html) "<form id=\"theme-select-form\">")))

(defun with-page-metadata (html slug)
  "HTML, the page of chapter SLUG (\"index\" for the book's first page), with
the metadata catalog.lisp has for it. A page the catalog doesn't list is
served as it is, but kept out of search results."
  (let* ((chapter (catalog:find-chapter slug))
         (title (page-title html))
         (html (with-sidebar (if title (with-title html title) html))))
    (cond ((string= slug "index")
           (replace-once
            (replace-once html
                          "</head>"
                          (concatenate 'string
                                       (head-tags title catalog:*book-description*
                                                  catalog:*book-path* :book-page-p t)
                                       "</head>"))
            "<article class=\"book\"><nav class=\"book-toc\">"
            (concatenate 'string "<article class=\"book\">" (editions-html)
                         "<nav class=\"book-toc\">")))
          (chapter
           (replace-once html
                         "</head>"
                         (concatenate 'string
                                      (head-tags title (catalog:chapter-description chapter)
                                                 (format nil "~a/~a" catalog:*book-path* slug))
                                      "</head>")))
          (t
           (replace-once html "</head>"
                         "<meta name=\"robots\" content=\"noindex, follow\"></head>")))))

(defun chapter (book-name &optional (slug "index"))
  "Serve a book chapter. Returns the HTML file for book-name/slug, with its
metadata; an older chapter's address is sent to the chapter it became."
  (when (or (find #\/ book-name) (search ".." book-name)
            (find #\/ slug) (search ".." slug))
    (return-from chapter (s:http-response "Not found" :code 404)))
  ;; The book's first page is served for "index" too, but only its own
  ;; address, not /book/essentials/index, is kept.
  (let ((moved (and (string= book-name catalog:*book-name*)
                    (or (string/= slug "index")
                        (uiop:string-suffix-p (s:current-path) "/index"))
                    (catalog:moved-chapter slug))))
    (when moved
      (return-from chapter (s:redirect-response moved :code 301))))
  (let ((html (read-chapter-file book-name slug)))
    (cond ((null html) (s:http-response "Not found" :code 404))
          ((string= book-name catalog:*book-name*)
           (s:http-response (with-page-metadata html slug)))
          (t (s:http-response html)))))
