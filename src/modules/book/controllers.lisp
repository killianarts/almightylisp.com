(defpackage #:book/controllers
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:ah #:almighty-html)
                    (#:jzon #:com.inuoe.jzon)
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

;;; What the served HTML gains, written with almighty-html and put into the
;;; compiled page as it is served: its title naming the site as Almighty
;;; Lisp, a description, its canonical address and link preview tags; in the
;;; sidebar, the editions for sale, a heading for the theme picker and the
;;; theme packs under it; and on
;;; the book's first page, the editions again with the book's structured
;;; data. See catalog.lisp.

(defun unescape (text)
  "TEXT, from the compiled HTML, with its character references decoded, so
that almighty-html can escape it again once."
  (ppcre:regex-replace-all
   "&(#[xX][0-9a-fA-F]+|#[0-9]+|amp|lt|gt|quot|apos);" text
   (lambda (match reference)
     (declare (ignore match))
     (cond ((string= reference "amp") "&")
           ((string= reference "lt") "<")
           ((string= reference "gt") ">")
           ((string= reference "quot") "\"")
           ((string= reference "apos") "'")
           ((char-equal (char reference 1) #\x)
            (string (code-char (parse-integer reference :start 2 :radix 16))))
           (t (string (code-char (parse-integer reference :start 1))))))
   :simple-calls t))

(defun json-object (&rest keys-and-values)
  "A JSON object of KEYS-AND-VALUES, in order, for JZON:STRINGIFY."
  (let ((object (make-hash-table :test #'equal)))
    (loop for (key value) on keys-and-values by #'cddr
          do (setf (gethash key object) value))
    object))

(defun edition (format price href)
  (json-object "@type" "Book"
               "bookFormat" format
               "offers" (json-object "@type" "Offer"
                                     "price" (princ-to-string price)
                                     "priceCurrency" "USD"
                                     "url" href
                                     "availability" "https://schema.org/InStock")))

(defun book-json-ld ()
  "The book, its editions and their prices, as schema.org JSON-LD. Its
\"</\" is written \"<\\/\", so no text in it can end the script."
  (let ((json (jzon:stringify
               (json-object "@context" "https://schema.org"
                            "@type" "Book"
                            "name" catalog:*book-title*
                            "description" catalog:*book-description*
                            "url" (catalog:site-url catalog:*book-path*)
                            "author" (json-object "@type" "Person" "name" "Micah Killian")
                            "inLanguage" "en"
                            "isAccessibleForFree" t
                            "workExample"
                            (vector (edition "https://schema.org/EBook"
                                             catalog:*ebook-price* catalog:*ebook-href*)
                                    (edition "https://schema.org/Hardcover"
                                             catalog:*hardcover-price* catalog:*hardcover-href*))))))
    (ah:</>
     (script :type "application/ld+json"
       (raw! (ppcre:regex-replace-all "</" json "<\\\\/"))))))

(defun head-tags (title description path &key book-page-p)
  "The tags a book page's <head> gains. TITLE is its title, as text."
  (let ((url (catalog:site-url path)))
    (ah:render-to-string
     (ah:</>
      (<>
        (meta :name "description" :content description)
        (link :rel "canonical" :href url)
        (meta :property "og:site_name" :content catalog:*site-name*)
        (meta :property "og:type" :content (if book-page-p "book" "article"))
        (meta :property "og:title" :content title)
        (meta :property "og:description" :content description)
        (meta :property "og:url" :content url)
        (meta :property "og:image"
          :content (catalog:site-url "/static/assets/images/x-posts-preview-image.png"))
        (meta :name "twitter:card" :content "summary_large_image")
        (meta :name "twitter:site" :content "@almighty_lisp")
        (when book-page-p (book-json-ld)))))))

(defun price-text (price)
  (format nil "$~d" price))

(defun editions-html ()
  "The editions for sale, for the top of the book's first page. Reading it
free needs no link: the reader is already there."
  (ah:render-to-string
   (ah:</>
    (section :class "book-editions" :aria-labelledby "book-editions-heading"
      (h2 :id "book-editions-heading" "Read it free, or keep a copy")
      (p "Every chapter is free to read right here. If you'd like the book offline or just want a piece of cold, hard Common Lisp paraphernalia to have and to hold, the ebook and hardcover are available for purchase. Every purchase helps me produce more Almighty Lisp propaganda.")
      (ul
        (li (a :href catalog:*ebook-href*
              (format nil "Buy the ebook (~a)" (price-text catalog:*ebook-price*)))
          (span "PDF, to keep and read offline"))
        (li (a :href catalog:*hardcover-href*
              (format nil "Buy the hardcover (~a)" (price-text catalog:*hardcover-price*)))
          (span "The whole book, in print")))))))

(defun sidebar-html ()
  "The foot of every book page's sidebar, above the theme picker: the
editions for sale, then the picker's heading. They borrow the sidebar's own
heading and link styles (see book-navigation.css)."
  (ah:render-to-string
   (ah:</>
    (<>
      (div :class "book-navigation__buy"
        (p :class "book-navigation__chapter-name-heading" (span "Buy the Book"))
        (a :class "book-navigation__section-link" :href catalog:*ebook-href*
          (span :class "book-navigation__section-link-text" "Ebook (PDF)")
          " "
          (small :class "book-navigation__buy-price" (price-text catalog:*ebook-price*)))
        (a :class "book-navigation__section-link" :href catalog:*hardcover-href*
          (span :class "book-navigation__section-link-text" "Hardcover")
          " "
          (small :class "book-navigation__buy-price" (price-text catalog:*hardcover-price*))))
      (label :for "theme-select"
        :class "book-navigation__chapter-name-heading book-navigation__theme-heading"
        (span "Theme"))))))

(defun theme-packs-html ()
  "The theme packs for sale, under the sidebar's theme picker: the themes it
offers, for Doom Emacs."
  (ah:render-to-string
   (ah:</>
    (div :class "book-navigation__theme-packs"
      (p :class "book-navigation__theme-packs-note" "Get these themes for Doom Emacs")
      (mapcar (lambda (pack)
                (ah:</>
                 (a :class "book-navigation__section-link book-navigation__theme-pack"
                   :href (catalog:theme-pack-href pack)
                   (span :class "book-navigation__section-link-text"
                     (catalog:theme-pack-name pack))
                   (small :class "book-navigation__theme-pack-themes"
                     (catalog:theme-pack-themes pack)))))
              catalog:*theme-packs*)))))

(defun replace-once (html old new)
  "HTML with its first OLD replaced by NEW; HTML as it was without one."
  (let ((start (search old html)))
    (if start
        (concatenate 'string (subseq html 0 start) new (subseq html (+ start (length old))))
        html)))

(defun title-bounds (html)
  "Where HTML's <title> element starts and ends, or NIL."
  (let* ((start (search "<title>" html))
         (end (and start (search "</title>" html :start2 start))))
    (when end
      (values start (+ end (length "</title>"))))))

(defun page-title (html)
  "HTML's title, as text, naming the site as CATALOG:*SITE-NAME* where the
compiled book says ALMIGHTYLISP.COM."
  (multiple-value-bind (start end) (title-bounds html)
    (when start
      (replace-once (unescape (subseq html (+ start (length "<title>"))
                                      (- end (length "</title>"))))
                    "ALMIGHTYLISP.COM" catalog:*site-name*))))

(defun with-title (html title)
  "HTML with its <title> element made again with TITLE."
  (multiple-value-bind (start end) (title-bounds html)
    (if start
        (concatenate 'string (subseq html 0 start)
                     (ah:render-to-string (ah:</> (title title)))
                     (subseq html end))
        html)))

(defun with-sidebar (html)
  "HTML with the sidebar's foot around its theme picker, the page's one form."
  (replace-once (replace-once html "<form id=\"theme-select-form\">"
                              (concatenate 'string (sidebar-html)
                                           "<form id=\"theme-select-form\">"))
                "</form>"
                (concatenate 'string "</form>" (theme-packs-html))))

(defun with-head-tags (html tags)
  (replace-once html "</head>" (concatenate 'string tags "</head>")))

(defun with-page-metadata (html slug)
  "HTML, the page of chapter SLUG (\"index\" for the book's first page), with
what catalog.lisp has for it. A page the catalog doesn't list is served with
its title and sidebar, but kept out of search results."
  (let* ((chapter (catalog:find-chapter slug))
         (title (page-title html))
         (html (with-sidebar (if title (with-title html title) html))))
    (cond ((string= slug "index")
           (replace-once
            (with-head-tags html (head-tags title catalog:*book-description*
                                            catalog:*book-path* :book-page-p t))
            "<article class=\"book\"><nav class=\"book-toc\">"
            (concatenate 'string "<article class=\"book\">" (editions-html)
                         "<nav class=\"book-toc\">")))
          (chapter
           (with-head-tags html (head-tags title (catalog:chapter-description chapter)
                                           (format nil "~a/~a" catalog:*book-path* slug))))
          (t
           (with-head-tags html (ah:render-to-string
                                 (ah:</> (meta :name "robots" :content "noindex, follow"))))))))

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
