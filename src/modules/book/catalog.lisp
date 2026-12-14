(defpackage #:book/catalog
  (:use #:cl)
  (:export #:*book-name* #:*book-path* #:*book-title* #:*book-description*
           #:*chapters* #:chapter-slugs #:find-chapter
           #:chapter-slug #:chapter-description #:*site-name*
           #:*moved-chapters* #:moved-chapter
           #:*ebook-href* #:*ebook-price* #:*hardcover-href* #:*hardcover-price*
           #:*theme-packs* #:theme-pack-name #:theme-pack-themes #:theme-pack-href
           #:site-url))

(in-package #:book/catalog)

;;;; What the site says about the book: its chapters in order, with the title
;;;; and description each page gives search engines and link previews, the
;;;; addresses chapters used to have, and where the editions are sold.
;;;;
;;;; The chapters' HTML, in books/essentials/html/, is compiled elsewhere and
;;;; copied in; the controller adds this to it as it serves it, so a new copy
;;;; of the HTML keeps it. The sitemap lists *CHAPTERS*, and the
;;;; magazine's book cards read the editions' prices from here.

(defparameter *book-name* "essentials"
  "The book's folder under books/, and its address under /book.")

(defparameter *book-path* "/book/essentials")

(defparameter *site-name* "Almighty Lisp"
  "What the end of each book page's title names the site: the HTML says
ALMIGHTYLISP.COM.")

(defparameter *book-title* "Almighty Lisp: Common Lisp & Emacs Essentials"
  "The book's name in its structured data.")

(defparameter *book-description*
  "A free, friendly book for learning Common Lisp and Emacs: set up Doom Emacs and SBCL, learn the language and the Lisp IDE, then build and ship real libraries. All 16 chapters free to read online.")

(defparameter *chapters*
  '(("introduction"
     "Why Common Lisp is still a superb choice for building software today, and how this free book gets you from zero to shipping.")
    ("getting-started"
     "Install SBCL and Doom Emacs on macOS, Linux or Windows, learn the handful of Emacs and Lisp commands you need on day one, and start writing Lisp.")
    ("lisp-fundamentals"
     "Learn Common Lisp's syntax, symbols, functions, lists, control flow, iteration and strings, then put it all together in a game of tic-tac-toe.")
    ("emacs-fundamentals"
     "The Emacs you need to write Lisp comfortably: editing text, and moving around buffers, windows and projects.")
    ("the-lisp-ide"
     "Use SLY as an interactive Lisp IDE: read and navigate backtraces, trace functions, place stickers and break before errors are signaled.")
    ("structured-editing"
     "Edit Lisp code as structure rather than text: slurp, barf, drag forms around and move through the parentheses with ease.")
    ("beyond-lists"
     "Go beyond lists in Common Lisp with object-oriented programming in CLOS, hash tables, arrays and structures.")
    ("the-loop-macro"
     "A practical guide to Common Lisp's LOOP macro: iterating over lists, vectors and hash tables, accumulating, conditionals, destructuring and more, with examples.")
    ("errors-conditions"
     "How Common Lisp's condition system works: signal and define conditions, handle them, use restarts, and unwind safely.")
    ("macros"
     "Learn to write Common Lisp macros: compilation before evaluation, defining and redefining macros, variable capture and hygiene, and when a macro is the right tool.")
    ("organizing-code"
     "Structure a Common Lisp project with packages and ASDF systems, and choose a style of factoring that suits you.")
    ("the-ecosystem"
     "Find and manage Common Lisp libraries with Ultralisp, Qlot, ocicl and vend.")
    ("money-library"
     "Build a money library in Common Lisp step by step: a money type, arithmetic, splitting, formatting and currencies.")
    ("accounting-library"
     "Build a double-entry accounting library in Common Lisp: accounts, transactions, legs and balances, with tests and an example application.")
    ("deploying"
     "Ship Common Lisp programs as standalone executables, for command-line tools and web applications.")
    ("resources"
     "Hand-picked books, courses and websites for learning more Common Lisp and Emacs."))
  "Each chapter, in the book's order: its slug and the description search
engines and link previews show. The page's title is the chapter's own, from
its HTML.")

(defun chapter-slug (chapter) (first chapter))
(defun chapter-description (chapter) (second chapter))

(defun chapter-slugs ()
  (mapcar #'chapter-slug *chapters*))

(defun find-chapter (slug)
  (assoc slug *chapters* :test #'string=))

(defparameter *moved-chapters*
  '(("index" . nil)
    ("getting-started-w-doom-emacs-lisp" . "getting-started")
    ("project-money-library" . "money-library")
    ("project-accounting-library" . "accounting-library"))
  "Older copies of chapters, still in the HTML folder, and the chapter each
became: NIL for the book's first page. They are sent there, so a search
engine keeps one page for each.")

(defun moved-chapter (slug)
  "Where SLUG, an older chapter's, is now, or NIL when it has not moved."
  (let ((entry (assoc slug *moved-chapters* :test #'string=)))
    (when entry
      (if (cdr entry)
          (format nil "~a/~a" *book-path* (cdr entry))
          *book-path*))))

;;; The editions for sale. The prices are whole US dollars.

(defparameter *ebook-href*
  "https://almightylisp.gumroad.com/l/almighty-lisp-lisp-and-emacs-essentials-ebook"
  "The PDF's store page.")

(defparameter *ebook-price* 5)

(defparameter *hardcover-href* "https://www.amazon.com/dp/B0HL586JWT"
  "The print edition's store page.")

(defparameter *hardcover-price* 50)

;;; The Doom Emacs theme packs for sale. The book's theme picker shows their
;;; themes, so its sidebar offers them; the magazine's footer does too.

(defparameter *theme-packs*
  '(("Theme Pack 1" "Lisp ■ Titan ■ Gear ■ Macro"
     "https://almightylisp.gumroad.com/l/almighty-themes-pack-1")
    ("Theme Pack 2" "Ena ■ Mikasa ■ Lisp-X ■ Saga"
     "https://almightylisp.gumroad.com/l/almighty-themes-pack-2"))
  "Name, themes and store page of each Doom Emacs theme pack.")

(defun theme-pack-name (pack) (first pack))
(defun theme-pack-themes (pack) (second pack))
(defun theme-pack-href (pack) (third pack))

(defun site-url (path)
  "PATH, an address on the site, made absolute with the site's configured
origin (:shiso/site-origin), whatever host the request came in on, so
canonical links and the sitemap name one site. Where no origin is set, as in
development, the request's own."
  (let ((origin (shiso:setting :shiso/site-origin)))
    (if (and origin (plusp (length origin)))
        (concatenate 'string (string-right-trim "/" origin) path)
        (shiso:absolute-url path))))
