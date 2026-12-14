(defpackage #:book/catalog
  (:use #:cl)
  (:export #:*book-name* #:*book-path* #:*book-title* #:*book-description*
           #:*chapters* #:chapter-slugs #:find-chapter
           #:chapter-slug #:chapter-title #:chapter-description
           #:*moved-chapters* #:moved-chapter
           #:*ebook-href* #:*ebook-price* #:*hardcover-href* #:*hardcover-price*
           #:site-url))

(in-package #:book/catalog)

;;;; What the site says about the book: its chapters in order, with the title
;;;; and description each page gives search engines and link previews, the
;;;; addresses chapters used to have, and where the editions are sold.
;;;;
;;;; The chapters' HTML, in books/essentials/html/, is compiled elsewhere and
;;;; copied in; the controller adds this to its <head> as it serves it, so a
;;;; new copy of the HTML keeps it. The sitemap lists *CHAPTERS*, and the
;;;; magazine's book cards read the editions' prices from here.

(defparameter *book-name* "essentials"
  "The book's folder under books/, and its address under /book.")

(defparameter *book-path* "/book/essentials")

(defparameter *book-title* "Almighty Lisp: Common Lisp & Emacs Essentials")

(defparameter *book-description*
  "A free, friendly book for learning Common Lisp and Emacs: set up Doom Emacs and SBCL, learn the language and the Lisp IDE, then build and ship real libraries. All 16 chapters free to read online.")

(defparameter *chapters*
  '(("introduction" "Introduction: Why Common Lisp"
     "Why Common Lisp is still a superb choice for building software today, and how this free book gets you from zero to shipping.")
    ("getting-started" "Getting Started with Common Lisp, SBCL & Doom Emacs"
     "Install SBCL and Doom Emacs on macOS, Linux or Windows, learn the handful of Emacs and Lisp commands you need on day one, and start writing Lisp.")
    ("lisp-fundamentals" "Common Lisp Fundamentals: Syntax, Functions & Lists"
     "Learn Common Lisp's syntax, symbols, functions, lists, control flow, iteration and strings, then put it all together in a game of tic-tac-toe.")
    ("emacs-fundamentals" "Emacs Fundamentals for Lisp Programmers"
     "The Emacs you need to write Lisp comfortably: editing text, and moving around buffers, windows and projects.")
    ("the-lisp-ide" "The Lisp IDE: Debugging Common Lisp with SLY"
     "Use SLY as an interactive Lisp IDE: read and navigate backtraces, trace functions, place stickers and break before errors are signaled.")
    ("structured-editing" "Structured Editing for Lisp: Slurping, Barfing & More"
     "Edit Lisp code as structure rather than text: slurp, barf, drag forms around and move through the parentheses with ease.")
    ("beyond-lists" "Beyond Lists: CLOS, Hash Tables, Arrays & Structures"
     "Go beyond lists in Common Lisp with object-oriented programming in CLOS, hash tables, arrays and structures.")
    ("the-loop-macro" "The LOOP Macro in Common Lisp: A Practical Guide"
     "A practical guide to Common Lisp's LOOP macro: iterating over lists, vectors and hash tables, accumulating, conditionals, destructuring and more, with examples.")
    ("errors-conditions" "Errors, Conditions & Restarts in Common Lisp"
     "How Common Lisp's condition system works: signal and define conditions, handle them, use restarts, and unwind safely.")
    ("macros" "Common Lisp Macros: How and When to Write Them"
     "Learn to write Common Lisp macros: compilation before evaluation, defining and redefining macros, variable capture and hygiene, and when a macro is the right tool.")
    ("organizing-code" "Organizing Common Lisp Code: Packages & Systems"
     "Structure a Common Lisp project with packages and ASDF systems, and choose a style of factoring that suits you.")
    ("the-ecosystem" "The Common Lisp Ecosystem: Ultralisp, Qlot, ocicl & Vend"
     "Find and manage Common Lisp libraries with Ultralisp, Qlot, ocicl and vend.")
    ("money-library" "Project: Build a Money Library in Common Lisp"
     "Build a money library in Common Lisp step by step: a money type, arithmetic, splitting, formatting and currencies.")
    ("accounting-library" "Project: Build an Accounting Library in Common Lisp"
     "Build a double-entry accounting library in Common Lisp: accounts, transactions, legs and balances, with tests and an example application.")
    ("deploying" "Deploying Common Lisp: Executables for CLI and Web Apps"
     "Ship Common Lisp programs as standalone executables, for command-line tools and web applications.")
    ("resources" "Resources for Learning Common Lisp and Emacs"
     "Hand-picked books, courses and websites for learning more Common Lisp and Emacs."))
  "Each chapter, in the book's order: its slug, the title of its page and the
description search engines and link previews show.")

(defun chapter-slug (chapter) (first chapter))
(defun chapter-title (chapter) (second chapter))
(defun chapter-description (chapter) (third chapter))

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

(defun site-url (path)
  "PATH, an address on the site, made absolute with the site's configured
origin (:shiso/site-origin), whatever host the request came in on, so
canonical links and the sitemap name one site. Where no origin is set, as in
development, the request's own."
  (let ((origin (shiso:setting :shiso/site-origin)))
    (if (and origin (plusp (length origin)))
        (concatenate 'string (string-right-trim "/" origin) path)
        (shiso:absolute-url path))))
