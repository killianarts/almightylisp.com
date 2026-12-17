(defsystem "almightylisp"
  :author "Micah Killian <micah@almightylisp.com>"
  :maintainer "Micah Killian <micah@almightylisp.com>"
  :description "The almightylisp.com website"
  :license "MIT"
  :version "0.1"
  :depends-on (:almightylisp/core
               :cl-org-mode
               ;; Project modules
               :book
               :article
               :author
               :magazine
               :home)
  ;; The application loads after its modules: DEFINE-APPLICATION gives each
  ;; registered module its mount prefix, so SHISO:URL is right before a
  ;; module's first request (the sitemap needs that).
  :components ((:file "main" :pathname "src/main"))
  :build-operation "program-op"
  :build-pathname "almightylisp"
  :entry-point "almightylisp:main")

(defsystem "almightylisp/core"
  :author "Micah Killian <micah@killianarts.online>"
  :maintainer "Micah Killian <micah@killianarts.online>"
  :description "The almightylisp.com website"
  :license "MIT"
  :version "0.1"
  :depends-on (:shiso :datastar-cl :dbd-sqlite3 :str)
  :pathname "src"
  :serial t
  :components ((:module "hypermedia"
                :serial t
                :components ((:file "components")
                             (:file "package")))
               (:file "utils")
               (:file "settings")))


