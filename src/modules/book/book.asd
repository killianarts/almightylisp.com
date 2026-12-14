(defsystem "book"
  :description "book module"
  :version "0.1"
  :depends-on (:shiso :almightylisp/core :almighty-html :com.inuoe.jzon :cl-ppcre)
  :pathname "."
  :serial t
  :components ((:file "catalog")
               (:file "models")
               (:file "forms")
               (:module "hypermedia"
                :components ((:file "components")))
               (:file "controllers")
               (:file "routes")
               (:file "sitemaps")
               (:file "convert")
               (:file "book")))
