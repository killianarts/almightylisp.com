(uiop:define-package #:almighty-smtp
  (:use #:cl)
  (:use-reexport #:almighty-smtp/conditions
                 #:almighty-smtp/wire
                 #:almighty-smtp/data
                 #:almighty-smtp/auth
                 #:almighty-smtp/connection
                 #:almighty-smtp/send))
