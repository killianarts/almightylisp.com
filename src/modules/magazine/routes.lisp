(defpackage #:magazine/routes
  (:use #:cl)
  (:local-nicknames (#:s #:shiso)
                    (#:controllers #:magazine/controllers)))

(in-package #:magazine/routes)

(s:define-module magazine
  (:cache (:page :tags ("magazine")))
  (:urls (:GET "/" #'controllers:index "index" :cache (:page :tags ("magazine" "intel")))
         (:GET "/robots.txt" #'controllers:robots-txt "robots-txt")
         (:GET "/archive" #'controllers:archive "archive")
         (:GET "/archive/lab" #'controllers:archive-lab "archive-lab")
         ;; Our projects, and the docs of every library. docs.lisp writes
         ;; these addresses out too, to check links as it reads the files.
         ;; Staff only, and never cached, until the docs are ready: see
         ;; DOCS:*PUBLIC*. A shared cache must not keep a page that was shown
         ;; to a signed-in user, nor the redirect to /login.
         (:GET "/projects" #'controllers:projects "projects"
               :guard (:require :staff) :cache :no-store)
         (:GET "/projects/:slug" #'controllers:project "project"
               :guard (:require :staff) :cache :no-store)
         (:GET "/docs" #'controllers:docs-index "docs"
               :guard (:require :staff) :cache :no-store)
         (:GET "/docs/:library" #'controllers:library "library"
               :guard (:require :staff) :cache :no-store)
         (:GET "/docs/:library/:kind/:page" #'controllers:doc "doc"
               :guard (:require :staff) :cache :no-store)
         (:GET "/search" #'controllers:search-results "search" :cache :no-store)
         (:GET "/intel" #'controllers:intel "intel" :cache (:page :tags ("magazine" "intel")))
         ;; The Intel desk: every address under /intel/desk asks for a staff
         ;; login, and none is cached. Those that write the site's static
         ;; pages again are kept out of the request's transaction, which
         ;; would hold the database's one write lock while they do.
         (:GET "/intel/desk" #'controllers:intel-desk "intel-desk"
               :guard (:require :staff) :cache :no-store)
         (:POST "/intel/desk/fetch" #'controllers:intel-fetch "intel-fetch"
                :guard (:require :staff) :cache :no-store :atomic nil)
         (:POST "/intel/desk/publish" #'controllers:intel-publish "intel-publish"
                :guard (:require :staff) :cache :no-store :atomic nil)
         (:POST "/intel/desk/unpublish" #'controllers:intel-unpublish "intel-unpublish"
                :guard (:require :staff) :cache :no-store :atomic nil)
         (:POST "/intel/desk/dismiss" #'controllers:intel-dismiss "intel-dismiss"
                :guard (:require :staff) :cache :no-store)
         (:POST "/intel/desk/restore" #'controllers:intel-restore "intel-restore"
                :guard (:require :staff) :cache :no-store)
         (:POST "/intel/desk/follow" #'controllers:intel-follow "intel-follow"
                :guard (:require :staff) :cache :no-store :atomic nil)
         (:POST "/intel/desk/unfollow" #'controllers:intel-unfollow "intel-unfollow"
                :guard (:require :staff) :cache :no-store :atomic nil)
         (:POST "/intel/desk/seen" #'controllers:intel-seen "intel-seen"
                :guard (:require :staff) :cache :no-store)
         (:POST "/intel/desk/hide" #'controllers:intel-hide "intel-hide"
                :guard (:require :staff) :cache :no-store)
         (:POST "/intel/desk/sources/add" #'controllers:intel-add-source "intel-add-source"
                :guard (:require :staff) :cache :no-store :atomic nil)
         (:POST "/intel/desk/sources/remove" #'controllers:intel-remove-source "intel-remove-source"
                :guard (:require :staff) :cache :no-store :atomic nil)
         ;; Public while the IRC listener runs: the homepage asks for it.
         (:GET "/intel/stream" #'controllers:intel-stream "intel-stream" :cache :no-store)
         (:POST "/intel/desk/irc/start" #'controllers:intel-irc-start "intel-irc-start"
                :guard (:require :staff) :cache :no-store)
         (:POST "/intel/desk/irc/stop" #'controllers:intel-irc-stop "intel-irc-stop"
                :guard (:require :staff) :cache :no-store)
         (:GET "/og-preview" #'controllers:og-preview "og-preview" :cache :no-store)
         (:GET "/article/:slug" #'controllers:article "article")))

;; The magazine used to be at /magazine. This is mounted there, and sends each
;; of its old addresses to the same page at the root.
(s:define-module magazine-moved
  (:urls (:GET "/" #'controllers:moved "index")
         (:GET "/*" #'controllers:moved "page")))
