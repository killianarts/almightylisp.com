(defpackage #:almightylisp/settings
  (:use #:cl))

(in-package #:almightylisp/settings)

;;;; The site's settings: Shiso's and every module's, in one place.
;;;;
;;;; What differs between machines goes in the environment: on the server,
;;;; almightylisp.env (HOST, PORT, SHISO_ENV=production); here, .env
;;;; (SHISO_ENV=development, and anything else for this machine). Secrets,
;;;; like GITHUB_TOKEN, only ever go there.
;;;;
;;;; This file loads before the modules that define the :magazine/ settings;
;;;; their names are checked when the server starts. `(shiso:print-settings)`,
;;;; or `almightylisp settings`, lists them all, with where each value came
;;;; from.

;;; The cache policy of the site's public pages. See "Cache pages and purge
;;; the CDN" in Shiso's docs.
;;;
;;; The browser keeps a page for a minute. htmx's preload extension depends
;;; on it: it fetches a page when a link is hovered, and the click is then
;;; served from the cache. Cloudflare keeps a page for 30 days, so visitors
;;; far from the server get it from nearby. Only Cloudflare reads
;;; CDN-Cache-Control, so no other shared cache keeps a page that long.
;;; `make update' purges Cloudflare's cache, so a deploy shows at once.
(shiso:define-cache-policy :page
  (:public :max-age 60 :cdn-max-age 2592000))

;;; A 500 is served from static/errors/500.html, which needs nothing from the
;;; application that has just failed. The 404 page is in the magazine's
;;; controllers.
(setf shiso:*prefer-static-5xx* t)

(shiso:configure
  ;; In development, absolute URLs point at this machine.
  (:shiso :site-origin (shiso:per-environment :production "https://almightylisp.com"))
  ;; Relative to the directory the server runs in.
  (:database :name "db/almightylisp2.db"))
