(defpackage #:almighty-email/t/message
  (:use #:cl #:lisp-unit2 #:almighty-email/t/suite)
  (:local-nicknames (#:email #:almighty-email)))

(in-package #:almighty-email/t/message)

(defun written (message)
  (email:message-string message :policy email:*display-policy*))

(defun simple (&rest arguments)
  "A message with a sender, a recipient and a subject, unless ARGUMENTS give
others. ARGUMENTS come first: of two equal keywords, the first one counts."
  (apply #'email:make-message
         (append arguments
                 (list :from "Sender <sender@example.com>" :to "to@example.com"
                       :subject "Hello" :date (encode-universal-time 0 31 12 14 12 2026 -9)))))

(define-test a-plain-text-message ()
  (let ((text (written (simple :text (format nil "Line one~%Line two~%")))))
    ;; The Date depends on the local time zone: DATES-CARRY-A-NUMERIC-ZONE checks it.
    (assert-equal "Date: " (subseq (first (header-lines text)) 0 6))
    (assert-equal '("From: Sender <sender@example.com>"
                    "To: to@example.com"
                    "Subject: Hello")
                  (subseq (header-lines text) 1 4))
    (assert-true (search (format nil "Content-Type: text/plain; charset=utf-8~%~
Content-Transfer-Encoding: 7bit~%~%Line one~%Line two~%")
                         text))
    (assert-true (search "MIME-Version: 1.0" text))))

(define-test dates-carry-a-numeric-zone ()
  ;; Noon UTC, written in UTC.
  (let ((date (email:format-date (encode-universal-time 0 0 12 1 1 2027 0))))
    (assert-true (and (search " 2027 " date)
                      (member (char date (- (length date) 5)) '(#\+ #\-))
                      (every #'digit-char-p (subseq date (- (length date) 4))))
                 date)))

(define-test smtp-policy-uses-crlf ()
  (let ((text (email:message-string (simple :text "Hi") :policy email:*smtp-policy*)))
    (assert-false (search (string #\Newline) (remove-crlf text)))))

(defun remove-crlf (text)
  (with-output-to-string (out)
    (loop with i = 0
          while (< i (length text))
          do (if (and (char= #\Return (char text i)) (< (1+ i) (length text))
                      (char= #\Newline (char text (1+ i))))
                 (incf i 2)
                 (progn (write-char (char text i) out) (incf i))))))

(define-test bcc-is-in-the-envelope-not-the-headers ()
  (let ((message (simple :cc "cc@example.com" :bcc "Hidden <hidden@example.com>"
                         :text "Hi")))
    (assert-false (search "hidden@example.com" (written message)))
    (assert-false (search "Bcc" (written message)))
    (assert-equal '("to@example.com" "cc@example.com" "hidden@example.com")
                  (email:envelope-recipients message))
    (assert-equal "sender@example.com" (email:envelope-sender message))))

(define-test recipients-appear-once ()
  (assert-equal '("a@example.com" "b@example.com")
                (email:envelope-recipients
                 (simple :to "a@example.com, b@example.com" :cc "A@example.com" :text "Hi"))))

(define-test text-and-html-are-alternatives ()
  (let ((text (written (simple :text "Plain" :html "<p>Rich</p>"))))
    (assert-true (search "Content-Type: multipart/alternative;" text))
    (assert-true (< (search "text/plain" text) (search "text/html" text))
                 "The plain part comes first; mail programs prefer the last they can show.")))

(define-test non-ascii-text-is-encoded ()
  (let* ((body "こんにちは、世界。今日は良い天気です。")
         (text (written (simple :text body))))
    (assert-true (email:ascii-p text))
    (assert-true (or (search "Content-Transfer-Encoding: base64" text)
                     (search "Content-Transfer-Encoding: quoted-printable" text)))))

(define-test mostly-ascii-text-is-quoted-printable ()
  (let ((text (written (simple :text "The café is open."))))
    (assert-true (search "Content-Transfer-Encoding: quoted-printable" text))
    (assert-true (search "The caf=C3=A9 is open." text))))

(define-test utf-8-policy-sends-8bit ()
  (let ((text (email:message-string (simple :subject "件名" :text "本文")
                                    :policy email:*smtputf8-policy*)))
    (assert-true (search "Subject: 件名" text))
    (assert-true (search "Content-Transfer-Encoding: 8bit" text))
    (assert-true (search "本文" text))))

(define-test long-lines-are-never-7bit ()
  (let ((text (written (simple :text (make-string 1200 :initial-element #\a)))))
    (assert-false (search "Content-Transfer-Encoding: 7bit" text))
    (assert-true (every (lambda (line) (<= (length line) 998)) (lines text)))))

(define-test attachments ()
  (let ((message (simple :text "See attached.")))
    (email:add-attachment message (coerce #(1 2 3 255) '(vector (unsigned-byte 8)))
                          :filename "data.bin")
    (email:add-attachment message "a,b" :filename "請求書.csv")
    (let ((text (written message)))
      (assert-true (search "Content-Type: multipart/mixed;" text))
      (assert-true (search "Content-Disposition: attachment; filename=data.bin" text))
      (assert-true (search "AQID/w==" text))
      (assert-true (search "filename*=utf-8''%E8%AB%8B%E6%B1%82%E6%9B%B8.csv" text))
      ;; A string goes as UTF-8, and its text type says so.
      (assert-true (search "Content-Type: text/csv; charset=utf-8;" text)))))

(define-test attachments-from-files ()
  (let ((path (asdf:system-relative-pathname "almighty-email" "LICENSE"))
        (message (simple :text "Here.")))
    (let ((attachment (email:add-attachment message path)))
      (assert-equal "LICENSE" (email:attachment-filename attachment))
      ;; A file's encoding is unknown, so no charset is claimed.
      (assert-false (email:attachment-charset attachment))
      (assert-true (search "MIT License" (babel:octets-to-string (email:attachment-data attachment)))))))

(define-test inline-images ()
  (let* ((message (simple :text "Plain" :html "<img>"))
         (id (email:add-inline message (coerce #(137 80 78 71) '(vector (unsigned-byte 8)))
                               :filename "logo.png"))
         (text (written message)))
    (assert-true (search "@example.com" id))
    (assert-true (search (format nil "Content-ID: <~a>" id) text))
    (assert-true (search "Content-Type: multipart/related;" text))
    (assert-true (search "Content-Type: image/png" text))
    (assert-true (search "Content-Disposition: inline; filename=logo.png" text))
    ;; related sits inside alternative, after the plain text.
    (assert-true (< (search "multipart/alternative" text)
                    (search "text/plain" text)
                    (search "multipart/related" text)))))

(define-test inline-parts-need-html ()
  (let ((message (simple :text "Plain")))
    (email:add-inline message "x" :filename "a.txt")
    (assert-error 'email:message-invalid (written message))))

(define-test boundaries-are-balanced ()
  (let* ((message (simple :text "Plain" :html "<p>Rich</p>"))
         (text (progn (email:add-attachment message "x" :filename "x.txt")
                      (written message))))
    (dolist (line (lines text))
      (when (search "boundary=" line)
        (let* ((start (+ (search "boundary=\"" line) 10))
               (boundary (subseq line start (position #\" line :start start))))
          (assert-true (search (format nil "~%--~a~%" boundary) text) boundary)
          (assert-true (search (format nil "~%--~a--~%" boundary) text) boundary))))))

(define-test message-ids ()
  (let ((message (simple :text "Hi")))
    (assert-false (email:message-id message))
    (let ((text (written message)))
      (assert-true (search (format nil "Message-ID: <~a>" (email:message-id message)) text))
      (assert-true (search "@example.com" (email:message-id message)))
      ;; Written twice, the message keeps its ID.
      (assert-true (search (email:message-id message) (written message)))))
  (assert-equal "given@example.com"
                (email:message-id (simple :message-id "<given@example.com>" :text "Hi"))))

(define-test extra-headers ()
  (let ((text (written (simple :text "Hi"
                               :headers '(("List-Unsubscribe" . "<https://example.com/u>")
                                          ("In-Reply-To" . "<abc@example.com>"))))))
    (assert-true (search "List-Unsubscribe: <https://example.com/u>" text))
    (assert-true (search "In-Reply-To: <abc@example.com>" text))))

(define-test managed-headers-are-refused ()
  (dolist (name '("Bcc" "to" "Content-Type" "Message-ID"))
    (assert-error 'email:header-invalid (simple :headers (list (cons name "x"))) name)))

(define-test injection-is-refused ()
  (assert-error 'email:header-invalid
                (simple :subject (format nil "Hi~c~cBcc: evil@x.test" #\Return #\Newline)))
  (assert-error 'email:header-invalid
                (simple :headers (list (cons "X-Note" (format nil "a~%Bcc: evil@x.test")))))
  (assert-error 'email:header-invalid
                (email:add-attachment (simple :text "x") "x"
                                      :filename (format nil "a.txt~%Bcc: evil@x.test"))))

(define-test a-message-needs-a-sender ()
  (assert-error 'email:message-invalid
                (written (email:make-message :to "a@example.com" :text "Hi")))
  (assert-error 'email:message-invalid
                (email:envelope-sender (email:make-message :to "a@example.com"))))

(define-test octets-are-utf-8 ()
  (let ((octets (email:message-octets (simple :subject "件名" :text "x")
                                      :policy email:*smtputf8-policy*)))
    (assert-typep '(vector (unsigned-byte 8)) octets)
    (assert-true (search "件名" (babel:octets-to-string octets :encoding :utf-8)))))
