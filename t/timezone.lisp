(defpackage #:almighty-toki/t/timezone
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/timezone)

;;; --- in-timezone ---

(define-test in-timezone-utc-to-tokyo ()
  (let* ((utc-ts (at:toki 2025 3 13 :hour 12 :timezone "UTC"))
         (tokyo-ts (at:in-timezone utc-ts "Asia/Tokyo"))
         (tz (local-time:find-timezone-by-location-name "Asia/Tokyo")))
    ;; Same instant
    (assert-true (local-time:timestamp= utc-ts tokyo-ts))
    ;; Different wall clock hour when decoded in Tokyo
    (assert-eql 21 (local-time:timestamp-hour tokyo-ts :timezone tz))))

(define-test in-timezone-returns-two-values ()
  (let ((ts (at:toki 2025 3 13 :hour 12 :timezone "UTC")))
    (multiple-value-bind (result-ts result-tz)
        (at:in-timezone ts "Asia/Tokyo")
      (assert-true (typep result-ts 'local-time:timestamp))
      (assert-true result-tz))))

(define-test in-timezone-accepts-timezone-object ()
  (let* ((ts (at:toki 2025 3 13 :hour 12 :timezone "UTC"))
         (result (at:in-timezone ts local-time:+utc-zone+)))
    (assert-true (local-time:timestamp= ts result))))

(define-test in-timezone-dst-winter-ny ()
  (let* ((ts (at:toki 2025 1 15 :hour 12 :timezone "UTC"))
         (ny-ts (at:in-timezone ts "America/New_York"))
         (tz (local-time:find-timezone-by-location-name "America/New_York")))
    ;; EST: UTC-5
    (assert-eql 7 (local-time:timestamp-hour ny-ts :timezone tz))))

(define-test in-timezone-dst-summer-ny ()
  (let* ((ts (at:toki 2025 7 15 :hour 12 :timezone "UTC"))
         (ny-ts (at:in-timezone ts "America/New_York"))
         (tz (local-time:find-timezone-by-location-name "America/New_York")))
    ;; EDT: UTC-4
    (assert-eql 8 (local-time:timestamp-hour ny-ts :timezone tz))))

(define-test in-timezone-invalid-zone ()
  (let ((ts (at:toki 2025 3 13 :timezone "UTC")))
    (assert-error 'error (at:in-timezone ts "Nonexistent/Zone"))))

(define-test in-timezone-returns-toki-type ()
  (let* ((ts (at:toki 2025 3 13 :timezone "UTC"))
         (result (at:in-timezone ts "Asia/Tokyo")))
    (assert-eql 'at:toki (type-of result))))

;;; --- with-timezone ---

(define-test with-timezone-binds-default ()
  (at:with-timezone ("Asia/Tokyo")
    (let ((tz local-time:*default-timezone*))
      (assert-true (typep tz 'local-time::timezone)))))

(define-test with-timezone-nesting ()
  (at:with-timezone ("Asia/Tokyo")
    (let ((outer-tz local-time:*default-timezone*))
      (at:with-timezone ("America/New_York")
        (let ((inner-tz local-time:*default-timezone*))
          ;; Inner should be different from outer
          (assert-false (eq outer-tz inner-tz)))))))

(define-test with-timezone-accepts-string ()
  (at:with-timezone ("UTC")
    (assert-true (eq local-time:+utc-zone+ local-time:*default-timezone*))))

(define-test with-timezone-accepts-object ()
  (at:with-timezone (local-time:+utc-zone+)
    (assert-true (eq local-time:+utc-zone+ local-time:*default-timezone*))))

(define-test with-timezone-affects-toki-creation ()
  (at:with-timezone ("Asia/Tokyo")
    (let* ((ts (at:toki 2025 3 13 :hour 14))
           (tz (local-time:find-timezone-by-location-name "Asia/Tokyo")))
      ;; The timestamp should be created in Tokyo timezone
      (assert-eql 14 (local-time:timestamp-hour ts :timezone tz)))))
