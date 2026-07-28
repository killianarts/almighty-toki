(defpackage #:almighty-toki/t/diff-human
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)
                    (#:suite #:almighty-toki/t/suite)))

(in-package #:almighty-toki/t/diff-human)

;;; --- Past (relative to now) ---

(define-test diff-just-now ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "just now"
                     (at:diff-for-humans (at:toki 2025 3 13 :hour 14 :minute 29 :second 45)))))

(define-test diff-minutes-ago ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "5 minutes ago"
                     (at:diff-for-humans (at:toki 2025 3 13 :hour 14 :minute 25)))))

(define-test diff-hours-ago ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "3 hours ago"
                     (at:diff-for-humans (at:toki 2025 3 13 :hour 11 :minute 30)))))

(define-test diff-days-ago ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 day ago"
                     (at:diff-for-humans (at:toki 2025 3 12 :hour 14 :minute 30)))))

(define-test diff-weeks-ago ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 week ago"
                     (at:diff-for-humans (at:toki 2025 3 6 :hour 14 :minute 30)))))

(define-test diff-months-ago ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 month ago"
                     (at:diff-for-humans (at:toki 2025 2 13)))))

(define-test diff-years-ago ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 year ago"
                     (at:diff-for-humans (at:toki 2024 3 13)))))

;;; --- Future (relative to now) ---

(define-test diff-in-minutes ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "in 5 minutes"
                     (at:diff-for-humans (at:toki 2025 3 13 :hour 14 :minute 35)))))

(define-test diff-in-days ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "in 1 day"
                     (at:diff-for-humans (at:toki 2025 3 14 :hour 14 :minute 30)))))

(define-test diff-in-years ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "in 1 year"
                     (at:diff-for-humans (at:toki 2026 3 13)))))

;;; --- Singular vs plural ---

(define-test diff-singular-day ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "1 day ago"
                     (at:diff-for-humans (at:toki 2025 3 12 :hour 14 :minute 30)))))

(define-test diff-plural-days ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "2 days ago"
                     (at:diff-for-humans (at:toki 2025 3 11 :hour 14 :minute 30)))))

;;; --- :other keyword ---

(define-test diff-other-before ()
  (assert-string= "3 days before"
                   (at:diff-for-humans (at:toki 2025 3 10)
                                       :other (at:toki 2025 3 13))))

(define-test diff-other-after ()
  (assert-string= "2 days after"
                   (at:diff-for-humans (at:toki 2025 3 15)
                                       :other (at:toki 2025 3 13))))

;;; --- :absolute t ---

(define-test diff-absolute ()
  (suite:with-test-time ((at:toki 2025 3 13 :hour 14 :minute 30))
    (assert-string= "3 days"
                     (at:diff-for-humans (at:toki 2025 3 10) :absolute t))))
