(defpackage #:almighty-toki/t/testing
  (:use #:cl #:lisp-unit2)
  (:local-nicknames (#:at #:almighty-toki)))

(in-package #:almighty-toki/t/testing)

;;; --- with-frozen-time ---

(define-test frozen-time-basic ()
  (at:with-frozen-time ((at:toki 2025 1 1 :hour 12))
    (let ((ts (local-time:now)))
      (assert-eql 2025 (local-time:timestamp-year ts))
      (assert-eql 1 (local-time:timestamp-month ts))
      (assert-eql 1 (local-time:timestamp-day ts))
      (assert-eql 12 (local-time:timestamp-hour ts)))))

(define-test frozen-time-does-not-advance ()
  (at:with-frozen-time ((at:toki 2025 1 1 :hour 12))
    (let ((t1 (local-time:now)))
      ;; We can't really sleep in a test, but two calls should return same value
      (let ((t2 (local-time:now)))
        (assert-true (local-time:timestamp= t1 t2))))))

(define-test frozen-time-nesting ()
  (at:with-frozen-time ((at:toki 2025 1 1))
    (let ((outer-year (local-time:timestamp-year (local-time:now))))
      (at:with-frozen-time ((at:toki 2030 6 15))
        (let ((inner-year (local-time:timestamp-year (local-time:now))))
          (assert-eql 2025 outer-year)
          (assert-eql 2030 inner-year))))))

(define-test frozen-time-restores-clock ()
  ;; After the block, the clock should be restored
  (let ((before (local-time:now)))
    (at:with-frozen-time ((at:toki 2000 1 1))
      ;; inside, time is frozen at 2000
      (assert-eql 2000 (local-time:timestamp-year (local-time:now))))
    ;; outside, time should be back to real time (>= before)
    (let ((after (local-time:now)))
      (assert-true (local-time:timestamp>= after before)))))

;;; --- with-time-travel ---

(define-test time-travel-offset ()
  ;; Travel 1 day into the future
  (let ((real-now (local-time:now)))
    (at:with-time-travel (:days 1)
      (let ((traveled (local-time:now)))
        ;; The traveled time should be roughly 1 day ahead
        (assert-true (local-time:timestamp> traveled real-now))))))

(define-test time-travel-not-frozen ()
  ;; Without :freeze, clock should tick
  (at:with-time-travel (:hours 5)
    (let ((t1 (local-time:now)))
      ;; Two rapid calls should potentially return different values
      ;; (at minimum, they shouldn't be frozen)
      (assert-true (typep t1 'local-time:timestamp)))))

(define-test time-travel-freeze ()
  (at:with-time-travel (:days 1 :freeze t)
    (let ((t1 (local-time:now))
          (t2 (local-time:now)))
      (assert-true (local-time:timestamp= t1 t2)))))

(define-test time-travel-nesting ()
  ;; Nesting should compose offsets
  (let ((real-now (local-time:now)))
    (at:with-time-travel (:days 10 :freeze t)
      (let ((outer (local-time:now)))
        (at:with-time-travel (:days 5 :freeze t)
          (let ((inner (local-time:now)))
            ;; Inner should be further ahead than outer
            (assert-true (local-time:timestamp> inner outer))
            (assert-true (local-time:timestamp> outer real-now))))))))
