(defpackage #:almighty-toki/t/suite
  (:use #:cl)
  (:export #:with-test-time))

(in-package #:almighty-toki/t/suite)

(defstruct test-clock timestamp)

(defmethod almighty-toki/local-time:clock-now ((clock test-clock))
  (test-clock-timestamp clock))

(defmethod almighty-toki/local-time:clock-today ((clock test-clock))
  (let ((ts (almighty-toki/local-time:clone-timestamp (test-clock-timestamp clock))))
    (setf (almighty-toki/local-time:sec-of ts) 0
          (almighty-toki/local-time:nsec-of ts) 0)
    ts))

(defmacro with-test-time ((ts) &body body)
  "Bind almighty-toki/local-time:*clock* to a frozen test clock at TS."
  `(let ((almighty-toki/local-time:*clock* (make-test-clock :timestamp ,ts)))
     ,@body))
