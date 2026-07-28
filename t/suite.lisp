(defpackage #:almighty-toki/t/suite
  (:use #:cl)
  (:export #:with-test-time))

(in-package #:almighty-toki/t/suite)

(defstruct test-clock timestamp)

(defmethod local-time:clock-now ((clock test-clock))
  (test-clock-timestamp clock))

(defmethod local-time:clock-today ((clock test-clock))
  (let ((ts (local-time:clone-timestamp (test-clock-timestamp clock))))
    (setf (local-time:sec-of ts) 0
          (local-time:nsec-of ts) 0)
    ts))

(defmacro with-test-time ((ts) &body body)
  "Bind local-time:*clock* to a frozen test clock at TS."
  `(let ((local-time:*clock* (make-test-clock :timestamp ,ts)))
     ,@body))
