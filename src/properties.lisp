(defpackage #:almighty-toki/properties
  (:use #:cl)
  (:import-from #:almighty-toki/creation
                #:ensure-toki
                #:resolve-tz)
  (:import-from #:almighty-toki/local-time
                #:now
                #:timestamp-year
                #:timestamp-month
                #:timestamp-day
                #:timestamp-hour
                #:timestamp-day-of-week
                #:timestamp-subtimezone
                #:timestamp-to-unix
                #:unix-to-timestamp
                #:timestamp-whole-year-difference
                #:days-in-month
                #:*default-timezone*
                #:+utc-zone+)
  (:export #:quarter
           #:day-of-year
           #:week-of-month
           #:week-of-year
           #:days-in-month-of
           #:age
           #:offset-seconds
           #:dst?
           #:average))

(in-package #:almighty-toki/properties)

(defun quarter (ts &key timezone)
  "Return which quarter of the year TS falls in (1-4)."
  (let ((tz (if timezone (resolve-tz timezone) *default-timezone*)))
    (ceiling (timestamp-month ts :timezone tz) 3)))

(defun day-of-year (ts &key timezone)
  "Return the ordinal day of the year for TS (1-366)."
  (let* ((tz (if timezone (resolve-tz timezone) *default-timezone*))
         (month (timestamp-month ts :timezone tz))
         (day (timestamp-day ts :timezone tz))
         (year (timestamp-year ts :timezone tz)))
    (+ day
       (loop for m from 1 below month
             sum (days-in-month m year)))))

(defun week-of-month (ts &key timezone)
  "Return which week of the month TS falls in (1-6).
Week 1 contains day 1. A new week starts each Monday."
  (let* ((tz (if timezone (resolve-tz timezone) *default-timezone*))
         (day (timestamp-day ts :timezone tz))
         ;; Find what day of week the 1st is
         (first-of-month (almighty-toki/local-time:encode-timestamp
                          0 0 0 0 1 (timestamp-month ts :timezone tz)
                          (timestamp-year ts :timezone tz)
                          :timezone tz))
         (first-dow-lt (almighty-toki/local-time:timestamp-day-of-week first-of-month :timezone tz))
         (first-dow-iso (mod (1- first-dow-lt) 7)))
    (1+ (floor (+ day first-dow-iso -1) 7))))

(defun week-of-year (ts &key timezone)
  "Return the ISO week number for TS (1-53).
Uses ISO 8601 week numbering: week 1 contains the first Thursday of the year."
  (let* ((tz (if timezone (resolve-tz timezone) *default-timezone*))
         (year (timestamp-year ts :timezone tz))
         (doy (day-of-year ts :timezone tz))
         ;; Day of week: local-time 0=Sun, convert to ISO 1=Mon..7=Sun
         (dow-lt (timestamp-day-of-week ts :timezone tz))
         (dow-iso (if (zerop dow-lt) 7 dow-lt))
         ;; ISO week: the Thursday of the current week determines the week number
         ;; Thursday is day 4 in ISO numbering
         (thursday-doy (+ doy (- 4 dow-iso)))
         (week (ceiling thursday-doy 7)))
    (cond
      ((<= week 0) 52)  ; belongs to last week of previous year
      ((> week 52)
       ;; Check if it belongs to week 1 of next year
       (let* ((jan1-next (almighty-toki/local-time:encode-timestamp 0 0 0 0 1 1 (1+ year)
                                                      :timezone tz))
              (jan1-dow-lt (timestamp-day-of-week jan1-next :timezone tz))
              (jan1-dow-iso (if (zerop jan1-dow-lt) 7 jan1-dow-lt)))
         (if (<= jan1-dow-iso 4) 1 week)))
      (t week))))

(defun days-in-month-of (ts &key timezone)
  "Return the number of days in the month of TS."
  (let ((tz (if timezone (resolve-tz timezone) *default-timezone*)))
    (days-in-month (timestamp-month ts :timezone tz)
                   (timestamp-year ts :timezone tz))))

(defun age (birthdate &key timezone)
  "Return whole years from BIRTHDATE to now."
  (if timezone
      (let ((*default-timezone* (resolve-tz timezone)))
        (timestamp-whole-year-difference (now) birthdate))
      (timestamp-whole-year-difference (now) birthdate)))

(defun offset-seconds (ts &key timezone)
  "Return the UTC offset in seconds for TS in TIMEZONE."
  (let ((tz (if timezone (resolve-tz timezone) *default-timezone*)))
    (multiple-value-bind (offset daylight-p abbrev)
        (timestamp-subtimezone ts tz)
      (declare (ignore daylight-p abbrev))
      offset)))

(defun dst? (ts &key timezone)
  "Return T if Daylight Saving Time is active for TS in TIMEZONE."
  (let ((tz (if timezone (resolve-tz timezone) *default-timezone*)))
    (multiple-value-bind (offset daylight-p abbrev)
        (timestamp-subtimezone ts tz)
      (declare (ignore offset abbrev))
      daylight-p)))

(defun average (ts1 ts2)
  "Return the midpoint timestamp between TS1 and TS2."
  (let* ((unix1 (timestamp-to-unix ts1))
         (unix2 (timestamp-to-unix ts2))
         (mid (/ (+ unix1 unix2) 2)))
    (ensure-toki (unix-to-timestamp (truncate mid)))))
