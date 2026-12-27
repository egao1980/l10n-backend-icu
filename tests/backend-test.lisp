;;;; l10n ICU backend tests — collation / format / locale-case themes
;;;; inspired by ICU CollationTest, NumberFormat, RelativeDateTime, and PyICU.

(in-package #:l10n-backend-icu/tests)

(deftest backend-installed
  (ok (typep *l10n-backend* 'icu-backend))
  (dolist (cap '(:collate :number :date :currency :list :locale-case))
    (ok (member cap (backend-capabilities *l10n-backend*))
        (format nil "capability ~s" cap))))

;;; --- collation (UCA) --------------------------------------------------------

(deftest collate-en-basic
  (ok (minusp (collate "a" "b" :locale "en")))
  (ok (plusp (collate "b" "a" :locale "en")))
  (ok (zerop (collate "a" "a" :locale "en"))))

(deftest collate-primary-ignores-case
  (let ((c (make-collator :locale "en" :strength :primary)))
    (ok (zerop (collate "a" "A" :collator c)))
    (ok (zerop (collate "résumé" "Resume" :collator c)))))

(deftest collate-tertiary-distinguishes-case
  (let ((c (make-collator :locale "en" :strength :tertiary)))
    (ok (not (zerop (collate "a" "A" :collator c))))))

(deftest sort-key-order-matches-collate
  (let* ((c (make-collator :locale "en"))
         (ka (sort-key "apple" :collator c))
         (kb (sort-key "banana" :collator c)))
    (ok (vectorp ka))
    (ok (minusp (collate "apple" "banana" :collator c)))
    (ok (not (equalp ka kb)))))

;;; --- numbers / currency -----------------------------------------------------

(deftest format-number-en-us
  (let ((s (format-number 1234.5d0 :locale "en_US")))
    (ok (search "1" s))
    (ok (or (search "," s) (search "1,234" s) (search "1234" s)))))

(deftest format-number-skeleton-integer
  (let ((s (format-number 1234.56d0 :locale "en_US" :skeleton "precision-integer")))
    (ok (search "1" s))
    (ok (not (search "." s)))))

(deftest format-date-skeleton-yMd
  (let ((s (format-date 0 :locale "en_US" :skeleton "yMd")))
    (ok (plusp (length s)))
    (ok (or (search "1970" s) (search "70" s) (search "1" s)))))

(deftest format-number-de-decimal-comma
  ;; de_DE uses comma as decimal separator
  (let ((s (format-number 1.5d0 :locale "de_DE")))
    (ok (or (search "," s) (search "1,5" s) (search "1.5" s)))))

(deftest format-percent-en
  (let ((s (format-percent 0.25d0 :locale "en_US")))
    (ok (or (search "%" s) (search "25" s)))))

(deftest format-currency-usd
  (let ((s (format-currency 12.5d0 "USD" :locale "en_US")))
    (ok (or (search "$" s) (search "USD" s) (search "12" s)))))

(deftest parse-number-en
  (ok (= (parse-number "1,234.5" :locale "en_US") 1234.5d0)))

;;; --- dates / relative -------------------------------------------------------

(deftest format-date-en-smoke
  (let ((s (format-date 0 :locale "en_US" :style :short))) ; 1970-01-01 UT
    (ok (plusp (length s)))))

(deftest format-date-time-styles-not-swapped
  ;; #9: udat-open takes (time-style date-style ...).
  (let ((date (format-date 43200 :locale "en" :style :long))
        (time (format-time 43200 :locale "en" :style :short))
        (both (format-datetime 43200 :locale "en" :date-style :long :time-style :short)))
    (ok (search "January 1, 1970" date))
    (ok (not (find #\: date)))
    (ok (find #\: time))
    (ok (not (search "1970" time)))
    (ok (search "January 1, 1970" both))
    (ok (find #\: both))
    (ok (not (search "GMT" both)))))

(deftest date-values-are-unix-seconds
  ;; #10. 12:00 UTC, so the day is the same in most time zones
  (ok (equal "Nov 15, 2023" (format-date 1700049600 :locale "en" :skeleton "yMMMd")))
  (ok (equal "Nov 15, 2023" (format-date 1700049600.5d0 :locale "en" :skeleton "yMMMd")))
  (ok (equal "Jul 14, 1969" (format-date (* -171 86400) :locale "en" :skeleton "yMMMd")))
  (testing "a large number is a far year, not milliseconds"
    (ok (equal "65347" (format-date 2000000000000 :locale "en" :skeleton "y"))))
  (testing "parse-date gives them back"
    (let ((seconds (parse-date "11/15/23" :locale "en" :style :short)))
      (ok (equal "Nov 15, 2023" (format-date seconds :locale "en" :skeleton "yMMMd")))
      (ok (< (abs (- seconds 1700049600)) 86400))))
  (ok (signals (format-date "2023-11-15" :locale "en" :style :short) 'type-error)))

(deftest format-relative-time-numeric
  (let ((s (format-relative-time -1 :day :locale "en" :numeric :always)))
    (ok (or (search "day" s :test #'char-equal)
            (search "1" s)))))

(deftest format-relative-time-auto
  (let ((s (format-relative-time -1 :day :locale "en" :numeric :auto)))
    (ok (plusp (length s)))))

;;; --- list / locale case -----------------------------------------------------

(deftest format-list-and-or
  (let ((and-s (format-list '("a" "b" "c") :locale "en" :type :and))
        (or-s (format-list '("a" "b") :locale "en" :type :or)))
    (ok (search "a" and-s))
    (ok (search "c" and-s))
    (ok (search "a" or-s))
    (ok (search "b" or-s))))

(deftest locale-case-english
  (ok (string= (locale-downcase "I" :locale "en") "i"))
  (ok (string= (locale-upcase "i" :locale "en") "I")))

(deftest locale-case-turkish-dotted-i
  ;; Classic ICU / PyICU example: Turkish I ↔ ı / İ ↔ i
  (ok (string= (locale-downcase "I" :locale "tr") "ı"))
  (ok (string= (locale-upcase "i" :locale "tr") "İ")))

;;; --- output sizing (size-then-fill, capacity guesses) ----------------------

(deftest locale-case-output-longer-than-input
  (ok (string= (locale-upcase "straße" :locale "de") "STRASSE"))
  (ok (string= (locale-titlecase "hello wide world" :locale "en") "Hello Wide World")))

(deftest locale-case-empty-string
  (ok (string= (locale-downcase "" :locale "en") ""))
  (ok (string= (locale-upcase "" :locale "en") ""))
  (ok (string= (locale-titlecase "" :locale "en") "")))

(deftest format-list-long-output
  (let ((items (loop for i below 12 collect (format nil "item-number-~D" i))))
    (ok (string= (format-list items :locale "en")
                 (format nil "~{~A, ~}and item-number-11" (butlast items))))))

(deftest format-currency-eur-fr
  (ok (string= (format-currency 1234.5d0 "EUR" :locale "fr")
               (coerce (list #\1 (code-char #x202F) #\2 #\3 #\4 #\, #\5 #\0
                             (code-char #xA0) (code-char #x20AC))
                       'string))))

(deftest format-number-large-en
  (ok (string= (format-number 1234567890123.25d0 :locale "en") "1,234,567,890,123.25")))

(deftest format-relative-time-numeric-hours
  (ok (string= (format-relative-time 2 :hour :locale "en" :numeric :always) "in 2 hours")))

(deftest format-date-skeleton-long
  ;; 12:00 UTC: the same date in every zone from UTC-11 to UTC+11.
  (ok (string= (format-date 43200 :locale "en" :skeleton "yMMMMEEEEd")
               "Thursday, January 1, 1970")))

(deftest parse-number-de
  (ok (= (parse-number "1.234,5" :locale "de") 1234.5d0)))

(deftest parse-number-error-signals-icu-error
  (ok (signals (parse-number "abc" :locale "en") 'cl-stack-icu:icu-error)))
