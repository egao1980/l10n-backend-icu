(in-package #:l10n-backend-icu)

(defun %number-style (style)
  (foreign-enum-value 'cl-stack-icu:u-number-format-style
                      (ecase (or style :decimal)
                        (:decimal :decimal)
                        (:percent :percent)
                        (:scientific :scientific)
                        (:currency :currency)
                        (:currency-iso :currency-iso)
                        (:currency-plural :currency-plural)
                        (:currency-accounting :currency-accounting)
                        (:cash-currency :cash-currency)
                        (:currency-standard :currency-standard)
                        (:default :default))))

(defun %date-style (style)
  (foreign-enum-value 'cl-stack-icu:u-date-format-style
                      (ecase (or style :short)
                        (:full :full)
                        (:long :long)
                        (:medium :medium)
                        (:short :short)
                        (:default :default)
                        (:none :none))))

(defun %format-double (style value locale)
  (let ((value (float value 1d0))
        (fmt (cl-stack-icu:with-icu-error (err "unum-open")
               (cl-stack-icu:unum-open (%number-style style)
                                       (null-pointer) 0
                                       (%locale-string locale)
                                       (null-pointer) err))))
    (unwind-protect
         (cl-stack-icu:call-with-uchar-output
          (lambda (buf capacity err)
            (cl-stack-icu:unum-format-double fmt value buf capacity (null-pointer) err))
          "unum-format-double" +output-guess+)
      (cl-stack-icu:unum-close fmt))))

(defun %format-double-skeleton (skeleton value locale)
  "ICU NumberFormatter skeleton (unumf_openForSkeletonAndLocale)."
  (cl-stack-icu:with-uchars (sk sk-len (string skeleton))
    (let ((fmt (cl-stack-icu:with-icu-error (err "unumf-open-for-skeleton-and-locale")
                 (cl-stack-icu:unumf-open-for-skeleton-and-locale
                  sk sk-len (%locale-string locale) err))))
      (unwind-protect
           (let ((ures (cl-stack-icu:with-icu-error (err "unumf-open-result")
                         (cl-stack-icu:unumf-open-result err))))
             (unwind-protect
                  (progn
                    (cl-stack-icu:with-icu-error (err "unumf-format-double")
                      (cl-stack-icu:unumf-format-double fmt (float value 1d0) ures err))
                    (let ((ufv (cl-stack-icu:with-icu-error (err "unumf-result-as-value")
                                 (cl-stack-icu:unumf-result-as-value ures err))))
                      (with-foreign-object (len :int32)
                        (let ((ptr (cl-stack-icu:with-icu-error (err "ufmtval-get-string")
                                     (cl-stack-icu:ufmtval-get-string ufv len err))))
                          (cl-stack-icu:u-chars-to-lisp ptr (mem-ref len :int32))))))
               (cl-stack-icu:unumf-close-result ures)))
        (cl-stack-icu:unumf-close fmt)))))

(defun %pattern-for-skeleton (skeleton locale)
  (cl-stack-icu:with-uchars (sk sk-len (string skeleton))
    (let ((dtpg (cl-stack-icu:with-icu-error (err "udatpg-open")
                  (cl-stack-icu:udatpg-open (%locale-string locale) err))))
      (unwind-protect
           (cl-stack-icu:call-with-uchar-output
            (lambda (buf capacity err)
              (cl-stack-icu:udatpg-get-best-pattern dtpg sk sk-len buf capacity err))
            "udatpg-get-best-pattern" +output-guess+)
        (cl-stack-icu:udatpg-close dtpg)))))

(defun %format-date-pattern (value locale pattern)
  (cl-stack-icu:with-uchars (pat pat-len pattern)
    (let ((pat-style (foreign-enum-value 'cl-stack-icu:u-date-format-style :pattern)))
      (%format-udat value locale pat-style pat-style pat pat-len))))

(defun %format-date-skeleton (value locale skeleton)
  (%format-date-pattern value locale (%pattern-for-skeleton skeleton locale)))

(defmethod backend-format-number ((backend icu-backend) value &key locale style skeleton options)
  (declare (ignore backend options))
  (if (and skeleton (plusp (length (string skeleton))))
      (%format-double-skeleton skeleton value locale)
      (%format-double (or style :decimal) value locale)))

(defmethod backend-format-percent ((backend icu-backend) value &key locale skeleton options)
  (declare (ignore backend options))
  (if (and skeleton (plusp (length (string skeleton))))
      (%format-double-skeleton skeleton value locale)
      (%format-double :percent value locale)))

(defmethod backend-format-currency ((backend icu-backend) value currency &key locale skeleton options)
  (declare (ignore backend options))
  (cond
    ((and skeleton (plusp (length (string skeleton))))
     (%format-double-skeleton skeleton value locale))
    (t
     (let ((value (float value 1d0))
           (fmt (cl-stack-icu:with-icu-error (err "unum-open")
                  (cl-stack-icu:unum-open (%number-style :currency)
                                          (null-pointer) 0
                                          (%locale-string locale)
                                          (null-pointer) err))))
       (unwind-protect
            (cl-stack-icu:with-uchars (cur cur-len (string currency))
              (declare (ignore cur-len))
              (cl-stack-icu:call-with-uchar-output
               (lambda (buf capacity err)
                 (cl-stack-icu:unum-format-double-currency
                  fmt value cur buf capacity (null-pointer) err))
               "unum-format-double-currency" +output-guess+))
         (cl-stack-icu:unum-close fmt))))))

(defun %udate-ms (value)
  "The UDate (milliseconds) for VALUE, Unix time in seconds."
  (check-type value real)
  (* (float value 1d0) 1000d0))

(defun %format-udat (value locale time-style date-style &optional (pattern (null-pointer)) (pattern-length 0))
  "Open a UDateFormat with the style enums (and PATTERN), format VALUE, close it."
  (let ((ms (%udate-ms value))
        (fmt (cl-stack-icu:with-icu-error (err "udat-open")
               (cl-stack-icu:udat-open time-style date-style
                                       (%locale-string locale)
                                       (null-pointer) -1
                                       pattern pattern-length err))))
    (unwind-protect
         (cl-stack-icu:call-with-uchar-output
          (lambda (buf capacity err)
            (cl-stack-icu:udat-format fmt ms buf capacity (null-pointer) err))
          "udat-format" +output-guess+)
      (cl-stack-icu:udat-close fmt))))

(defmethod backend-format-date ((backend icu-backend) value &key locale style skeleton options)
  (declare (ignore backend options))
  (if (and skeleton (plusp (length (string skeleton))))
      (%format-date-skeleton value locale skeleton)
      (%format-udat value locale
                    (foreign-enum-value 'cl-stack-icu:u-date-format-style :none)
                    (%date-style style))))

(defmethod backend-format-time ((backend icu-backend) value &key locale style skeleton options)
  (declare (ignore backend options))
  (if (and skeleton (plusp (length (string skeleton))))
      (%format-date-skeleton value locale skeleton)
      (%format-udat value locale
                    (%date-style style)
                    (foreign-enum-value 'cl-stack-icu:u-date-format-style :none))))

(defmethod backend-format-datetime ((backend icu-backend) value &key locale date-style time-style
                                                                  skeleton options)
  (declare (ignore backend options))
  (if (and skeleton (plusp (length (string skeleton))))
      (%format-date-skeleton value locale skeleton)
      (%format-udat value locale (%date-style time-style) (%date-style date-style))))

(defmethod backend-format-relative-time ((backend icu-backend) value unit &key locale numeric options)
  (declare (ignore backend))
  (let* ((style (getf options :style :long))
         (style-e (cffi:foreign-enum-value
                   'cl-stack-icu:u-date-relative-date-time-formatter-style
                   (ecase (or style :long)
                     (:long :long) (:short :short) (:narrow :narrow))))
         (unit-e (cffi:foreign-enum-value
                  'cl-stack-icu:u-relative-date-time-unit
                  (ecase unit
                    (:year :year) (:quarter :quarter) (:month :month) (:week :week)
                    (:day :day) (:hour :hour) (:minute :minute) (:second :second))))
         (offset (float value 1d0))
         (numeric-p (ecase (or numeric :auto)
                      (:auto nil)
                      (:always t)))
         (fmt (cl-stack-icu:with-icu-error (err "ureldatefmt-open")
                (cl-stack-icu:ureldatefmt-open
                 (%locale-string locale)
                 (null-pointer)
                 style-e
                 cl-stack-icu:+udispctx-capitalization-none+
                 err))))
    (unwind-protect
         (cl-stack-icu:call-with-uchar-output
          (lambda (buf capacity err)
            (if numeric-p
                (cl-stack-icu:ureldatefmt-format-numeric fmt offset unit-e buf capacity err)
                (cl-stack-icu:ureldatefmt-format fmt offset unit-e buf capacity err)))
          "ureldatefmt-format" +output-guess+)
      (cl-stack-icu:ureldatefmt-close fmt))))

(defmethod backend-format-list ((backend icu-backend) items &key locale type width options)
  (declare (ignore backend options))
  (let* ((type-e (foreign-enum-value 'cl-stack-icu:u-list-formatter-type
                                     (ecase (or type :and)
                                       (:and :and) (:or :or) (:units :units))))
         (width-e (foreign-enum-value 'cl-stack-icu:u-list-formatter-width
                                      (ecase (or width :wide)
                                        (:wide :wide) (:short :short) (:narrow :narrow))))
         (strings (mapcar #'string items))
         (count (length strings))
         (fmt (cl-stack-icu:with-icu-error (err "ulistfmt-open")
                (cl-stack-icu:ulistfmt-open-for-type (%locale-string locale) type-e width-e err))))
    (unwind-protect
         (let ((ptrs (cffi:foreign-alloc :pointer :count count :initial-element (null-pointer)))
               (lens (cffi:foreign-alloc :int32 :count count)))
           (unwind-protect
                (progn
                  (loop for s in strings for i from 0
                        do (multiple-value-bind (p n) (cl-stack-icu:foreign-uchars s)
                             (setf (mem-aref ptrs :pointer i) p
                                   (mem-aref lens :int32 i) n)))
                  (cl-stack-icu:call-with-uchar-output
                   (lambda (buf capacity err)
                     (cl-stack-icu:ulistfmt-format fmt ptrs lens count buf capacity err))
                   "ulistfmt-format" +output-guess+))
             (dotimes (i count)
               (foreign-free (mem-aref ptrs :pointer i)))
             (cffi:foreign-free ptrs)
             (cffi:foreign-free lens)))
      (cl-stack-icu:ulistfmt-close fmt))))

(defmethod backend-parse-number ((backend icu-backend) string &key locale style options)
  (declare (ignore backend options))
  (let ((fmt (cl-stack-icu:with-icu-error (err "unum-open")
               (cl-stack-icu:unum-open (%number-style (or style :decimal))
                                       (null-pointer) 0
                                       (%locale-string locale)
                                       (null-pointer) err))))
    (unwind-protect
         (cl-stack-icu:with-uchars (src src-len string)
           (declare (ignore src-len))
           (cl-stack-icu:with-icu-error (err "unum-parse-double")
             (cl-stack-icu:unum-parse-double fmt src -1 (null-pointer) err)))
      (cl-stack-icu:unum-close fmt))))

(defmethod backend-parse-date ((backend icu-backend) string &key locale style skeleton options)
  (declare (ignore backend skeleton options))
  (let ((fmt (cl-stack-icu:with-icu-error (err "udat-open")
               ;; a date alone, as BACKEND-FORMAT-DATE writes it
               (cl-stack-icu:udat-open (foreign-enum-value 'cl-stack-icu:u-date-format-style :none)
                                       (%date-style style)
                                       (%locale-string locale)
                                       (null-pointer) -1 (null-pointer) 0 err))))
    (unwind-protect
         (cl-stack-icu:with-uchars (src src-len string)
           (/ (cl-stack-icu:with-icu-error (err "udat-parse")
                (cl-stack-icu:udat-parse fmt src src-len (null-pointer) err))
              1000d0))
      (cl-stack-icu:udat-close fmt))))
