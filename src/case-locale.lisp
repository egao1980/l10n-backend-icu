(in-package #:l10n-backend-icu)

(defmethod backend-locale-downcase ((backend icu-backend) string &key locale)
  (declare (ignore backend))
  (let ((loc (%locale-string locale)))
    (cl-stack-icu:with-uchars (src src-len string)
      (cl-stack-icu:call-with-uchar-output
       (lambda (dest capacity err)
         (cl-stack-icu:u-str-to-lower dest capacity src src-len loc err))
       "u-str-to-lower" src-len))))

(defmethod backend-locale-upcase ((backend icu-backend) string &key locale)
  (declare (ignore backend))
  (let ((loc (%locale-string locale)))
    (cl-stack-icu:with-uchars (src src-len string)
      (cl-stack-icu:call-with-uchar-output
       (lambda (dest capacity err)
         (cl-stack-icu:u-str-to-upper dest capacity src src-len loc err))
       "u-str-to-upper" src-len))))

(defmethod backend-locale-titlecase ((backend icu-backend) string &key locale)
  (declare (ignore backend))
  (let ((loc (%locale-string locale)))
    (cl-stack-icu:with-uchars (src src-len string)
      (cl-stack-icu:call-with-uchar-output
       (lambda (dest capacity err)
         (cl-stack-icu:u-str-to-title dest capacity src src-len (null-pointer) loc err))
       "u-str-to-title" src-len))))
