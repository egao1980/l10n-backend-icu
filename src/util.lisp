(in-package #:l10n-backend-icu)

(defconstant +output-guess+ 64
  "UChars offered to an ICU call with string output on its first try; a longer
output costs a second call at the size ICU answered.")

(defun %locale-string (locale)
  (cond ((null locale) "")
        ((stringp locale) locale)
        (t (princ-to-string locale))))

(defun %strength-enum (strength)
  (foreign-enum-value 'cl-stack-icu:u-col-attribute-value
                      (ecase strength
                        (:primary :primary)
                        (:secondary :secondary)
                        (:tertiary :tertiary)
                        (:quaternary :quaternary)
                        (:identical :identical)
                        (:default :default-strength))))
