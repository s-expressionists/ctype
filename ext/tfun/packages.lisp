(defpackage #:ctype.ext.tfun
  (:use #:cl #:ctype)
  (:shadowing-import-from #:ctype
                          #:CHAR-CODE-LIMIT
                          #:FIND-CLASS
                          #:MOST-NEGATIVE-FIXNUM
                          #:MOST-POSITIVE-FIXNUM
                          #:UPGRADED-ARRAY-ELEMENT-TYPE
                          #:UPGRADED-COMPLEX-PART-TYPE)
  (:export #:tfun #:define-tfun #:find-tfun)
  (:export #:derive-call #:derive-multiple-value-call))
