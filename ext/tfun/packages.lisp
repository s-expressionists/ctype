(defpackage #:ctype.ext.tfun
  (:use #:cl #:ctype)
  (:shadowing-import-from #:cl #:most-positive-fixnum #:most-negative-fixnum
                          #:upgraded-array-element-type
                          #:upgraded-complex-part-type #:find-class
                          #:char-code-limit)
  (:export #:tfun #:define-tfun #:find-tfun)
  (:export #:derive-call #:derive-multiple-value-call))
