(define-library (srfi 281 binary16)
  (import (scheme base)
          (scheme inexact)
          (scheme write)
          (only (srfi 281 base)
                endianness?
                native-endianness
                bytevector-fill!)
          (srfi 143)
          (srfi 281 internal-flonum)
          (srfi 281 u16))
  (export bytevector-binary16-set!
          bytevector-binary16-ref
          bytevector-binary16-native-set!
          bytevector-binary16-native-ref)
  (include "binary16.scm"))
