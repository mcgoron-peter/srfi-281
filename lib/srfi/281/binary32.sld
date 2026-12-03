; SPDX-FileCopyrightText: 2026 Peter McGoron
;
; SPDX-License-Identifier: MIT

(define-library (srfi 281 binary32)
  (cond-expand
    ((library (rnrs bytevectors))
     (import (rnrs bytevectors))
     (export bytevector-ieee-single-set!
             (rename bytevector-ieee-single-set! bytevector-binary32-set!)
             bytevector-ieee-single-ref
             (rename bytevector-ieee-single-ref bytevector-binary32-ref)
             bytevector-ieee-single-native-set!
             (rename bytevector-ieee-single-native-set! bytevector-binary32-native-set!)
             bytevector-ieee-single-native-ref
             (rename bytevector-ieee-single-native-ref bytevector-binary32-native-ref)))
     (else
       (import (scheme base)
               (scheme inexact)
               (only (srfi 281 base)
                     endianness?
                     native-endianness
                     bytevector-fill!)
               (srfi 143)
               (srfi 281 internal-flonum)
               (srfi 281 u32))
       (export bytevector-binary32-set!
               (rename bytevector-binary32-set!
                       bytevector-ieee-single-set!)
               bytevector-binary32-ref
               (rename bytevector-binary32-ref
                       bytevector-ieee-single-ref)
               bytevector-binary32-native-set!
               (rename bytevector-binary32-native-set!
                       bytevector-ieee-single-native-set!)
               bytevector-binary32-native-ref
               (rename bytevector-binary32-native-ref
                       bytevector-ieee-single-native-ref))
       (cond-expand
         ((library (srfi 208))
          (import (srfi 208)))
         (else))
       (cond-expand
         ((library (srfi 160))
          (import (only (srfi 160) u8vector-reverse-copy!)))
         (else
          (begin
            (define (u8vector-reverse-copy! to at from)
              (do ((i (- (bytevector-length from) 1)
                      (- i 1))
                   (at at (+ at 1)))
                  ((negative? i))
                (bytevector-u8-set! to at (bytevector-u8-ref from i)))))))
       (include "binary32.scm"))))