; SPDX-FileCopyrightText: 2026 Peter McGoron
;
; SPDX-License-Identifier: MIT

(define-library (srfi 281 ieee-binary64)
  (cond-expand
    ((library (rnrs bytevectors))
     (import (rnrs bytevectors))
     (export bytevector-ieee-double-set!
             (rename bytevector-ieee-double-set! bytevector-ieee-binary64-set!)
             bytevector-ieee-double-ref
             (rename bytevector-ieee-double-ref bytevector-ieee-binary64-ref)
             bytevector-ieee-double-native-set!
             (rename bytevector-ieee-double-native-set! bytevector-ieee-binary64-native-set!)
             bytevector-ieee-double-native-ref
             (rename bytevector-ieee-double-native-ref bytevector-ieee-binary64-native-ref)))
     (else
       (import (scheme base)
               (scheme inexact)
               (only (srfi 281 base)
                     endianness?
                     native-endianness
                     bytevector-fill!)
               (srfi 143)
               (srfi 281 internal-flonum)
               (srfi 281 u64))
       (export bytevector-ieee-binary64-set!
               (rename bytevector-ieee-binary64-set!
                       bytevector-ieee-single-set!)
               bytevector-ieee-binary64-ref
               (rename bytevector-ieee-binary64-ref
                       bytevector-ieee-single-ref)
               bytevector-ieee-binary64-native-set!
               (rename bytevector-ieee-binary64-native-set!
                       bytevector-ieee-single-native-set!)
               bytevector-ieee-binary64-native-ref
               (rename bytevector-ieee-binary64-native-ref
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
       (include "ieee-binary64.scm"))))