(define-library (srfi 281 ieee-binary16)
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
  (export bytevector-ieee-binary16-set!
          bytevector-ieee-binary16-ref
          bytevector-ieee-binary16-native-set!
          bytevector-ieee-binary16-native-ref)
  (include "ieee-binary16.scm"))
