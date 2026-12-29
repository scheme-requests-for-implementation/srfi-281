(define (infinite-set! bv sign k endianness)
  (if sign
      (bytevector-u16-set! bv k #xFC00 endianness)
      (bytevector-u16-set! bv k #x7C00 endianness)))

(define (zero-set! bv sign k endianness)
  (if sign
      (bytevector-u16-set! bv k #x8000 endianness)
      (bytevector-u16-set! bv k 0 endianness)))

(define (collect-byte list)
  (do ((i 0 (fx+ i 1))
       (byte 0 (fxior byte
                      (fxarithmetic-shift-left
                       (car list)
                       i)))
       (list list (cdr list)))
      ((or (fx=? i 8) (null? list))
       (values list byte))))

(define (bits->bytevector bits)
  (let*-values (((bits b1) (collect-byte bits))
                ((bits b2) (collect-byte bits)))
    (bytevector b2 b1)))

(define (finite-set! bv sign bits exponent k endianness)
  (let ((scratch (bits->bytevector bits)))
    (bytevector-u8-set! scratch
                        0
                        (fxior (fxarithmetic-shift-left
                                (if sign 1 0)
                                7)
                               (fxarithmetic-shift-left
                                exponent
                                2)
                               (fxand
                                (bytevector-u8-ref scratch 0)
                                #x3)))
    (case endianness
      ((big) (bytevector-copy! bv k scratch))
      ((little)
       (bytevector-u8-set! bv (+ k 1) (bytevector-u8-ref scratch 0))
       (bytevector-u8-set! bv k (bytevector-u8-ref scratch 1))))))

(define (bytevector-ieee-binary16-native-set! bv k x)
  (bytevector-ieee-binary16-set! bv k x (native-endianness)))

(define (bytevector-ieee-binary16-set! bv k x endianness)
  (unless (bytevector? bv)
    (error "not a bytevector" bv))
  (unless (exact-integer? k)
    (error "not an exact integer" k))
  (unless (and (not (negative? k))
               (< (+ k 1) (bytevector-length bv)))
    (error "invalid index" k))
  (unless (real? x)
    (error "not a real number" x))
  (unless (endianness? endianness)
    (error "not an endianness" endianness))
  (let ((x (inexact x)))
    (cond
      ((infinite? x) (infinite-set! bv (sign-negative? x) k endianness))
      ((zero? x) (zero-set! bv (sign-negative? x) k endianness))
      ((nan? x) (bytevector-u16-set! bv k #x7C01 endianness))
      (else
       (let*-values (((sign bits actual-exponent)
                      (convert-to-representation x -14 11))
                     ((exponent) (fx+ actual-exponent 15)))
         (cond
           ((null? bits)
            (zero-set! bv sign k endianness))
           ((fx>? actual-exponent 31)
            (infinite-set! bv sign k endianness))
           (else
            (finite-set! bv
                         sign
                         bits
                         exponent
                         k
                         endianness))))))))

(define (normalize-to-big-endian bv k endianness)
  (case endianness
    ((big) (values (bytevector-u8-ref bv k)
                   (bytevector-u8-ref bv (+ k 1))))
    ((little) (values (bytevector-u8-ref bv (+ k 1))
                      (bytevector-u8-ref bv k)))))

(define (bytevector-ieee-binary16-native-ref bv k)
  (bytevector-ieee-binary16-ref bv k (native-endianness)))

(define (bytevector-ieee-binary16-ref bv k endianness)
  (unless (bytevector? bv)
    (error "not a bytevector" bv))
  (unless (exact-integer? k)
    (error "not an exact integer" k))
  (unless (and (not (negative? k))
               (< (+ k 1) (bytevector-length bv)))
    (error "not a valid index" k))
  (unless (endianness? endianness)
    (error "invalid endianness" endianness))
  (let*-values (((b1 b2)
                 (normalize-to-big-endian bv k endianness))
                ((sign?) (fx=? (fxarithmetic-shift-right b1 7) 1))
                ((exponent) (fxand
                             (fxarithmetic-shift-right b1 2)
                             #x1F))
                ((zero?)
                 (and (fxzero? b2)
                      (fxzero? (fxand b1 #x3)))))
    (cond
      ((fx=? exponent #x1F)
       (if zero?
           (case sign?
             ((#t) -inf.0)
             ((#f) +inf.0))
           +nan.0))
      ((fxzero? exponent)
       (if zero?
           (case sign?
             ((#t) -0.0)
             ((#f) +0.0))
           (* (if sign? -1 +1)
              (+ (bits->flonum b2 -24)
                 (bits->flonum (fxand b1 #x3) -16)))))
      (else
       (let ((exponent (fx- exponent 15)))
         (* (if sign? -1 +1)
            (+ (bits->flonum b2 (fx- exponent 10))
               (bits->flonum (fxand b1 #x3) (fx- exponent 2))
               (expt 2.0 exponent))))))))
