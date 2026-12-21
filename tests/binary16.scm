(define (test-ieee-binary16)
  (test-group "binary16-set! and binary16-ref"
    (letrec-syntax ((test-endian
                     (syntax-rules ()
                       ((_ name expected input endianness)
                        (begin
                          (test-equal
                           (string-append name " set!")
                           expected
                           (let ((bv (make-bytevector 2)))
                             (bytevector-ieee-binary16-set! bv
                                                       0
                                                       input
                                                       endianness)
                             bv))
                          (test-assert
                           (string-append name " ref")
                           (= input
                              (bytevector-ieee-binary16-ref expected
                                                       0
                                                       endianness)))))))
                    (test
                     (syntax-rules ()
                       ((_ name expected input)
                        (begin
                          (test-endian name expected input 'big)
                          (test-endian name
                                       (bytevector-reverse expected)
                                       input
                                       'little))))))
      (test "1" #u8(#x3C 0) 1.0)
      (test "1.5" #u8(#x3E 0) 1.5)
      (test "1 + 2^-10" #u8(#x3C 1) 1.0009765625)
      (test "-1" #u8(#xBC 0) -1.0)
      (test "0.5" #u8(#x38 0) 0.5)
      (test "-0.5" #u8(#xB8 0) -0.5)
      (test "0" #u8(#x00 #x00) 0.0)
      (test "+inf.0" #u8(#x7C 0) +inf.0)
      (test "-inf.0" #u8(#xFC 0) -inf.0))
    (test-assert "NaN round tripping"
                 (let ((bv (make-bytevector 2)))
                   (bytevector-ieee-binary16-native-set! bv
                                                    0
                                                    +nan.0)
                   (nan? (bytevector-ieee-binary16-native-ref bv 0))))))

(define (test-ieee-binary16-native)
  (test-group "idempotency of binary16-native-set! and binary16-native-ref"
    (test-property
     (lambda (x)
       (let ((bv (make-bytevector 2))
             (bv2 (make-bytevector 2)))
         (bytevector-ieee-binary16-native-set! bv 0 x)
         (let ((read (bytevector-ieee-binary16-native-ref bv 0)))
           (bytevector-ieee-binary16-native-set!
            bv2
            0
            read)
           (equal? bv bv2))))
     (list (inexact-real-generator)))))

;;; Only test this when floats are binary16 or more precise

(define (test-ieee-binary16-subnormals)
  (test-group "binary16 subnormals"
    (letrec-syntax ((test
                     (syntax-rules ()
                       ((_ expected input)
                        (begin
                          (test-approximate
                           expected
                           (bytevector-ieee-binary16-ref input 0 'big)
                           0))))))
      (test 5.9604644775390625e-8 #u8(0 1))
      (test 1.1920928955078125e-7 #u8(0 2))
      (test 1.7881393432617188e-7 #u8(0 3))
      (test 0.000060975551605224609375 #u8(#x03 #xFF)))))
