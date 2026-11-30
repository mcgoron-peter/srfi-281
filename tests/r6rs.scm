(define (test-r6rs-utf8->string)
  (test-equal "\xFFFD;λ" (r6rs:utf8->string #u8(#xFF #xCE #xBB))))

(define (test-r6rs-bytevector-copy!)
  (let ((b (u8-list->bytevector '(1 2 3 4 5 6 7 8))))
    (r6rs:bytevector-copy! b 0 b 3 4)
    (test-equal '(1 2 3 1 2 3 4 8) (bytevector->u8-list b))))

