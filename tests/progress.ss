(import (rename (test) (test run-test)))

(define (announce name)
  (printf "  ~a\n" name)
  (flush-output-port)
  name)

;; A generated call loses the test's location when an error has no source frame.
(define-syntax test
  (lambda (x)
    (syntax-case x ()
      [(_ name body ...)
       (let ([a (syntax->annotation x)] [call #'(run-test (announce name) body ...)])
         (if a (make-annotation call (annotation-source a) call) call))])))
