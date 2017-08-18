(declare (unit util))

(require-extension list-utils)

(define (word-or word1 word2)
  (cons (bitwise-ior (car word1) (car word2))
	(bitwise-ior (cdr word1) (cdr word2))))
	     
(define (in item list)
  (ormap (lambda (x) (equal? item x)) list))
