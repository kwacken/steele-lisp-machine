(declare (unit util))

(require-extension list-utils)
(import (chicken bitwise) (chicken string))

(define (word-or word1 word2)
  (cons (bitwise-ior (car word1) (car word2))
	(bitwise-ior (cdr word1) (cdr word2))))
	     
(define (word->string word)
  (conc (car word) ":" (cdr word)))

(define (in item list)
  (ormap (lambda (x) (equal? item x)) list))
