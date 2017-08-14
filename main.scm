(require-extension gochan)
(require-extension list-utils)

(declare (uses controllers))
(declare (uses registers))
(declare (uses interbus))
(define tick (gochan 0))
(define done (gochan 0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (word-or word1 word2)
  (cons (bitwise-ior (car word1) (car word2))
	(bitwise-ior (cdr word1) (cdr word2))))
	     
(define (in item list)
  (ormap (lambda (x) (equal? item x)) list))

(define evaler (thread-start! (lambda () (eval-controller))))
(define gcer (thread-start! (lambda () (gc-controller))))
(define gc-reger (thread-start! (lambda () (gc-registers))))
(define eval-reger (thread-start! (lambda () (eval-registers))))
(define interbuser (thread-start! (lambda () (interbus))))

(define task-names '(interbus eval-registers gc-registers gc-controller eval-controller))

(define (main)
  (let cycle ((x 1))
    (begin (for-each (lambda (x) (gochan-send tick #t)) task-names)
	   (for-each (lambda (x) (gochan-recv done))
		     (list evaler gcer gc-reger eval-reger interbuser))
	   (print x)
	   (cycle (+ x 1)))))

(main)
(print (cdar signals-to-send))

(wor
