(declare (unit interbus))
(declare (uses registers))
(declare (uses util))

(require-extension gochan)
(import (chicken string))
(require-extension test)

(define interbus-tick (gochan 0))
(define interbus-done (gochan 0))

;; A Bus is a (Word . Channel)
;; An InpSig is a signal that intentends to recv

;;;;;;;;;;;;;;;;;;;;;;;;;;;; INTERBUS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define init-interbus (list (cons 'E (cons (cons 0 0) (gochan 0)))
			    (cons 'G (cons (cons 0 0) (gochan 0)))
			    (cons 'SIGNALS (list (cons 'EA-LIT (gochan 1))
						 (cons 'ET-LIT (gochan 1))
						 (cons 'LIT (gochan 1))
						 (cons 'CONN-I (gochan 1))
						 (cons 'CONN-EA (gochan 1))
						 (cons 'CONN-ET (gochan 1))))))

;; INTERBUS HELPERS

;; update-bus : Bus x InpSig -> Word
;; Takes inputs, one for every signal, from the bus and "or"s them, returning the value
(define (update-bus bus read-signals)
  (foldl (lambda (x y) (word-or x (gochan-recv (cdr bus)))) (cons 0 0) read-signals))

(define test-channel-update-bus (gochan 2))
(gochan-send test-channel-update-bus (cons 1 0))
(gochan-send test-channel-update-bus (cons 0 2))

(test-group "update-bus"
	    (test (cons 0 0) (update-bus (cons (cons 0 0) (gochan 0)) '()))
	    (test (cons 1 2) (update-bus (cons (cons 0 0) test-channel-update-bus) '(test1 test2))))

;; lit-set : Word Bool Bool Pos-Int -> Word
;; Create a Word based on the given Word, Booleans, and Pos-Integer
(define (lit-set word et-lit ea-lit lit)
  (cond [(and ea-lit et-lit) (cons lit (* 2 lit))]
	[ea-lit (cons (car word) (* 2 lit))]
	[et-lit (cons lit (cdr word))]
	[else word]))

(test-group "lit-set"
	    (test (lit-set (cons 2 3) #f #f 2) (cons 2 3))
	    (test (lit-set (cons 2 0) #f #t 2) (cons 2 4))
	    (test (lit-set (cons 0 2) #t #f 2) (cons 2 2))
	    (test (lit-set (cons 1 1) #t #t 2) (cons 2 4)))

;; conn-set : Word Word Bool Bool Bool -> (Word . Word)
;; Create a pair of Words that are to be or-ed with the e and g buses
(define (conn-set e-word g-word conn-i conn-et conn-ea)
  (cond [(and conn-ea conn-et) (cons e-word g-word)]
	[conn-ea (cons (cons 0 (cdr e-word))
		       (cons 0 (cdr g-word)))]
	[conn-et (cons (cons (car e-word) 0)
		       (cons (car g-word) 0))]
	[conn-i  (cons (cons 0 0)
		       (cons 1 1))]
	[else (cons (cons 0 0)
		    (cons 0 0))]))

(test-group "conn-set"
	    (test (conn-set (cons 3 3) (cons 2 2) #f #t #t) (cons (cons 3 3) (cons 2 2)))
	    (test (conn-set (cons 3 3) (cons 2 2) #f #f #f) (cons (cons 0 0) (cons 0 0)))
	    (test (conn-set (cons 3 3) (cons 2 2) #f #t #f) (cons (cons 3 0) (cons 2 0)))
	    (test (conn-set (cons 3 3) (cons 3 2) #f #f #t) (cons (cons 0 3) (cons 0 2))))

(define (update-registers bus load-signals)
  (for-each (lambda (x) (gochan-send (cdr bus) (car bus))) load-signals))

;; END HELPERS

(define (interbus-cycle)
  (let cycle ((interbus init-interbus))
    (gochan-select ((interbus-tick -> t ok) (if (not ok)
				       (let ((result (interbus-update interbus)))
					 (begin (print (conc "  bus   E=" (word->string (car (alist-ref 'E result)))
				      "  G=" (word->string (car (alist-ref 'G result)))))
						(gochan-send interbus-done #t)
						(cycle result)))
				       (print "done@interbus"))))))

(define (interbus-update ib)
  (let* ((signals (alist-ref 'SIGNALS ib))
	 
	 (ea-lit  (gochan-recv (alist-ref 'EA-LIT  signals)))
	 (et-lit  (gochan-recv (alist-ref 'ET-LIT  signals)))
	 (lit     (gochan-recv (alist-ref 'LIT     signals)))
	 (e-bus   (alist-ref 'E ib))
	 (e-word  (lit-set (update-bus e-bus (get-read-signals init-eval-registers)) et-lit ea-lit lit))

    	 (conn-i  (gochan-recv (alist-ref 'CONN-I  signals)))
	 (conn-ea (gochan-recv (alist-ref 'CONN-EA signals)))
	 (conn-et (gochan-recv (alist-ref 'CONN-ET signals)))
	 (g-bus   (alist-ref 'G ib))
	 (g-word  (update-bus g-bus (get-read-signals init-gc-registers)))
	 (toOr    (conn-set e-word g-word conn-i conn-et conn-ea))
    
	 (new-e-bus (cons (word-or e-word (car toOr)) (cdr e-bus)))
	 (new-g-bus (cons (word-or g-word (cdr toOr)) (cdr g-bus))))
    (begin (update-registers new-e-bus (get-load-signals  init-eval-registers))
	   (update-registers new-g-bus (get-load-signals  init-gc-registers))
	   (list (cons 'E new-e-bus)
		 (cons 'G new-g-bus)
		 (cons 'SIGNALS signals)))))
	 
;;;;;;;;;;;;;;;;;;;;;;;; END INTERBUS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
