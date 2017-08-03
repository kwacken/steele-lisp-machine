(declare (unit interbus))
(declare (uses registers))

(require-extension gochan)


;;;;;;;;;;;;;;;;;;;;;;;;;;;; INTERBUS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define init-interbus (list (cons 'E (cons (cons 0 0) (gochan 0)))
			    (cons 'G (cons (cons 0 0) (gochan 0)))
			    (cons 'SIGNALS (list (cons 'EA-LIT (gochan 1))
						 (cons 'ET-LIT (gochan 1))
						 (cons 'LIT (gochan 1))
						 (cons 'CONN-I (gochan 1))
						 (cons 'CONN-EA (gochan 1))
						 (cons 'CONN-ET (gochan 1))))))

;; IB HELPERS
(define (update-bus bus read-signals)
  (foldl (lambda (x y) (word-or x (gochan-recv (cdr bus)))) (cons 0 0) read-signals))

(define (lit-set word ea-lit et-lit lit)
  (cond [(and ea-lit et-lit) (cons lit (* 2 lit))]
	[ea-lit (cons (caar word) (* 2 lit))]
	[et-lit (cons lit (cdar word))]
	[else word]))

(define (conn-set e-word g-word conn-i conn-ea conn-et)
  (cond [(and conn-ea conn-et) (cons g-bus e-bus)]
	[conn-ea (cons (cons 0 (cdr g-bus))
		       (cons 0 (cdr e-bus)))]
	[conn-et (cons (cons (car g-bus) 0)
		       (cons (car e-bus) 0))]
	[conn-i  (cons (cons 0 0)
		       (cons 1 1))]
	[else (cons (cons 0 0)
		    (cons 0 0))]))

(define (update-registers bus load-signals)
  (for-each (lambda (x) (gochan-send (cdr bus) (car bus))) load-signals))

;; END HELPERS

(define (interbus)
  (let cycle ((interbus init-interbus))
    (gochan-select ((tick -> t ok) (if ok
				       (let ((result (interbus-update interbus)))
					 (begin (print result)
						(gochan-send done #t)
						(cycle result)))
				       (print "done@interbus"))))))

(define (interbus-update ib)
  (let* ((signals (alist-ref 'SIGNALS ib))
	 
	 (ea-lit  (gochan-recv (alist-ref 'EA-LIT  signals)))
	 (et-lit  (gochan-recv (alist-ref 'ET-LIT  signals)))
	 (lit     (gochan-recv (alist-ref 'LIT     signals)))
	 (e-bus   (alist-ref 'E ib))
	 (e-word  (lit-set (update-bus e-bus (alist-ref 'READ (alist-ref 'SIGNALS init-eval-registers))) ea-lit et-lit lit))

    	 (conn-i  (gochan-recv (alist-ref 'CONN-I  signals)))
	 (conn-ea (gochan-recv (alist-ref 'CONN-EA signals)))
	 (conn-et (gochan-recv (alist-ref 'CONN-ET signals)))
	 (g-bus   (alist-ref 'G ib))
	 (g-word  (update-bus g-bus (alist-ref 'READ (alist-ref 'SIGNALS init-gc-registers))))
	 (toOr    (conn-set e-word g-word conn-i conn-ea conn-et))
    
	 (new-e-bus (cons (word-or e-word (car toOr)) (cdr e-bus)))
	 (new-g-bus (cons (word-or g-word (cdr toOr)) (cdr g-bus))))
    (begin (update-registers new-e-bus (alist-ref 'LOAD (alist-ref 'SIGNALS init-eval-registers)))
	   (update-registers new-g-bus (alist-ref 'LOAD (alist-ref 'SIGNALS init-gc-registers)))
	   (list (cons 'E new-e-bus)
		 (cons 'G new-g-bus)
		 (cons 'SIGNALS signals)))))
	 
;;;;;;;;;;;;;;;;;;;;;;;; END INTERBUS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
