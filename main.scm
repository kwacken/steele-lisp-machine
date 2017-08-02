(require-extension gochan)
(require-extension list-utils)

(define tick (gochan 0))
(define done (gochan 0))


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
;;;;;;;;;;;;;;;;;;;;;;;; EVAL-REGISTERS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define init-eval-registers (list (cons 'V (cons 0 0))
				  (cons 'X (cons 0 0))
				  (cons 'N (cons 0 0))
				  (cons 'L (cons 0 0))
				  (cons 'C (cons 0 0))
				  (cons 'SIGNALS (list (cons 'READ (list (cons 'RDV (gochan 1))
									 (cons 'RDX (gochan 1))
									 (cons 'RDX+ (gochan 1))
									 (cons 'RDN (gochan 1))
									 (cons 'RDL (gochan 1))
									 (cons 'RDC (gochan 1))))
						       (cons 'LOAD (list (cons 'LDV (gochan 1))
									 (cons 'LDX (gochan 1))
									 (cons 'LDN (gochan 1))
									 (cons 'LDL (gochan 1))
									 (cons 'LDC (gochan 1))))))))

(define (eval-registers)
  (let cycle ((registers init-eval-registers))
    (gochan-select ((tick -> t ok) (if ok
				       (let ((result (eval-registers-update registers)))
					 (begin (print result)
						(gochan-send done #t)
						(cycle result)))
				       (print "done@eval-registers"))))))

(define (eval-registers-update reg)
  (let* ((signals (alist-ref 'SIGNALS reg))
	 (read-signals (alist-ref 'READ signals))
	 (load-signals (alist-ref 'LOAD signals))
	 (v (alist-ref 'V reg))
	 (x (alist-ref 'X reg))
	 (n (alist-ref 'N reg))
	 (l (alist-ref 'L reg))
	 (c (alist-ref 'C reg))
	 (e-bus-chan (cdr (alist-ref 'E init-interbus))))

    (begin (if (gochan-recv (alist-ref 'RDX+ read-signals))
	       (gochan-send e-bus-chan (cons (car x) (+ 1 (cdr x))))
	       (gochan-send e-bus-chan (cons 0 0)))
	   (if (gochan-recv (alist-ref 'RDX read-signals))
	       (gochan-send e-bus-chan x)
	       (gochan-send e-bus-chan (cons 0 0)))
	   (if (gochan-recv (alist-ref 'RDV read-signals))
	       (gochan-send e-bus-chan v)
	       (gochan-send e-bus-chan (cons 0 0)))
	   (if (gochan-recv (alist-ref 'RDN read-signals))
	       (gochan-send e-bus-chan n)
	       (gochan-send e-bus-chan (cons 0 0)))
	   (if (gochan-recv (alist-ref 'RDL read-signals))
	       (gochan-send e-bus-chan l)
	       (gochan-send e-bus-chan (cons 0 0)))
	   (if (gochan-recv (alist-ref 'RDC read-signals))
	       (gochan-send e-bus-chan c)
	       (gochan-send e-bus-chan (cons 0 0)))
	       

	   (if (gochan-recv (alist-ref 'LDV load-signals))
	       (set! v (gochan-recv e-bus-chan))
	       (gochan-recv e-bus-chan))
	   (if (gochan-recv (alist-ref 'LDX load-signals))
	       (set! x (gochan-recv e-bus-chan))
	       (gochan-recv e-bus-chan))
	   (if (gochan-recv (alist-ref 'LDN load-signals))
	       (set! n (gochan-recv e-bus-chan))
	       (gochan-recv e-bus-chan))
	   (if (gochan-recv (alist-ref 'LDL load-signals))
	       (set! l (gochan-recv e-bus-chan))
	       (gochan-recv e-bus-chan))
	   (if (gochan-recv (alist-ref 'LDC load-signals))
	       (set! c (gochan-recv e-bus-chan))
	       (gochan-recv e-bus-chan))

	   (list (cons 'V v)
		 (cons 'X x)
		 (cons 'N n)
		 (cons 'L l)
		 (cons 'C c)
		 (cons 'SIGNALS signals)))))


;;;;;;;;;;;;;;;;;;;;;; END EVAL-REGISTERS ;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;; GC-REGISTERS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define init-gc-registers (list (cons 'P (cons 0 0))
				(cons 'Q (cons 0 0))
				(cons 'R (cons 0 0))
				(cons 'S (cons 0 0))
				(cons 'SIGNALS (list (cons 'READ (list (cons 'RDP+ (gochan 1))
								       (cons 'RDP (gochan 1))
			 					       (cons 'RDQ (gochan 1))
								       (cons 'RDR (gochan 1))))
						     (cons 'LOAD (list (cons 'LDR (gochan 1))
								       (cons 'LDS (gochan 1)) 
								       (cons 'LDP (gochan 1))
								       (cons 'LDQ (gochan 1))))))))

(define (gc-registers)
  (let cycle ((registers init-gc-registers))
    (gochan-select ((tick -> t ok) (if ok
				       (let ((result (gc-registers-update registers)))
					 (begin (print result)
						(gochan-send done #t)
						(cycle result)))
				       (print "done@gc-registers"))))))

(define (gc-registers-update reg)
  (let* ((signals (alist-ref 'SIGNALS reg))
	 (read-signals (alist-ref 'READ signals))
	 (load-signals (alist-ref 'LOAD signals))
	 (p (alist-ref 'P reg))
	 (q (alist-ref 'Q reg))
	 (r (alist-ref 'R reg))
	 (s (alist-ref 'S reg))
	 (g-bus-chan (cdr (alist-ref 'G init-interbus))))

    (begin (if (gochan-recv (alist-ref 'RDP+ read-signals))
	       (gochan-send g-bus-chan (cons (car p) (+ 1 (cdr p))))
	       (gochan-send g-bus-chan (cons 0 0)))
	   (if (gochan-recv (alist-ref 'RDP read-signals))
	       (gochan-send g-bus-chan p)
	       (gochan-send g-bus-chan (cons 0 0)))
	   (if (gochan-recv (alist-ref 'RDQ read-signals))
	       (gochan-send g-bus-chan q)
	       (gochan-send g-bus-chan (cons 0 0)))
	   (if (gochan-recv (alist-ref 'RDR read-signals))
	       (gochan-send g-bus-chan r)
	       (gochan-send g-bus-chan (cons 0 0)))
	   
	   (if (gochan-recv (alist-ref 'LDR load-signals))
	       (set! r (gochan-recv g-bus-chan))
	       (gochan-recv g-bus-chan))
	   (if (gochan-recv (alist-ref 'LDS load-signals))
	       (set! s (gochan-recv g-bus-chan))
	       (gochan-recv g-bus-chan))
	   (if (gochan-recv (alist-ref 'LDP load-signals))
	       (set! p (gochan-recv g-bus-chan))
	       (gochan-recv g-bus-chan))
	   (if (gochan-recv (alist-ref 'LDQ load-signals))
	       (set! q (gochan-recv g-bus-chan))
	       (gochan-recv g-bus-chan))

	   (list (cons 'P p)
		 (cons 'Q q)
		 (cons 'R r)
		 (cons 'S s)
		 (cons 'SIGNALS signals)))))

;;;;;;;;;;;;;;;;;;;;; END GC-REGISTERS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define gc-microcode (list (cons 0 (cons 1 '(RDP+ LDP)))
			    (cons 1 (cons 0 '(RDP+ LDP STEP-EVAL)))))

(define init-gc-controller (list (cons 'OSTATE 0)
				 (cons 'NSTATE 0)
				 (cons 'GCOP (gochan 1))))
(define init-eval-controller (list (cons 'OSTATE 0)
				   (cons 'NSTATE 0)
				   (cons 'STEP-EVAL (gochan 1))))

(define gc-controller-signals (append (list (assq 'CONN-I (alist-ref 'SIGNALS init-interbus))
					    (assq 'CONN-EA (alist-ref 'SIGNALS init-interbus))
					    (assq 'CONN-ET (alist-ref 'SIGNALS init-interbus))
					    (assq 'STEP-EVAL init-eval-controller))
				      (append (alist-ref 'LOAD (alist-ref 'SIGNALS init-gc-registers))
					      (alist-ref 'READ (alist-ref 'SIGNALS init-gc-registers)))))
						   
(define (gc-controller)
  (let cycle ((controller init-gc-controller))
    (gochan-select ((tick -> t ok) (if ok
				       (let ((result (gc-controller-update controller)))
					 (begin (print result)
						(gochan-send done #t)
						(cycle result)))
				       (print "done@gc-controller"))))))

(define (gc-controller-update controller)
  (let* ((ostate (alist-ref 'OSTATE controller))
	 (gcop (alist-ref 'GCOP controller))
	 (code   (alist-ref ostate gc-microcode))
	 (nstate (car code))
	 (microword (cdr code))
	 (freeze #f))
    (begin (for-each (lambda (signal) (if (in (car signal) microword)
						 (gochan-send (cdr signal) #t)
						 (gochan-send (cdr signal) #f)))
		     gc-controller-signals)
	   (if (in 'GCOP-DISP microword)
	       (set! nstate (bitwise-ior (gochan-recv gcop)))
	       (gochan-recv gcop))
	   (if freeze
	       (list (cons 'OSTATE ostate)
		     (cons 'NSTATE nstate)
		     (cons 'GCOP gcop))
	       (list (cons 'OSTATE nstate)
		     (cons 'NSTATE nstate)
		     (cons 'GCOP gcop))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define eval-microcode (list (cons 0 (cons 0 '(RDX+ LDX)))))



(define eval-controller-signals (append (list (assq 'ET-LIT (alist-ref 'SIGNALS init-interbus))
					      (assq 'EA-LIT (alist-ref 'SIGNALS init-interbus))
					      (assq 'LIT (alist-ref 'SIGNALS init-interbus))
					      (assq 'GCOP init-gc-controller))
					(append (alist-ref 'LOAD (alist-ref 'SIGNALS init-eval-registers))
						(alist-ref 'READ (alist-ref 'SIGNALS init-eval-registers)))))
						   
(define (eval-controller)
  (let cycle ((controller init-eval-controller))
    (gochan-select ((tick -> t ok) (if ok
				       (let ((result (eval-controller-update controller)))
					 (begin (print result)
						(gochan-send done #t)
						(cycle result)))
				       (print "done@eval-controller"))))))

(define (eval-controller-update controller)
  (let* ((ostate (alist-ref 'OSTATE controller))
	 (step-eval (alist-ref 'STEP-EVAL controller))
	 (code   (alist-ref ostate eval-microcode))
	 (nstate (car code))
	 (microword (cdr code))
	 (freeze #f))
    (begin (if (or freeze (not (gochan-recv step-eval)))
	       (begin (for-each (lambda (signal) (gochan-send (cdr signal) #f))
				eval-controller-signals)
		      (list (cons 'OSTATE ostate)
			    (cons 'NSTATE nstate)
			    (cons 'STEP-EVAL step-eval)))
	       (begin (for-each (lambda (signal) (if (in (car signal) microword)
						 (gochan-send (cdr signal) #t)
						 (gochan-send (cdr signal) #f)))
				eval-controller-signals)
		      (list (cons 'OSTATE nstate)
			    (cons 'NSTATE nstate)
			    (cons 'STEP-EVAL step-eval)))))))
  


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
