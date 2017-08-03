(declare (unit controllers))
(declare (uses interbus))
(declare (uses registers))
(require-extension gochan)
(require-extension list-utils)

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
  

