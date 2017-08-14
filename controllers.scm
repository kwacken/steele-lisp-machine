(declare (unit controllers))
(declare (uses interbus))
(declare (uses registers))
(require-extension gochan)
(require-extension list-utils)

(define gc-microcode (list (cons 0 (cons 1 '(RDP+ LDP)))
			    (cons 1 (cons 0 '(RDP+ LDP STEP-EVAL)))))

(define init-gc-controller (list (cons 'OSTATE 0)
				 (cons 'NSTATE 0)
				 (cons 'FREEZE (list (cons 'FREEZE (gochan 1))))
				 (cons 'NSTATE-MOD (list (cons 'GCOP-DISP (gochan 1))))
				 (cons 'MICROCODE (list))))
(define init-eval-controller (list (cons 'OSTATE 0)
				   (cons 'NSTATE 0)
				   (cons 'FREEZE (list (cons 'STEP-EVAL (gochan 1))
						       (cons 'FREEZE (gochan 1))))
				   (cons 'NSTATE-MOD (list))
				   (cons 'MICROCODE (list))))

(define gc-controller-signals (append (list (assq 'CONN-I (alist-ref 'SIGNALS init-interbus))
					    (assq 'CONN-EA (alist-ref 'SIGNALS init-interbus))
					    (assq 'CONN-ET (alist-ref 'SIGNALS init-interbus))
					    (assq 'STEP-EVAL init-eval-controller))
				      (append (alist-ref 'LOAD (alist-ref 'SIGNALS init-gc-registers))
					      (alist-ref 'READ (alist-ref 'SIGNALS init-gc-registers)))))

(define (controller-cycle init updater)
  (let cycle ((controller init))
    (gochan-select ((tick -> t ok) (if ok
				       (let ((result (updater controller)))
					 (begin (gochan-send done #t)
						(cycle result)))
				       (print "Closed tick"))))))

(define (gc-controller) (controller-cycle init-gc-controller gc-controller-update))
(define (eval-controller) (controller-cycle init-eval-controller eval-controller-update))

;; Update functions have...
;; signals they need to put as high or low (that they control)
;; signals and signals that cause them to move into a certain new state
;; a freeze signal that can cause them to stay in ostate

;; stay-in-ostate? : Controller -> Boolean
(define (stay-in-ostate? controller)
  (let ((signals (alist-ref 'FREEZE controller)))
    (ormap (lambda (signal) (if (eq? (car signal 'STEP-EVAL))
				(not (gochan-recv (cdr signal)))
				(gochan-recv (cdr signal))))
	   signals)))

;; nstate-modifier : Microword(-ostate) Controller -> Nstate
(define (nstate-modifier microword controller)
  (let ((nstate (car code))
	(code (cdr code))
	(mods (alist-ref 'NSTATE-MOD controller)))
    (foldl (lambda (nstate signal) (if (in (car signal) microword)
				       (bitwise-ior nstate (gochan-recv (cdr signal)))
				       (begin (gochan-recv (cdr signal))
					      nstate)))
	   nstate
	   mods)))

(define (updater stay-in-ostate? things-to-power controller)
  (let* ((ostate (alist-ref 'OSTATE controller))
	 (code (alist-ref ostate (alist-ref 'MICROCODE controller))))
    (begin (for-each (lambda (signal) (if (in (car signal) microword)
					  (gochan-send (cdr signal) #t)
					  (gochan-send (cdr signal) #f)))
		     things-to-power)
	   (if (stay-in-ostate? controller)
	       (begin (nstate-modifier code controller)
		      controller)
	       (list (cons 'OSTATE (nstate-modifier code controller))
		     (cdr controller))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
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
  

