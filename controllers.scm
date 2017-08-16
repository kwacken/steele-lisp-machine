(require-extension gochan)
(require-extension list-utils)

(declare (unit controllers))
(declare (uses interbus))
(declare (uses registers))

(define controllers-done (gochan 0))
(define controllers-tick (gochan 0))

(define gc-microcode (list (cons 0 (cons 1 '(RDP+ LDP)))
			    (cons 1 (cons 0 '(RDP+ LDP STEP-EVAL)))))

(define init-gc-controller (list (cons 'OSTATE 0)
				 (cons 'NSTATE 0)
				 (cons 'FREEZE (list (cons 'FREEZE (gochan 1))))
				 (cons 'NSTATE-MOD (list (cons 'GCOP-DISP (gochan 1))))
				 (cons 'MICROCODE gc-microcode)))

(define gc-controller-signals (append (list (assq 'CONN-I (alist-ref 'SIGNALS init-interbus))
					    (assq 'CONN-EA (alist-ref 'SIGNALS init-interbus))
					    (assq 'CONN-ET (alist-ref 'SIGNALS init-interbus))
					    (assq 'STEP-EVAL init-eval-controller))
				      (append (get-read-signals init-gc-registers)
					      (get-load-signals init-gc-registers))))


(define eval-microcode (list (cons 0 (cons 0 '(RDX+ LDX)))))

(define init-eval-controller (list (cons 'OSTATE 0)
				   (cons 'NSTATE 0)
				   (cons 'FREEZE (list (cons 'STEP-EVAL (gochan 1))
						       (cons 'FREEZE (gochan 1))))
				   (cons 'NSTATE-MOD (list))
				   (cons 'MICROCODE eval-microcode)))

(define eval-controller-signals (append (list (assq 'ET-LIT (alist-ref 'SIGNALS init-interbus))
					      (assq 'EA-LIT (alist-ref 'SIGNALS init-interbus))
					      (assq 'LIT (alist-ref 'SIGNALS init-interbus))
					      (assq 'GCOP init-gc-controller))
					(append (get-read-signals init-eval-registers)
						(get-load-signals init-eval-registers))))

(define (controller-cycle init updater)
  (let cycle ((controller init))
    (gochan-select ((controllers-tick -> t ok) (if ok
						   (let ((result (updater things-to-power controller)))
						     (begin (gochan-send controllers-done #t)
							    (cycle result)))
						   (print "Closed tick"))))))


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

(define (updater things-to-power controller)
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

(define (gc-controller-cycle) (controller-cycle init-gc-controller updater))
(define (eval-controller-cycle) (controller-cycle init-eval-controller updater))
