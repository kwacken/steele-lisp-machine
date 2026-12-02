(require-extension gochan)
(require-extension list-utils)
(import (chicken string))

(declare (unit controllers))
(declare (uses interbus))
(declare (uses registers))
(declare (uses util))

(define controllers-done (gochan 0))
(define controllers-tick (gochan 0))

(define eval-microcode (list (cons 0 (cons 0 '(RDX+ LDX)))))

(define gc-microcode (list (cons 0 (cons 1 '(RDP+ LDP)))
			    (cons 1 (cons 0 '(RDP+ LDP STEP-EVAL)))))

(define init-eval-controller (list (cons 'OSTATE 0)
				   (cons 'NSTATE 0)
				   (cons 'FREEZE (list (cons 'STEP-EVAL (gochan 1))
						       (cons 'FREEZE (gochan 1))))
				   (cons 'NSTATE-MOD (list))
				   (cons 'MICROCODE eval-microcode)))

(define init-gc-controller (list (cons 'OSTATE 0)
				 (cons 'NSTATE 0)
				 (cons 'FREEZE (list (cons 'FREEZE (gochan 1))))
				 (cons 'NSTATE-MOD (list (cons 'GCOP-DISP (gochan 1))))
				 (cons 'MICROCODE gc-microcode)))

(define eval-controller-signals (append (list (assq 'ET-LIT (alist-ref 'SIGNALS init-interbus))
					      (assq 'EA-LIT (alist-ref 'SIGNALS init-interbus))
					      (assq 'LIT (alist-ref 'SIGNALS init-interbus))
					      (cadr (assq 'NSTATE-MOD init-gc-controller)))
					(append (get-read-signals init-eval-registers)
						(get-load-signals init-eval-registers))))

(define gc-controller-signals (append (list (assq 'CONN-I (alist-ref 'SIGNALS init-interbus))
					    (assq 'CONN-EA (alist-ref 'SIGNALS init-interbus))
					    (assq 'CONN-ET (alist-ref 'SIGNALS init-interbus))
					    (cadr (assq 'FREEZE init-eval-controller)))
				      (append (get-read-signals init-gc-registers)
					      (get-load-signals init-gc-registers))))

;; stay-in-ostate? : Controller -> Boolean
(define (stay-in-ostate? controller)
  (let ((signals (alist-ref 'FREEZE controller)))
    (ormap (lambda (x) x)
	   (map (lambda (signal) (if (eq? (car signal) 'STEP-EVAL)
				     (not (gochan-recv (cdr signal)))
				     (gochan-recv (cdr signal))))
		signals))))

;; nstate-modifier : Microword(-ostate) Controller -> Nstate
(define (nstate-modifier microword controller)
  (let ((nstate (car microword))
	(code (cdr microword))
	(mods (alist-ref 'NSTATE-MOD controller)))
    (foldl (lambda (nstate signal) (if (in (car signal) microword)
				       (bitwise-ior nstate (gochan-recv (cdr signal)))
				       (begin (gochan-recv (cdr signal))
					      nstate)))
	   nstate
	   mods)))

(define (updater things-to-power controller)
  (let* ((ostate (alist-ref 'OSTATE controller))
	 (code (assq ostate (alist-ref 'MICROCODE controller)))
	 (microword (cddr code)))
    (begin (for-each (lambda (signal) (cond ((eq? signal '()) #f)
					    ((in (car signal) microword) (gochan-send (cdr signal) #t))
					    (else (gochan-send (cdr signal) #f))))
		     things-to-power)
	   (if (stay-in-ostate? controller)
	       (begin (nstate-modifier code controller)
		      controller)
	       (cons (cons 'OSTATE (nstate-modifier code controller))
		     (cdr controller))))))


(define (controller-cycle name init updater things-to-power)
  (let cycle ((controller init))
    (gochan-select ((controllers-tick -> t ok) (if (not ok)
						   (let ((result (updater things-to-power controller)))
						     (begin (print (conc "  " name " state=" (alist-ref 'OSTATE result)))
						            (gochan-send controllers-done #t)
							    (cycle result)))
						   (print "Closed tick"))))))


(define (gc-controller-cycle) (controller-cycle "GC-controller" init-gc-controller updater gc-controller-signals))
(define (eval-controller-cycle) (controller-cycle "Eval-controller" init-eval-controller updater eval-controller-signals))
