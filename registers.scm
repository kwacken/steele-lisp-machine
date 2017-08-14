(declare (unit registers))
(declare (uses interbus))

(require-extension gochan)


;; Register is a: Symbol Word (list (Symbol . Chan))...

;;;;;;;;;;;;;;;;;;;;;;;; EVAL-REGISTERS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define init-eval-registers (list (list 'V (cons 0 0)
					'()
					(cons 'RDV (gochan 1))
					(cons 'LDV (gochan 1)))
				  (list 'X (cons 0 0)
					(cons 'RDX+ (gochan 1))
					(cons 'RDX  (gochan 1))
					(cons 'LDX  (gochan 1)))
				  (list 'N (cons 0 0)
					'()
					(cons 'RDN (gochan 1))
					(cons 'LDN (gochan 1)))
				  (list 'L (cons 0 0)
					'()
					(cons 'RDL (gochan 1))
					(cons 'LDL (gochan 1)))
				  (list 'C (cons 0 0)
					'()
					(cons 'RDC (gochan 1))
					(cons 'LDC (gochan 1)))))

(define init-gc-registers (list (list 'P (cons 0 0)
				      (cons 'RDP+ (gochan 1))
				      (cons 'RDP (gochan 1))
				      (cons 'LDP (gochan 1)))
				(list 'Q (cons 0 0)
				      '()
				      (cons 'RDQ (gochan 1))
				      (cons 'LDQ (gochan 1)))
				(list 'R (cons 0 0)
				      '()
				      (cons 'RDR (gochan 1))
				      (cons 'LDR (gochan 1)))
				(list 'S (cons 0 0)
				      '()
				      '()
				      (cons 'LDS (gochan 1)))))

;; Helpers

(define (get-read-signals registers)
  (foldl (lambda (b x) (cons (caddr x) (cons (cadddr x) b))) '() registers))

(define (get-read-only-signals registers)
  (map (lambda (x) (cadddr x)) registers))

(define (get-inc-signals registers)
  (map (lambda (x) (caddr x)) registers))

(define (get-load-signals registers)
  (map (lambda (x) (caddddr x)) registers))


;; End Helpers

(define (eval-registers-cycle)
  (registers-cycle init-eval-registers (cdr (alist-ref 'E init-interbus))))

(define (gc-registers-cycle)
  (registers-cycle init-gc-registers (cdr (alist-ref 'G init-interbus))))

(define (registers-cycle init-registers bus)
  (let cycle ((registers init-registers))
    (gochan-select ((tick -> t ok) (if ok
				       (let ((result (registers-update registers bus)))
					 (begin (print result)
						(gochan-send done #t)
						(cycle result)))
				       (print "done@register"))))))

(define (register-inc-signals registers bus)
  (for-each (lambda (register) (if (and (not (null-list? (caddr register)))
					(gochan-recv (cdr (caddr register))))
				   (gochan-send bus (cons (caadr register)
							  (+ 1 (cdadr register))))
				   (gochan-send bus (cons 0 0))))
	    registers))

;; LoR -> ()
(define (register-read-signals registers bus)
  (for-each (lambda (register) (if (and (not (null-list? (cadddr register)))
					(gochan-recv (cdr (cadddr register))))
				   (gochan-send bus (cadr register))
				   (gochan-send bus (cons 0 0))))
	    registers))

;; Symbol Word LoS -> Register
(define (build-register name value signals)
  (cons name (cons value signals)))

;; LoR -> LoR
(define (register-load-signals registers bus)
  (map (lambda (register) (if (and (not (null-list? (caddddr register)))
				   (gochan-recv (cdr (caddddr register))))
			      (build-register (car register) (gochan-recv bus) (cddr register))
			      (begin (gochan-recv bus) register)))
       registers))

			       
(define (registers-update reg bus)
    (begin (register-inc-signals reg bus)
	   (register-read-signals reg bus)
	   (register-load-signals reg bus)))
