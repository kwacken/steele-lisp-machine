(require-extension gochan)
(require-extension list-utils)

(declare (uses controllers))
(declare (uses registers))
(declare (uses interbus))



#|

Specifications:
  - File/Component
    * IN/OUT: Description (To/From)

  - interbus
    * IN: LIT signals (Eval Controller)
    * IN: READ/INC signals (Eval-Registers)
    * IN: CONN signals (GC Controller)
    * IN: READ/INC signals (GC-Registers)
    * OUT: E-bus value (Eval-Registers)
    * OUT: G-bus value (Eval-Registers)

  - Eval-Registers
    * IN/OUT: READ signal (Eval Controller)
              /Bus [Register value] (Interbus)
        xRegister#*2
    * IN/IN : LOAD signal (Eval Controller)
              /Bus [Bus value] (Interbus)
        xRegister
  - GC-Registers
    * IN/OUT: READ signal (GC Controller)
              /Bus [Register value] (Interbus)
        xRegister#*2
    * IN/IN : LOAD signal (GC Controller)
              /Bus [Bus value] (Interbus)
        xRegister

  - Eval-Controller
    * OUT: LIT signals (interbus)
    * OUT: READ signals (Eval-registers)
    * OUT: LOAD signals (Eval-registers)
    * IN:  FREEZE/STEP-EVAL (Exterior/GC-Controller)
  - GC-Controller
    * OUT: CONN signals (interbus)
    * OUT: READ signals (GC-registers)
    * OUT: LOAD signals (GC-registers)
    * IN:  FREEZE (Exterior)
    * IN:  GCOP-DISP (Eval Controller)
|#

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (word-or word1 word2)
  (cons (bitwise-ior (car word1) (car word2))
	(bitwise-ior (cdr word1) (cdr word2))))
	     
(define (in item list)
  (ormap (lambda (x) (equal? item x)) list))

(define evaler (thread-start! eval-controller-cycle))
(define gcer (thread-start! gc-controller-cycle))
(define gc-reger (thread-start! gc-registers-cycle))
(define eval-reger (thread-start! eval-registers-cycle))
(define interbuser (thread-start! interbus-cycle))

(define task-names '(interbus eval-registers gc-registers gc-controller eval-controller))

(define (main)
  (let cycle ((x 1))
    (begin (for-each (lambda (x) (gochan-send x #t))
		     (list controllers-tick controllers-tick
			   registers-tick registers-tick
			   interbus-tick)
	   (for-each (lambda (x) (gochan-recv x))
		     (list controllers-done controllers-done
			   registers-done registers-done
			   interbus-done))
	   (print x)
	   (cycle (+ x 1)))))

(main)
(print (cdar signals-to-send))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

