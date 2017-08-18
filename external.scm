(require-extension gochan)

(declare (unit external))
(declare (uses controllers))

(define external-done (gochan 0))
(define external-tick (gochan 0))

(define FREEZE (list (alist-ref 'FREEZE (alist-ref 'FREEZE init-eval-controller))
		     (alist-ref 'FREEZE (alist-ref 'FREEZE init-gc-controller))))

(define (external-cycle)
  (let cycle ()
    (gochan-select ((external-tick -> t ok) (if ok
						(begin (gochan-send (car FREEZE) #f)
						       (gochan-send (cadr FREEZE) #f)
						       (print "Done external")
						       (gochan-send external-done #t)
						       (cycle))
						(print "Closed external"))))))
