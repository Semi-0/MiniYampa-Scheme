
;; behaviour

(define (make-behaviour f) (cons 'behaviour f))

(define (behaviour? x)
  (eq? (car x) 'behaviour))

(define (make-event occur) (cons 'occurrences occur))

(define (behaviour:fmap f b)
  (make-behaviour (lambda (t) (f (at b t)))))

(define (behaviour:apply bf bx)
  (make-behaviour (lambda (t) ((at bf t) (at bx t)))))

;; tools

(define first car)
(define second (lambda (x) (car (cdr x))))

;; events

(define (occur? x)
  (eq? (car x) 'occurrences))

(define (occs event)
  (cdr event))

(define (event:time e)
  (car (occ e)))

(define (event:value e)
  (cdr (occ e)))

(define (at behaviour t)
  ((cdr behaviour) t))

;; pull

(define (pull:sample behaviour dt end)
  (letrec ((loop (lambda (t acc)
	      (if (> t end)
		  (reverse acc)
		  (loop (+ t dt)
			(cons (cons t (at behaviour t) acc)))
	   )))))
  (loop 0 '()))

;; push

(define (stepper initial event)
  (make-behaviour
   (lambda (t)
     (letrec ((s
	       (lambda (remaining current)
		 (let ((fst (first remaining)))
		 (cond
		  [(null? remaining) current]
		  [(<= (event:time fst) t)
		   (s (cdr remaining) (event:value fst))]
		  [else current]))))))
     (s (occs event) initial))))


(define (->stepped:reactive reactive-value)
  (let ((initial (first reactive-value))
	(event (cdr reactive-value)))
    (stepper initial event)))



;; reactive values: change only at discrete time

(define (make-reactive-value initial event)
  (cons initial event))

(define (reactive:fmap f reactive-value)
  (let* ((initial (car reactive-value))
	 (event (cdr reactive-value))
	 (mapped-event
	  (make-event
	   (map (lambda (occ)
		  (cons (event:time occ)
			(f (event:value occ))))
		(occs event)))))
    (make-reactive-value initial mapped-event)))


;; timed functions
