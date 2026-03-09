#lang racket


(define nothing 'nothing)
(define nothing? (lambda (x) (eq? x nothing)))

(define signal-f
  (lambda (f)
    (lambda (signal)
      (lambda (t)
        (f (signal t))))))

(define (s-compact-map f)
  (signal-f
   (lambda (x)
     (if (nothing? x)
         'nothing
         (f x)))))

(define clock
  (lambda (t)
    t))

(define (constant a)
  (lambda (t)
    a))

(define actimate
  (lambda (signal)
    (define (tick t)
      (signal t))
    tick))

(define (get-t evts)
  (car evts))

(define (get-content evts)
  (car (cdr evts)))

(define (event t e)
  (list t e))

(define (atom? x)
  (null? (cdr x)))

(define (in-range? t a b)
  (and (>= a t) (< b t)))

(define (behavior f initial)
    (let ((evts (list (event 0 initial))))

    (define (push evt)
      (set! evts (f evt evts)))
    
    (define (pull t evts)
      (cond [(atom? evts) (get-content (car evts))]
            [else
             (let* ((current (car evts))
                    (current-t (get-t current))
                    (next (cadr evts))
                    (next-t (get-t next)))
               (if (in-range? t current-t next-t)
                   (get-content current)
                   (pull t (cdr evts))))]))
     (define (dispatch . args)
       (let ((tag (car args)))
                  
       (cond ((eq? tag 'push)
               (push (car (cdr args))))
              ((eq? tag 'pull)
               (lambda (t)
                 (pull t (reverse evts))))
              (else #f))))
      dispatch))

(define (behavior-differential f initial)
  (let ((current-state initial)) 
    (lambda (tag . args)
      (cond 
        [(eq? tag 'push)
         (let ((new-signal (car args)))
           (set! current-state (f current-state new-signal))
           current-state)]
        [(eq? tag 'pull)
         current-state])))) 


(define (behavior-reduce f initial)
  (let ((b (behavior 
            (lambda (new-evt history)
              (let* ((new-val (get-content new-evt))
                     (new-t (get-t new-evt))
                     (last-reduced-val (get-content (car history))))
                (cons (event new-t (f new-val last-reduced-val)) history)))
            initial)))
    
    (lambda (signal)
      (lambda (t)
        (let loop ((c 1))
          (when (<= c t)
            (b 'push (event c (signal c)))
            (loop (+ c 1))))
        ((b 'pull) t)))))


(define clock+1
  (signal-f (lambda (a) (+ a 1))))

(define sum
  (behavior-reduce
   (lambda (a b) (+ a b)) 0))


(define network  (sum (clock+1 clock)))

(define active (actimate network))


