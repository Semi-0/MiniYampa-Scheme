#lang racket
(define None 'none)

(define observer
  (lambda (observe)
    (lambda (observed)
      (observe observed))))

(define (make-subject)
  (let ([subs '()])
    (define (observable observe)
      (set! subs (cons observe subs))
      (lambda (_) (void)))   
    (define (emit! value)
      (for-each (lambda (obs) (obs value)) subs))
    (values observable emit!)))

(define (make-behavior init)
  (let ([current init]
        [subs '()])
    (define (observable observe)
      (observe current)      
      (set! subs (cons observe subs))
      (lambda (_) (void)))
    (define (emit! value)
      (set! current value)
      (for-each (lambda (obs) (obs value)) subs))
    (values observable emit!)))


(define (ob-f observer)
  (lambda (f)
   (lambda (observe)
    (observer 
      (lambda (observed)
        (if (null? observed)
               (observe None)
               (observe (f observed))))))))

(define (ob-f-f ob-f f-f)
   (lambda (observer)
       (f-f (ob-f observer))))
        

(define (hyper-observer observer)
  (lambda (observe)
      (observe observer)))


(define (ob-filter pred observer)
  (ob-map (lambda (x)
            (if (pred x)
              x
              '()))
    observer))

(define (ob-map f observer)
  (lambda (observe)
    (observer (lambda (x)
                (observe (f x))))))
        
(define (constant x)
  (lambda (observe)
    (lambda (observed)
      (observe x))))

(define map-a
  (ob-map (lambda (x) (* x 10))
          (constant 5)))

(define-values (pos-obs pos-emit!) (make-behavior 0))

(define display-pos
  ((ob-map (lambda (x) (* x 10)) pos-obs)
   (lambda (x) (displayln x))))   ; prints 0 immediately

(pos-emit! 3)   ; prints 30
(pos-emit! 7)   ; prints 70
     