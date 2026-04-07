#Racket

(define None 'none)

(define observer
  (lambda (observe)
    (lambda (observed)
      (observe observed))))


(define subject
  (lambda (observes)
    (lambda (observed)
      (for-each observes 
        (lambda (observe) 
          (observe observed))))))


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

        
(define (constant x)
  (lambda (observe)
    (lambda (observed)
      (observe x))))

(define map-a
  ((ob-map (constant 5))
     (lambda (x)
       (* x 10))))

(define display-net
  (map-a
    (lambda (x)
      (display x))))

(display-net 1)
           
     