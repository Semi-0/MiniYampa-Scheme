#lang racket

;; Signal time -> a


(define time-signal
  (lambda (time)
    time))

;; SF a b = Signal a -> Signal b = (Time -> a) -> (Time -> b)


;; arr :: (a -> b) -> SF a b 
(define (arr f)
  ;; SF s t
   (lambda (signal)
     (lambda (time)
       (f (signal time)))))



;; A signal function that doubles numbers
(define double-sf (arr (lambda (x) (* x 2))))


;; (>>>) :: SF a b -> SF b c -> SF a c
(define (>>> sf1 sf2)
    (lambda (signal)
      (lambda (time)
        ((sf2 (sf1 signal)) time))))


;;  first :: SF a b -> SF (a,c) (b,c) = Signal (a,c) -> Signal (b,c)
;; (time -> (a, c)) -> (time -> (b, c))
(define (first sf)
  ;; new signal-function
  (lambda (signal)
    ;; new signal
    (lambda (time)
      ;; unwrap (a, c)
      (let ((pair (signal time)))
        ;; transform a to b
        (cons ((sf (lambda (time) (car pair))) time)
              ;; c
              (cdr pair))))))


;; (&&&) :: SF a b -> SF a c -> SF a (b,c)
;; Fan-out: apply both signal functions to the same input
(define (&&& sf1 sf2)
  (lambda (signal)
    (lambda (time)
      (cons ((sf1 signal) time)
            ((sf2 signal) time)))))

;; loop :: SF (a,c) (b,c) -> SF a b
;; Feedback loop combinator
(define (loop sf)
  (lambda (s)
    (lambda (t)
      ;; This is a simplified version - actual implementation would need
      ;; to handle the feedback properly, possibly with fixed-point computation
      ;; or delay elements in a discrete implementation
      (let ((input-signal (lambda (t) (cons (s t) 'feedback-value))))
        (car ((sf input-signal) t))))))

(define (integral)
  (letrec ((acc 0.0)
           (self (lambda (dt a)
                   (set! acc (+ acc (* dt a)))
                   (cons acc self))))
    self))

;; constant k : SF a k
(define (constant k)
  (letrec ((self (lambda (dt _in) (cons k self))))
    self))


(define localTime
  (>>> (constant 1.0) integral))



;; Event
(define nothing 'the-nothing)

(define (event a)
  (cons 'event a))

(define (noEvent) nothing)

(define (noEvent? x)
  (eq? x nothing))

(define (event? x)
  (not (noEvent x)))

;; should guard when formal
(define (event:fmap f ev)
  (if (noEvent? ev)
      noEvent
      (event (f (cdr ev)))))


(define (event:tag event tag)
  (event:fmap (lambda (ev) tag) event))

(define (event:left-merge . args)
  (match (args)
    (`((? ,x event?) ,e2) (event x))
    (`((? ,x noEvent?) ,e2) e2)))

(define (merge-by . args)
  (match (args)
    (`(,f (? ,v1 event?) (? ,v2 event?)) (event (f v1 v2)))
    (`(,f (? ,v1 event?) ,e2) (event v1))
    (`(,f (? ,v1 noEvent?) ,e2) e2)))



  


      