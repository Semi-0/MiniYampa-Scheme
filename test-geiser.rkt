#lang racket

;; Simple test for Geiser
(define (hello name)
  (string-append "Hello, " name "!"))

(define (square x)
  (* x x))

;; Test the hello function
(hello "Geiser")

;; Test the square function  
(square 5)

(displayln "Geiser test file loaded successfully!")
