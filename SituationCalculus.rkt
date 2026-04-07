#lang racket
;;; =========================================
;;; basic tagged constructors and predicates
;;; =========================================

(define (make-empty-branch)
  '(empty-branch))

(define (empty-branch? x)
  (and (pair? x) (eq? (car x) 'empty-branch)))

(define (make-alternative-branch left right)
  (list 'alternative-branch left right))

(define (alternative-branch? x)
  (and (pair? x) (eq? (car x) 'alternative-branch)))

(define (alternative-left x)
  (cadr x))

(define (alternative-right x)
  (caddr x))

(define (make-valued-branch value continuation)
  (list 'valued-branch value continuation))

(define (valued-branch? x)
  (and (pair? x) (eq? (car x) 'valued-branch)))

(define (branch-value x)
  (cadr x))

(define (branch-continuation x)
  (caddr x))

;;; =========================================
;;; program syntax
;;; =========================================

(define (make-primitive-action-generator procedure)
  (list 'primitive-action-generator procedure))

(define (primitive-action-generator? x)
  (and (pair? x) (eq? (car x) 'primitive-action-generator)))

(define (primitive-action-generator-procedure x)
  (cadr x))

(define (make-complex-subprogram program)
  (list 'complex-subprogram program))

(define (complex-subprogram? x)
  (and (pair? x) (eq? (car x) 'complex-subprogram)))

(define (complex-subprogram-program x)
  (cadr x))

(define (make-sequential-program first-program second-program)
  (list 'sequential-program first-program second-program))

(define (sequential-program? x)
  (and (pair? x) (eq? (car x) 'sequential-program)))

(define (sequential-first x)
  (cadr x))

(define (sequential-second x)
  (caddr x))

(define (make-choice-program left-program right-program)
  (list 'choice-program left-program right-program))

(define (choice-program? x)
  (and (pair? x) (eq? (car x) 'choice-program)))

(define (choice-left x)
  (cadr x))

(define (choice-right x)
  (caddr x))

(define (make-concurrent-program left-program right-program)
  (list 'concurrent-program left-program right-program))

(define (concurrent-program? x)
  (and (pair? x) (eq? (car x) 'concurrent-program)))

(define (concurrent-left x)
  (cadr x))

(define (concurrent-right x)
  (caddr x))

(define (make-atomic-program atom)
  (list 'atomic-program atom))

(define (atomic-program? x)
  (and (pair? x) (eq? (car x) 'atomic-program)))

(define (atomic-program-atom x)
  (cadr x))

(define (make-empty-program)
  '(empty-program))

(define (empty-program? x)
  (and (pair? x) (eq? (car x) 'empty-program)))


;;; =========================================
;;; execution configurations
;;; =========================================

(define (make-execution-node situation payload)
  (list 'execution-node situation payload))

(define (execution-node? x)
  (and (pair? x) (eq? (car x) 'execution-node)))

(define (execution-node-situation x)
  (cadr x))

(define (execution-node-payload x)
  (caddr x))

(define (make-failed-execution)
  '(failed-execution))

(define (failed-execution? x)
  (and (pair? x) (eq? (car x) 'failed-execution)))


;;; =========================================
;;; branch tree append
;;; =========================================

(define (append-branch-tree first-tree second-tree)
  (cond ((empty-branch? first-tree)
         second-tree)
        ((alternative-branch? first-tree)
         (make-alternative-branch
          (append-branch-tree (alternative-left first-tree) second-tree)
          (append-branch-tree (alternative-right first-tree) second-tree)))
        ((valued-branch? first-tree)
         (make-valued-branch
          (branch-value first-tree)
          (append-branch-tree
           (branch-continuation first-tree)
           second-tree)))
        (else
         (error "append-branch-tree: invalid branch tree" first-tree))))



;;; =========================================
;;; interleave branch trees for concurrency
;;; =========================================

(define (interleave-branch-trees first-tree second-tree)
  (cond ((empty-branch? first-tree)
         second-tree)
        ((empty-branch? second-tree)
         first-tree)
        ((alternative-branch? first-tree)
         (make-alternative-branch
          (interleave-branch-trees (alternative-left first-tree) second-tree)
          (interleave-branch-trees (alternative-right first-tree) second-tree)))
        ((alternative-branch? second-tree)
         (make-alternative-branch
          (interleave-branch-trees first-tree (alternative-left second-tree))
          (interleave-branch-trees first-tree (alternative-right second-tree))))
        ((and (valued-branch? first-tree)
              (valued-branch? second-tree))
         (make-alternative-branch
          (make-valued-branch
           (branch-value first-tree)
           (interleave-branch-trees
            second-tree
            (branch-continuation first-tree)))
          (make-valued-branch
           (branch-value second-tree)
           (interleave-branch-trees
            first-tree
            (branch-continuation second-tree)))))
        (else
         (error "interleave-branch-trees: invalid branch tree"))))


;;; =========================================
;;; normalize program into action-generator tree
;;; =========================================

(define (normalize-program program)

  (define (expand-atomic-tree atomic-tree)
    (cond ((empty-branch? atomic-tree)
           (make-empty-branch))
          ((alternative-branch? atomic-tree)
           (make-alternative-branch
            (expand-atomic-tree (alternative-left atomic-tree))
            (expand-atomic-tree (alternative-right atomic-tree))))
          ((valued-branch? atomic-tree)
           (let ((item (branch-value atomic-tree))
                 (rest (branch-continuation atomic-tree)))
             (cond ((primitive-action-generator? item)
                    (make-valued-branch
                     (primitive-action-generator-procedure item)
                     (expand-atomic-tree rest)))
                   ((complex-subprogram? item)
                    (append-branch-tree
                     (normalize-program
                      (complex-subprogram-program item))
                     (expand-atomic-tree rest)))
                   (else
                    (error "expand-atomic-tree: invalid atomic item" item)))))
          (else
           (error "expand-atomic-tree: invalid branch tree" atomic-tree))))

  (define (program->atomic-tree p)
    (cond ((sequential-program? p)
           (append-branch-tree
            (program->atomic-tree (sequential-first p))
            (program->atomic-tree (sequential-second p))))
          ((choice-program? p)
           (make-alternative-branch
            (program->atomic-tree (choice-left p))
            (program->atomic-tree (choice-right p))))
          ((concurrent-program? p)
           (interleave-branch-trees
            (program->atomic-tree (concurrent-left p))
            (program->atomic-tree (concurrent-right p))))
          ((atomic-program? p)
           (make-valued-branch
            (atomic-program-atom p)
            (make-empty-branch)))
          ((empty-program? p)
           (make-empty-branch))
          (else
           (error "normalize-program: invalid program" p))))

  (expand-atomic-tree (program->atomic-tree program)))

;;; =========================================
;;; scan a branch tree while carrying state
;;; =========================================

(define (scan-tree-with-state step-function initial-state input-tree)

  (define (scan-from-state current-state tree)
    (cond ((empty-branch? tree)
           (make-empty-branch))
          ((alternative-branch? tree)
           (make-alternative-branch
            (scan-from-state current-state (alternative-left tree))
            (scan-from-state current-state (alternative-right tree))))
          ((valued-branch? tree)
           (let ((current-item (branch-value tree))
                 (remaining-tree (branch-continuation tree)))
             (let ((next-state
                    (step-function current-state
                                   current-item
                                   remaining-tree)))
               (make-valued-branch
                next-state
                (scan-from-state next-state remaining-tree)))))
          (else
           (error "scan-tree-with-state: invalid branch tree" tree))))

  (make-valued-branch
   initial-state
   (scan-from-state initial-state input-tree)))

;;; =========================================
;;; basic action theory accessors
;;; =========================================

(define (make-basic-action-theory
         initial-situation
         apply-action
         action-possible?)
  (list (cons 'initial-situation initial-situation)
        (cons 'apply-action apply-action)
        (cons 'action-possible? action-possible?)))

(define (basic-action-theory-initial-situation theory)
  (cdr (assq 'initial-situation theory)))

(define (basic-action-theory-apply-action theory)
  (cdr (assq 'apply-action theory)))

(define (basic-action-theory-action-possible? theory)
  (cdr (assq 'action-possible? theory)))


;;; =========================================
;;; core interpreter
;;; =========================================

(define (build-nondeterministic-execution-tree
         basic-action-theory
         program
         initial-situation)

  (let ((apply-action
         (basic-action-theory-apply-action basic-action-theory))
        (action-possible?
         (basic-action-theory-action-possible? basic-action-theory)))

    (define (step-execution current-node action-generator remaining-tree)
      (cond ((execution-node? current-node)
             (let ((current-situation
                    (execution-node-situation current-node)))
               (let ((action (action-generator current-situation)))
                 (if (action-possible? action current-situation)
                     (make-execution-node
                      (apply-action action current-situation)
                      'no-payload)
                     (make-failed-execution)))))
            (else
             (make-failed-execution))))

    (scan-tree-with-state
     step-execution
     (make-execution-node initial-situation 'no-payload)
     (normalize-program program))))



;;; =========================================
;;; final configuration test
;;; =========================================

(define (final-configuration-tree? configuration-tree)

  (define (loop expect-current-value? tree)
    (cond ((empty-branch? tree)
           #t)
          ((alternative-branch? tree)
           (or (loop expect-current-value? (alternative-left tree))
               (loop expect-current-value? (alternative-right tree))))
          ((valued-branch? tree)
           (and expect-current-value?
                (loop #f (branch-continuation tree))))
          (else
           (error "final-configuration-tree?: invalid configuration tree"))))

  (loop #t configuration-tree))

;;; =========================================
;;; immediate successor configurations
;;; =========================================

(define (immediate-successor-configurations configuration-tree)

  (define (collect-successors tree)
    (cond ((empty-branch? tree)
           '())
          ((alternative-branch? tree)
           (append (collect-successors (alternative-left tree))
                   (collect-successors (alternative-right tree))))
          ((valued-branch? tree)
           (let ((value (branch-value tree)))
             (if (failed-execution? value)
                 '()
                 (list tree))))
          (else
           (error "immediate-successor-configurations: invalid tree"))))

  (cond ((empty-branch? configuration-tree)
         (error "immediate-successor-configurations: invalid root"))
        ((alternative-branch? configuration-tree)
         (error "immediate-successor-configurations: invalid root"))
        ((valued-branch? configuration-tree)
         (if (failed-execution? (branch-value configuration-tree))
             '()
             (collect-successors
              (branch-continuation configuration-tree))))
        (else
         (error "immediate-successor-configurations: invalid root"))))

;;; =========================================
;;; extract current situation
;;; =========================================

(define (configuration-tree-current-situation configuration-tree)
  (if (and (valued-branch? configuration-tree)
           (execution-node? (branch-value configuration-tree)))
      (execution-node-situation (branch-value configuration-tree))
      (error "configuration-tree-current-situation: invalid configuration tree")))



(define counter-world
  (make-basic-action-theory
   0
   (lambda (action situation)
     (cond ((eq? action 'increment) (+ situation 1))
           ((eq? action 'decrement) (- situation 1))
           ((eq? action 'double)    (* situation 2))
           (else
            (error "unknown action" action))))
   (lambda (action situation)
     (cond ((eq? action 'decrement)
            (> situation 0))
           (else
            #t)))))

(define increment-program
  (make-atomic-program
   (make-primitive-action-generator
    (lambda (situation) 'increment))))

(define decrement-program
  (make-atomic-program
   (make-primitive-action-generator
    (lambda (situation) 'decrement))))

(define double-program
  (make-atomic-program
   (make-primitive-action-generator
    (lambda (situation) 'double))))

(define program-1
  (make-sequential-program
   increment-program
   double-program))

(define execution-1
  (build-nondeterministic-execution-tree
   counter-world
   program-1
   0))

(define program-2
  (make-choice-program
   increment-program
   double-program))

(define execution-2
  (build-nondeterministic-execution-tree
   counter-world
   program-2
   3))


(define adaptive-program
  (make-atomic-program
   (make-primitive-action-generator
    (lambda (situation)
      (if (< situation 5)
          'increment
          'decrement)))))

(define adaptive-at-2
  (build-nondeterministic-execution-tree
   counter-world
   adaptive-program
   2))

(define adaptive-at-8
  (build-nondeterministic-execution-tree
   counter-world
   adaptive-program
   8))

(define program-4
  (make-sequential-program
   increment-program
   (make-choice-program
    double-program
    decrement-program)))

(define execution-4
  (build-nondeterministic-execution-tree
   counter-world
   program-4
   2))

(define level-1
  (immediate-successor-configurations execution-4))

(define left-program
  (make-sequential-program
   increment-program
   double-program))

(define right-program
  increment-program)

(define concurrent-program
  (make-concurrent-program
   left-program
   right-program))

(define concurrent-execution
  (build-nondeterministic-execution-tree
   counter-world
   concurrent-program
   1))

(define level-a
  (immediate-successor-configurations concurrent-execution))

(define (show-next-situations configuration-tree)
  (map configuration-tree-current-situation
       (immediate-successor-configurations configuration-tree)))

(show-next-situations execution-1)
(show-next-situations execution-2)
(show-next-situations execution-4)
(show-next-situations concurrent-execution)