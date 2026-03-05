#lang racket/base

;; H¹ Cohomology Calculator Tests
;; Tests for substrate-cohomology modules

(require rackunit
         "../substrate-cohomology/binding-algebra.rkt"
         "../substrate-cohomology/scope-topology.rkt"
         "../substrate-cohomology/cech-complex.rkt"
         "../substrate-cohomology/chain-complex.rkt"
         "../substrate-cohomology/cohomology.rkt"
         "../substrate-cohomology/validation.rkt")

(provide
 all-cohomology-tests)

;; Test Case 1: Simple function (no loops)
(define test-simple-function
  (test-suite
   "Simple function - no loops"
   (test-case "Extract bindings from simple function"
     (define code '((define (square x) (* x x))))
     (define binding-algebra (extract-binding-algebra code))
     (check-true (binding-algebra? binding-algebra))
     (check-equal? (length (Binding-Algebra-bindings binding-algebra)) 1))
   
   (test-case "Build scope topology"
     (define code '((define (square x) (* x x))))
     (define bindings (parse-r5rs-code code))
     (define topology (build-scope-topology bindings))
     (check-true (scope-topology? topology))
     (check-equal? (length (Scope-Topology-bindings topology)) 1))
   
   (test-case "Compute H¹ for simple function"
     (define code '((define (square x) (* x x))))
     (define bindings (parse-r5rs-code code))
     (define topology (build-scope-topology bindings))
     (define cover (scope-cover topology))
     (define cech (build-cech-complex cover))
     (define h1 (compute-h1 cech))
     ;; Expected: H¹ = 0 (no loops)
     (check-equal? h1 0))))

;; Test Case 2: Recursive function (single loop)
(define test-recursive-function
  (test-suite
   "Recursive function - single loop"
   (test-case "Extract bindings from recursive function"
     (define code '((define (factorial n)
                      (if (= n 0)
                          1
                          (* n (factorial (- n 1)))))))
     (define binding-algebra (extract-binding-algebra code))
     (check-true (binding-algebra? binding-algebra))
     (check-true (>= (length (Binding-Algebra-bindings binding-algebra)) 1)))
   
   (test-case "Compute cyclomatic complexity"
     (define code '((define (factorial n)
                      (if (= n 0)
                          1
                          (* n (factorial (- n 1)))))))
     (define vg (compute-cyclomatic-complexity code))
     ;; Expected: V(G) >= 1 (has if statement)
     (check-true (>= vg 1)))
   
   (test-case "Validate hypothesis"
     (define code '((define (factorial n)
                      (if (= n 0)
                          1
                          (* n (factorial (- n 1)))))))
     (define result (validate-h1-hypothesis code 1))
     (check-true (validation-result? result))
     (check-equal? (Validation-Result-k result) 1))))

;; Test Case 3: Let bindings
(define test-let-bindings
  (test-suite
   "Let bindings"
   (test-case "Extract let bindings"
     (define code '((define (example x)
                      (let ((y (* x 2))
                            (z (+ x 1)))
                        (+ y z)))))
     (define bindings (parse-r5rs-code code))
     (check-true (>= (length bindings) 3)))  ; define + 2 let bindings
   
   (test-case "Build scope topology for let"
     (define code '((define (example x)
                      (let ((y (* x 2))
                            (z (+ x 1)))
                        (+ y z)))))
     (define bindings (parse-r5rs-code code))
     (define topology (build-scope-topology bindings))
     (check-true (scope-topology? topology))
     (check-true (>= (length (Scope-Topology-open-sets topology)) 1)))))

;; Test Case 4: Lambda expressions
(define test-lambda-expressions
  (test-suite
   "Lambda expressions"
   (test-case "Extract lambda bindings"
     (define code '((define (map f lst)
                      (if (null? lst)
                          '()
                          (cons (f (car lst))
                                (map f (cdr lst)))))))
     (define bindings (parse-r5rs-code code))
     (check-true (>= (length bindings) 1)))
   
   (test-case "Build Čech complex from lambda"
     (define code '((define (map f lst)
                      (if (null? lst)
                          '()
                          (cons (f (car lst))
                                (map f (cdr lst)))))))
     (define bindings (parse-r5rs-code code))
     (define topology (build-scope-topology bindings))
     (define cover (scope-cover topology))
     (define cech (build-cech-complex cover))
     (check-true (list? cech))
     (check-true (andmap simplex? cech)))))

;; Test Case 5: Chain complexes
(define test-chain-complexes
  (test-suite
   "Chain complexes"
   (test-case "Build 0-chains"
     (define code '((define (test x) x)))
     (define bindings (parse-r5rs-code code))
     (define topology (build-scope-topology bindings))
     (define cover (scope-cover topology))
     (define cech (build-cech-complex cover))
     (define C0 (build-0-chains cech))
     (check-true (list? C0)))
   
   (test-case "Build 1-chains"
     (define code '((define (test x) x)))
     (define bindings (parse-r5rs-code code))
     (define topology (build-scope-topology bindings))
     (define cover (scope-cover topology))
     (define cech (build-cech-complex cover))
     (define C1 (build-1-chains cech))
     (check-true (list? C1)))
   
   (test-case "Boundary map"
     (define code '((define (test x) x)))
     (define bindings (parse-r5rs-code code))
     (define topology (build-scope-topology bindings))
     (define cover (scope-cover topology))
     (define cech (build-cech-complex cover))
     (define C0 (build-0-chains cech))
     (define C1 (build-1-chains cech))
     (define delta0 (boundary-map C0 C1))
     (check-true (list? delta0)))))

;; Test Case 6: Betti numbers
(define test-betti-numbers
  (test-suite
   "Betti numbers"
   (test-case "Compute β₀"
     (define code '((define (test x) x)))
     (define bindings (parse-r5rs-code code))
     (define topology (build-scope-topology bindings))
     (define cover (scope-cover topology))
     (define cech (build-cech-complex cover))
     (define beta0 (compute-betti-number 0 cech))
     (check-true (>= beta0 0)))
   
   (test-case "Compute β₁"
     (define code '((define (test x) x)))
     (define bindings (parse-r5rs-code code))
     (define topology (build-scope-topology bindings))
     (define cover (scope-cover topology))
     (define cech (build-cech-complex cover))
     (define beta1 (compute-betti-number 1 cech))
     (check-true (>= beta1 0)))))

;; Test Case 7: E8 embedding
(define test-e8-embedding
  (test-suite
   "E8 embedding"
   (test-case "Map bindings to E8 points"
     (define code '((define (test x) x)))
     (define bindings (parse-r5rs-code code))
     (define e8-points (scope-topology->e8-embedding bindings))
     (check-true (list? e8-points))
     (check-true (>= (length e8-points) 1))
     (check-true (andmap e8-point? e8-points)))))

;; All tests
(define all-cohomology-tests
  (test-suite
   "H¹ Cohomology Calculator Tests"
   test-simple-function
   test-recursive-function
   test-let-bindings
   test-lambda-expressions
   test-chain-complexes
   test-betti-numbers
   test-e8-embedding))

;; Run tests if executed directly
(module+ main
  (require rackunit/text-ui)
  (run-tests all-cohomology-tests))

