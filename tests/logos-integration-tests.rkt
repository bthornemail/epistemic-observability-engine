#lang racket/base

;; Logos Integration Tests
;; Comprehensive integration tests for Logos Complete Integration

(require rackunit
         "../kernel-spec.rkt"
         "../substrate-core/logos-8tuple.rkt"
         "../substrate-core/factorial-zero.rkt"
         "../substrate-core/float-correspondence.rkt"
         "../substrate-geometry/21-solids.rkt"
         "../substrate-geometry/universal-constants.rkt"
         "../substrate-geometry/hopf.rkt"
         "../substrate-geometry/fano.rkt"
         "../substrate-geometry/g2.rkt"
         "../substrate-logic/nl-interface.rkt"
         "../substrate-geometry/dimensions.rkt")

(provide
 all-logos-tests)

;; ==============================================================================
;; Test Suite: 8-Tuple Isomorphism
;; ==============================================================================

(define-test-suite logos-8tuple-tests
  (test-case "8-tuple creation"
    (let ((8tuple (make-logos-8tuple #t 'symbol '() '∞ 
                                     (lambda (x y) (cons x y)) 
                                     0 #\t (vector))))
      (check-true (Logos-8Tuple? 8tuple))
      (check-equal? (Logos-8Tuple-Q 8tuple) #t)))
  
  (test-case "8-tuple to octonion"
    (let ((8tuple (make-logos-8tuple #t 'test '() '∞ 
                                     (lambda (x y) (cons x y)) 
                                     0 #\t (vector))))
      (let ((oct (logos-8tuple->octonion 8tuple)))
        (check-true (Octonion? oct)))))
  
  (test-case "8-tuple to E8-Point"
    (let ((8tuple (make-logos-8tuple #t 'test '() '∞ 
                                     (lambda (x y) (cons x y)) 
                                     0 #\t (vector))))
      (let ((e8 (logos-8tuple->e8-point 8tuple)))
        (check-true (E8-Point? e8)))))
  
  (test-case "8-tuple validation"
    (let ((8tuple (make-logos-8tuple #t 'test '() '∞ 
                                     (lambda (x y) (cons x y)) 
                                     0 #\t (vector))))
      (check-true (validate-logos-8tuple 8tuple)))))

;; ==============================================================================
;; Test Suite: Factorial Zero Principle
;; ==============================================================================

(define-test-suite factorial-zero-tests
  (test-case "0! = 1 foundation"
    (check-equal? (factorial 0) 1)
    (check-equal? (factorial 1) 1)
    (check-equal? (factorial 2) 2)
    (check-equal? (factorial 3) 6))
  
  (test-case "genesis day pattern"
    (check-equal? (genesis-day 0) 1)
    (check-equal? (genesis-day 1) 2)
    (check-equal? (genesis-day 2) 4)
    (check-equal? (genesis-day 3) 8))
  
  (test-case "zero factorial principle validation"
    (let ((result (validate-zero-factorial)))
      (check-true (hash-ref result 'is-foundation))
      (check-true (hash-ref result 'principle-valid)))))

;; ==============================================================================
;; Test Suite: 21 Solids
;; ==============================================================================

(define-test-suite 21-solids-tests
  (test-case "21 solids list"
    (check-equal? (length 21-solids) 21)
    (check-true (validate-solid-state 'tetrahedron))
    (check-true (validate-solid-state 'cube))
    (check-true (validate-solid-state 'icosahedron)))
  
  (test-case "solid to octonion"
    (let ((oct (solid->octonion 'tetrahedron)))
      (check-true (Octonion? oct))))
  
  (test-case "solid to E8-Point"
    (let ((e8 (solid->e8-point 'cube)))
      (check-true (E8-Point? e8))))
  
  (test-case "solid transition"
    (let ((new-solid (solid-transition 'tetrahedron (make-octonion 1 0 0 0 0 0 0 0))))
      (check-true (validate-solid-state new-solid)))))

;; ==============================================================================
;; Test Suite: Universal Constants
;; ==============================================================================

(define-test-suite universal-constants-tests
  (test-case "constant values"
    (check-true (hash-has-key? universal-constants 'c))
    (check-true (hash-has-key? universal-constants 'φ))
    (check-true (hash-has-key? universal-constants 'π)))
  
  (test-case "constant to octonion"
    (let ((oct (constant->octonion 'c)))
      (check-true (Octonion? oct))))
  
  (test-case "constant to E8-Point"
    (let ((e8 (constant->e8-point 'φ)))
      (check-true (E8-Point? e8))))
  
  (test-case "measurement regime"
    (check-equal? (measurement-regime 'c) 'relativistic)
    (check-equal? (measurement-regime 'ℏ) 'quantum)
    (check-equal? (measurement-regime 'φ) 'geometric)))

;; ==============================================================================
;; Test Suite: Hopf Fibration Chain
;; ==============================================================================

(define-test-suite hopf-chain-tests
  (test-case "complete Hopf chain"
    (let ((chain (complete-hopf-chain)))
      (check-equal? (length chain) 9)))
  
  (test-case "Hopf level access"
    (let ((level-0 (hopf-level 0))
          (level-4 (hopf-level 4))
          (level-8 (hopf-level 8)))
      (check-true (list? level-0))
      (check-true (list? level-4))
      (check-true (list? level-8))))
  
  (test-case "projective completion"
    (let ((result (hopf-projective-completion '(1.0 0.0 0.0))))
      (check-true (hash? result))
      (check-equal? (hash-ref result 'level) 8))))

;; ==============================================================================
;; Test Suite: Float Correspondence
;; ==============================================================================

(define-test-suite float-correspondence-tests
  (test-case "float correspondence creation"
    (let ((fc (make-float-correspondence 1.0 127 0)))
      (check-true (Float-Correspondence? fc))
      (check-equal? (Float-Correspondence-sign fc) 1.0)
      (check-equal? (Float-Correspondence-exponent fc) 127)))
  
  (test-case "float to rational"
    (let ((fc (make-float-correspondence 1.0 127 0)))
      (let ((rational (float->rational fc)))
        (check-true (number? rational)))))
  
  (test-case "virtual dimension extraction"
    (let ((fc (make-float-correspondence 1.0 127 1000000)))
      (check-equal? (virtual-0d-exponent fc) 127)
      (check-equal? (virtual-3d-mantissa fc) 1000000))))

;; ==============================================================================
;; Test Suite: Natural Language Interface
;; ==============================================================================

(define-test-suite nl-interface-tests
  (test-case "WordNet to Fano mapping"
    (let ((fano-id (wordnet->fano 'test)))
      (check-true (and (>= fano-id 1) (<= fano-id 7)))))
  
  (test-case "Fano to WordNet mapping"
    (let ((word (fano->wordnet 1)))
      (check-true (symbol? word))))
  
  (test-case "natural language to symbol stream"
    (let ((stream (nl-to-symbol-stream "hello world")))
      (check-true (list? stream))
      (check-equal? (length stream) 2)))
  
  (test-case "speak to Logos"
    (let ((result (speak-to-logos "test input")))
      (check-true (pair? result))
      (check-true (E8-Point? (cdr result)))))
  
  (test-case "2AFA creation"
    (let ((automaton (make-logos-2afa)))
      (check-true (2AFA? automaton))
      (check-equal? (length (2AFA-states automaton)) 21))))

;; ==============================================================================
;; Test Suite: Integration Tests
;; ==============================================================================

(define-test-suite integration-tests
  (test-case "8-tuple → octonion → E8-Point"
    (let* ((8tuple (make-logos-8tuple #t 'test '() '∞ 
                                      (lambda (x y) (cons x y)) 
                                      0 #\t (vector)))
           (oct (logos-8tuple->octonion 8tuple))
           (e8 (logos-8tuple->e8-point 8tuple)))
      (check-true (Octonion? oct))
      (check-true (E8-Point? e8))))
  
  (test-case "solid → octonion → constant mapping"
    (let* ((solid-oct (solid->octonion 'tetrahedron))
           (constant-oct (constant->octonion 'c))
           (combined (octonion-multiply solid-oct constant-oct)))
      (check-true (Octonion? combined))))
  
  (test-case "float → dimensions → float roundtrip"
    (let* ((fc (make-float-correspondence 1.0 127 1000000))
           (dims (float-to-dimension fc))  ; From dimensions.rkt
           (reconstructed (dimension-to-float (hash-ref dims '0d-virtual))))  ; From dimensions.rkt
      (check-true (hash? dims))
      (check-true (Float-Correspondence? reconstructed))))
  
  (test-case "natural language → 2AFA → geometric output"
    (let* ((automaton (make-logos-2afa))
           (result (run-2afa automaton "test"))
           (final-state (car result))
           (accepted (cdr result)))
      (check-true (symbol? final-state))
      (check-true (boolean? accepted)))))

;; ==============================================================================
;; All Tests
;; ==============================================================================

(define all-logos-tests
  (test-suite
   "Logos Complete Integration Tests"
   logos-8tuple-tests
   factorial-zero-tests
   21-solids-tests
   universal-constants-tests
   hopf-chain-tests
   float-correspondence-tests
   nl-interface-tests
   integration-tests))

;; Run tests
(module+ main
  (require rackunit/text-ui)
  (run-tests all-logos-tests))

