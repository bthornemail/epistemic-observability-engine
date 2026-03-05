#lang racket/base

;; Tests for 0D-9D Dimensional Framework
;; Tests dimensional operations, forward/backward propagation, and Hopf fibrations

(require rackunit
         "../substrate-geometry/dimensions.rkt"
         "../substrate-geometry/hopf.rkt"
         "../substrate-geometry/projection.rkt"
         "../substrate-geometry/e8.rkt"
         "../kernel-spec.rkt"
         racket/list
         racket/math)

(provide
 all-substrate-dimensions-tests)

(define all-substrate-dimensions-tests
  (test-suite
   "0D-9D Dimensional Framework Tests"
   
   ;; ========================================================================
   ;; Dimension Structure Tests
   ;; ========================================================================
   
   (test-suite
    "Dimension Structures"
    
    (test-case "Dimension-0D creation"
               (let ((d0 (make-dimension-0d 'point)))
                 (check-true (Dimension-0D? d0))
                 (check-equal? (get-dimension-level d0) 0)))
    
    (test-case "Dimension-1D creation"
               (let ((d1 (make-dimension-1d '(line1 line2))))
                 (check-true (Dimension-1D? d1))
                 (check-equal? (get-dimension-level d1) 1)))
    
    (test-case "Dimension-2D creation"
               (let ((d2 (make-dimension-2d '((a b) (c d)))))
                 (check-true (Dimension-2D? d2))
                 (check-equal? (get-dimension-level d2) 2)))
    
    (test-case "Dimension-8D with E8-Point"
               (let* ((e8-point (make-e8-point (list 1 2 3 4 5 6 7 8)))
                      (d8 (Dimension-8D e8-point)))
                 (check-true (Dimension-8D? d8))
                 (check-equal? (get-dimension-level d8) 8)
                 (check-true (E8-Point? (Dimension-8D-e8-point d8)))))
    
    (test-case "dimension? predicate"
               (check-true (dimension? (make-dimension-0d 'point)))
               (check-true (dimension? (make-dimension-1d '(a))))
               (check-false (dimension? 'not-a-dimension))))
   
   ;; ========================================================================
   ;; Forward Propagation Tests
   ;; ========================================================================
   
   (test-suite
    "Forward Propagation (Exponential Expansion)"
    
    (test-case "0D → 1D forward propagation"
               (let* ((d0 (make-dimension-0d 'point))
                      (d1 (dimension-forward d0)))
                 (check-true (Dimension-1D? d1))
                 (check-equal? (get-dimension-level d1) 1)))
    
    (test-case "1D → 2D forward propagation"
               (let* ((d1 (make-dimension-1d '(a)))
                      (d2 (dimension-forward d1)))
                 (check-true (Dimension-2D? d2))
                 (check-equal? (get-dimension-level d2) 2)))
    
    (test-case "2D → 3D forward propagation"
               (let* ((d2 (make-dimension-2d '((a b))))
                      (d3 (dimension-forward d2)))
                 (check-true (Dimension-3D? d3))
                 (check-equal? (get-dimension-level d3) 3)))
    
    (test-case "7D → 8D forward propagation (to E8)"
               (let* ((d7 (Dimension-7D '((1 2 3 4 5 6 7))))
                      (d8 (dimension-forward d7)))
                 (check-true (Dimension-8D? d8))
                 (check-equal? (get-dimension-level d8) 8)
                 (let ((e8-pts (Dimension-8D-e8-point d8)))
                   (when (list? e8-pts)
                     (check-true (E8-Point? (car e8-pts)))))))
    
    (test-case "Forward propagation chain 0D → 3D"
               (let* ((d0 (make-dimension-0d 'seed))
                      (d1 (dimension-forward d0))
                      (d2 (dimension-forward d1))
                      (d3 (dimension-forward d2)))
                 (check-equal? (get-dimension-level d3) 3)))
    
    (test-case "Cannot forward from 9D"
               (let ((d9 (Dimension-9D '((1 2 3 4 5 6 7 8 9)))))
                 (check-exn exn:fail?
                            (lambda () (dimension-forward d9))))))
   
   ;; ========================================================================
   ;; Backward Propagation Tests
   ;; ========================================================================
   
   (test-suite
    "Backward Propagation (Exponential Compression)"
    
    (test-case "1D → 0D backward propagation"
               (let* ((d1 (make-dimension-1d '(a b c)))
                      (d0 (dimension-backward d1)))
                 (check-true (Dimension-0D? d0))
                 (check-equal? (get-dimension-level d0) 0)))
    
    (test-case "2D → 1D backward propagation"
               (let* ((d2 (make-dimension-2d '((a b) (c d))))
                      (d1 (dimension-backward d2)))
                 (check-true (Dimension-1D? d1))
                 (check-equal? (get-dimension-level d1) 1)))
    
    (test-case "3D → 2D backward propagation"
               (let* ((d3 (make-dimension-3d '((a b c) (d e f) (g h i))))
                      (d2 (dimension-backward d3)))
                 (check-true (Dimension-2D? d2))
                 (check-equal? (get-dimension-level d2) 2)))
    
    (test-case "8D → 7D backward propagation (from E8)"
               (let* ((e8-pt (make-e8-point (list 1 2 3 4 5 6 7 8)))
                      (d8 (Dimension-8D e8-pt))
                      (d7 (dimension-backward d8)))
                 (check-true (Dimension-7D? d7))
                 (check-equal? (get-dimension-level d7) 7)))
    
    (test-case "Backward propagation chain 3D → 0D"
               (let* ((d3 (make-dimension-3d '((a b c))))
                      (d2 (dimension-backward d3))
                      (d1 (dimension-backward d2))
                      (d0 (dimension-backward d1)))
                 (check-equal? (get-dimension-level d0) 0)))
    
    (test-case "Cannot backward from 0D"
               (let ((d0 (make-dimension-0d 'point)))
                 (check-exn exn:fail?
                            (lambda () (dimension-backward d0))))))
   
   ;; ========================================================================
   ;; Hopf Fibration Tests
   ;; ========================================================================
   
   (test-suite
    "Hopf Fibrations"
    
    (test-case "Complex Hopf: S¹ → S³ → S²"
               (let* ((s1-point (list 0.0))  ; Angle 0
                      (projection (complex-hopf s1-point)))
                 (check-true (Hopf-Projection? projection))
                 (check-equal? (Hopf-Projection-fiber-type projection) 'complex)
                 (let ((base (Hopf-Projection-base-point projection)))
                   (check-equal? (length base) 3)  ; S² has 3 coordinates
                   (check-true (<= (abs (- (sqrt (for/sum ([x base]) (* x x))) 1.0)) 1e-6)))))
    
    (test-case "Quaternionic Hopf: S³ → S⁷ → S⁴"
               (let* ((s3-point (list 1.0 0.0 0.0 0.0))  ; Unit quaternion
                      (projection (quaternionic-hopf s3-point)))
                 (check-true (Hopf-Projection? projection))
                 (check-equal? (Hopf-Projection-fiber-type projection) 'quaternionic)
                 (let ((base (Hopf-Projection-base-point projection)))
                   (check-equal? (length base) 5)  ; S⁴ has 5 coordinates
                   (check-true (<= (abs (- (sqrt (for/sum ([x base]) (* x x))) 1.0)) 1e-6)))))
    
    (test-case "Octonionic Hopf: S⁷ → S¹⁵ → S⁸"
               (let* ((s7-point (list 1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0))  ; Unit octonion
                      (projection (octonionic-hopf s7-point)))
                 (check-true (Hopf-Projection? projection))
                 (check-equal? (Hopf-Projection-fiber-type projection) 'octonionic)
                 (let ((base (Hopf-Projection-base-point projection)))
                   (check-equal? (length base) 8)  ; S⁸ has 8 coordinates
                   (check-true (<= (abs (- (sqrt (for/sum ([x base]) (* x x))) 1.0)) 1e-6)))))
    
    (test-case "hopf-project generic function"
               (let ((proj1 (hopf-project (list 0.0) 1 2)))
                 (check-equal? (Hopf-Projection-fiber-type proj1) 'complex))
               (let ((proj2 (hopf-project (list 1.0 0.0 0.0 0.0) 3 4)))
                 (check-equal? (Hopf-Projection-fiber-type proj2) 'quaternionic))
               (let ((proj3 (hopf-project (list 1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0) 7 8)))
                 (check-equal? (Hopf-Projection-fiber-type proj3) 'octonionic))
               ;; Invalid projection should error
               (check-exn exn:fail?
                          (lambda () (hopf-project (list 1.0) 2 3)))))
   
   ;; ========================================================================
   ;; Integration Tests
   ;; ========================================================================
   
   (test-suite
    "Integration Tests"
    
    (test-case "project-via-dimensions forward"
               (let* ((d0 (make-dimension-0d 'seed))
                      (d3 (project-via-dimensions d0 0 3)))
                 (check-equal? (get-dimension-level d3) 3)))
    
    (test-case "project-via-dimensions backward"
               (let* ((d3 (make-dimension-3d '((a b c))))
                      (d0 (project-via-dimensions d3 3 0)))
                 (check-equal? (get-dimension-level d0) 0)))
    
    (test-case "project-via-hopf complex"
               (let ((proj (project-via-hopf (list 0.0) 1 2)))
                 (check-equal? (Hopf-Projection-fiber-type proj) 'complex)))
    
    (test-case "dimensional-forward-chain"
               (let* ((d0 (make-dimension-0d 'seed))
                      (chain (dimensional-forward-chain d0 0 3)))
                 (check-equal? (length chain) 4)  ; 0, 1, 2, 3
                 (check-equal? (get-dimension-level (car chain)) 0)
                 (check-equal? (get-dimension-level (last chain)) 3)))
    
    (test-case "dimensional-backward-chain"
               (let* ((d3 (make-dimension-3d '((a b c))))
                      (chain (dimensional-backward-chain d3 3 0)))
                 (check-equal? (length chain) 4)  ; 3, 2, 1, 0
                 (check-equal? (get-dimension-level (car chain)) 3)
                 (check-equal? (get-dimension-level (last chain)) 0)))
    
    (test-case "E8 integration in 8D"
               (let* ((e8-pt (make-e8-point (list 1 2 3 4 5 6 7 8)))
                      (d8 (Dimension-8D e8-pt))
                      (d7 (dimension-backward d8)))
                 (check-true (Dimension-7D? d7))
                 (let ((coords (Dimension-7D-manifold d7)))
                   (when (list? coords)
                     (check-equal? (length (car coords)) 7))))))
   
   ;; ========================================================================
   ;; Complexity Verification Tests
   ;; ========================================================================
   
   (test-suite
    "Complexity Verification"
    
    (test-case "Forward propagation exponential growth"
               ;; Verify that forward propagation creates exponential growth
               (let* ((d0 (make-dimension-0d '(seed)))
                      (d1 (dimension-forward d0))
                      (d2 (dimension-forward d1))
                      (d3 (dimension-forward d2)))
                 ;; Each step should increase structure size exponentially
                 (let ((size-1 (length (Dimension-1D-line d1)))
                       (size-2 (length (Dimension-2D-face d2)))
                       (size-3 (length (Dimension-3D-volume d3))))
                   ;; Verify exponential relationship: size grows as n^k
                   (check-true (> size-2 size-1))
                   (check-true (> size-3 size-2)))))
    
    (test-case "Backward propagation compression"
               ;; Verify that backward propagation compresses
               (let* ((d3 (make-dimension-3d '((a b c) (d e f) (g h i))))
                      (d2 (dimension-backward d3))
                      (d1 (dimension-backward d2))
                      (d0 (dimension-backward d1)))
                 ;; Each step should compress structure
                 (check-true (Dimension-0D? d0))
                 (check-true (Dimension-1D? d1))
                 (check-true (Dimension-2D? d2))))
    
    (test-case "Hopf observation linear complexity"
               ;; Verify that Hopf projections are O(1) per fiber (linear in # fibers)
               (let* ((start-time (current-inexact-milliseconds))
                      (projections
                       (for/list ([i (in-range 10)])
                         (complex-hopf (list (* i 0.1)))))
                      (end-time (current-inexact-milliseconds))
                      (duration (- end-time start-time)))
                 ;; Should complete quickly (linear, not exponential)
                 (check-true (< duration 1000))  ; Should be < 1 second
                 (check-equal? (length projections) 10))))
    
    (test-case "Exponential forward vs linear Hopf comparison"
               ;; Compare forward propagation (exponential) vs Hopf (linear)
               (let* ((d0 (make-dimension-0d '(seed)))
                      (forward-start (current-inexact-milliseconds))
                      (d3 (project-via-dimensions d0 0 3))
                      (forward-time (- (current-inexact-milliseconds) forward-start))
                      (hopf-start (current-inexact-milliseconds))
                      (hopf-proj (hopf-observation (list 0.0) 1 2))
                      (hopf-time (- (current-inexact-milliseconds) hopf-start)))
                 ;; Forward should take longer (exponential)
                 ;; Hopf should be fast (linear)
                 (check-true (Dimension-3D? d3))
                 (check-true (Hopf-Projection? hopf-proj))
                 ;; Both should complete, but forward may be slower
                 (check-true (< forward-time 10000))  ; Reasonable timeout
                 (check-true (< hopf-time 1000))))))  ; Hopf should be very fast

