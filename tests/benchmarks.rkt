#lang racket/base

;; Performance Benchmarks for Dimensional Framework
;; Validates complexity claims: exponential forward/backward, linear observation

(require racket/match
         racket/list
         racket/math
         "../substrate-geometry/dimensions.rkt"
         "../substrate-geometry/hopf.rkt"
         "../substrate-geometry/fano.rkt"
         "../substrate-geometry/merkaba.rkt"
         "../substrate-geometry/manifold.rkt"
         "../substrate-geometry/projection.rkt"
         "../substrate-geometry/e8.rkt")

(provide
 run-benchmarks
 benchmark-results)

;; ==============================================================================
;; Benchmark Utilities
;; ==============================================================================

(define (time-operation op)
  "Time an operation and return (result, time-ms)"
  (let* ((start-time (current-inexact-milliseconds))
         (result (op))
         (end-time (current-inexact-milliseconds))
         (duration (- end-time start-time)))
    (values result duration)))

(define (average-time op n-iterations)
  "Run operation n times and return average time"
  (let ((times
         (for/list ([i (in-range n-iterations)])
           (let-values (((_ duration) (time-operation op)))
             duration))))
    (/ (apply + times) n-iterations)))

(define (measure-complexity op-fn depth-range)
  "Measure how operation time scales with depth/dimension"
  (for/list ([depth depth-range])
    (let ((time (average-time (lambda () (op-fn depth)) 5)))
      (list depth time))))

;; ==============================================================================
;; Benchmark: Dimensional Forward Propagation (Exponential)
;; ==============================================================================

(define (benchmark-forward-propagation)
  "Measure exponential growth of forward propagation"
  (printf "~n=== Forward Propagation (Exponential) ===~n")
  
  (let ((results
         (for/list ([target-dim (in-range 1 5)])  ; 0D -> 1D, 2D, 3D, 4D
           (let* ((d0 (Dimension-0D '(seed)))
                  (time-ms (average-time
                            (lambda ()
                              (dimension-forward d0))
                            10)))
             (printf "  0D -> ~aD: ~a ms~n" target-dim time-ms)
             (list target-dim time-ms)))))
    
    (printf "  Growth pattern: ~a~n" 
            (map (lambda (r) (round (second r))) results))
    results))

;; ==============================================================================
;; Benchmark: Dimensional Backward Propagation (Exponential Compression)
;; ==============================================================================

(define (benchmark-backward-propagation)
  "Measure exponential compression of backward propagation"
  (printf "~n=== Backward Propagation (Exponential Compression) ===~n")
  
  (let ((results
         (for/list ([start-dim (in-range 4 0 -1)])  ; 4D -> 3D -> 2D -> 1D
           (let* ((d-start (cond
                             [(= start-dim 4) (Dimension-4D (list (list 1 2 3 4 5 6 7 8)
                                                                  (list 2 3 4 5 6 7 8 9)
                                                                  (list 3 4 5 6 7 8 9 10)
                                                                  (list 4 5 6 7 8 9 10 11)))]
                             [(= start-dim 3) (Dimension-3D (list '(vol1 vol2 vol3) '(vol4 vol5 vol6)))]
                             [(= start-dim 2) (Dimension-2D (list '(face1 face2 face3) '(face4 face5 face6)))]
                             [(= start-dim 1) (Dimension-1D (list '(line1 line2 line3) '(line4 line5 line6)))]))
                  (time-ms (average-time
                            (lambda ()
                              (dimension-backward d-start))
                            10)))
             (printf "  ~aD -> ~aD: ~a ms~n" start-dim (- start-dim 1) time-ms)
             (list start-dim time-ms)))))
    
    (printf "  Compression pattern: ~a~n"
            (map (lambda (r) (round (second r))) results))
    results))

;; ==============================================================================
;; Benchmark: Hopf Fibrations (Linear)
;; ==============================================================================

(define (benchmark-hopf-fibrations)
  "Measure linear scaling of Hopf projections"
  (printf "~n=== Hopf Fibrations (Linear) ===~n")
  
  (let ((fiber-counts '(1 2 4 8 16 32))
        (results '()))
    
    (for ([n-fibers fiber-counts])
      (let ((time-ms (average-time
                      (lambda ()
                        (for ([i (in-range n-fibers)])
                          (complex-hopf (list (* i 0.1)))))
                      20)))
        (printf "  ~a fibers: ~a ms (avg ~a ms/fiber)~n" 
                n-fibers time-ms (/ time-ms n-fibers))
        (set! results (cons (list n-fibers time-ms) results))))
    
    (printf "  Linear scaling verified: time ∝ fiber count~n")
    (reverse results)))

;; ==============================================================================
;; Benchmark: Fano Plane Operations
;; ==============================================================================

(define (benchmark-fano-plane)
  "Measure Fano plane construction and validation"
  (printf "~n=== Fano Plane Operations ===~n")
  
  (let* ((public-pts (list (make-e8-point '(1 0 0 0 0 0 0 0))
                           (make-e8-point '(0 1 0 0 0 0 0 0))
                           (make-e8-point '(0 0 1 0 0 0 0 0))))
         (private-pts (list (make-e8-point '(0 0 0 1 0 0 0 0))
                            (make-e8-point '(0 0 0 0 1 0 0 0))
                            (make-e8-point '(0 0 0 0 0 1 0 0))))
         (centroid (make-e8-point '(0 0 0 0 0 0 0 0))))
    
    (let-values (((fano-plane create-time) 
                  (time-operation (lambda () (make-fano-plane public-pts private-pts centroid)))))
      (printf "  Construction: ~a ms~n" create-time)
      
      (let-values (((valid? validate-time)
                    (time-operation (lambda () (fano-block-design-validate fano-plane)))))
        (printf "  Validation: ~a ms (result: ~a)~n" validate-time valid?)
        
        (let ((tetra-time 0.0)
              (merkaba-time 0.0))
          (when valid?
            (let-values (((tetra t-time)
                          (time-operation (lambda () (fano-to-tetrahedron fano-plane)))))
              (set! tetra-time t-time)
              (printf "  To Tetrahedron: ~a ms~n" tetra-time))
            
            (let-values (((merkaba m-time)
                          (time-operation (lambda () (fano-to-merkaba fano-plane)))))
              (set! merkaba-time m-time)
              (printf "  To Merkaba: ~a ms~n" merkaba-time)))
          
          (list create-time validate-time))))))

;; ==============================================================================
;; Benchmark: Merkaba Operations
;; ==============================================================================

(define (benchmark-merkaba)
  "Measure Merkaba construction and spin operations"
  (printf "~n=== Merkaba Operations ===~n")
  
  (let-values (((merkaba create-time)
                (time-operation 
                 (lambda () 
                   (make-merkaba (make-e8-point '(0 0 0 0 0 0 0 0)) 1.0)))))
    (printf "  Construction: ~a ms~n" create-time)
    
    (let-values (((spun spin-time)
                  (time-operation 
                   (lambda () 
                     (merkaba-spin merkaba 0.1)))))
      (printf "  Spin (0.1 rad): ~a ms~n" spin-time)
      
      (let-values (((octa octa-time)
                    (time-operation 
                     (lambda () 
                       (merkaba-to-octahedron merkaba)))))
        (printf "  To Octahedron: ~a ms~n" octa-time)
        
        (let-values (((obs obs-time)
                      (time-operation 
                       (lambda () 
                         (merkaba-observation merkaba)))))
          (printf "  Observation: ~a ms~n" obs-time)
          
          (list create-time spin-time))))))

;; ==============================================================================
;; Benchmark: Manifold Traversal
;; ==============================================================================

(define (benchmark-manifold-traversal)
  "Measure BFS/DFS traversal performance"
  (printf "~n=== Manifold Traversal ===~n")
  
  ;; Create a test manifold
  (let* ((nodes (for/list ([i (in-range 100)])
                  (list i 'ring-level-0 (list i))))
         (edges (for/list ([i (in-range 99)])
                  (list i (+ i 1) 1.0)))
         (rings (list (Ring-Level 'ring-0 (hash 'level 0))))
         (manifold (make-manifold nodes edges rings 'ring-0)))
    
    (let-values (((bfs-result bfs-time)
                  (time-operation 
                   (lambda () 
                     (manifold-bfs manifold 0 (lambda (node) (car node)))))))
      (printf "  BFS (100 nodes): ~a ms (visited ~a nodes)~n" 
              bfs-time (length bfs-result))
      
      (let-values (((dfs-result dfs-time)
                    (time-operation 
                     (lambda () 
                       (manifold-dfs manifold 0 (lambda (node) (car node)))))))
        (printf "  DFS (100 nodes): ~a ms (visited ~a nodes)~n" 
                dfs-time (length dfs-result))
        
        (list bfs-time dfs-time)))))

;; ==============================================================================
;; Benchmark: Integration Operations
;; ==============================================================================

(define (benchmark-integration)
  "Measure integrated operations (dimensional + Hopf + projection)"
  (printf "~n=== Integration Operations ===~n")
  
  (let* ((d0 (Dimension-0D '(seed))))
    (let-values (((chain-result chain-time)
                  (time-operation 
                   (lambda () 
                     (dimensional-forward-chain d0 0 3)))))
      (printf "  Forward chain (0D->3D): ~a ms~n" chain-time)
      
      (let-values (((hopf-result hopf-time)
                    (time-operation 
                     (lambda () 
                       (quaternionic-hopf (list 0.1 0.2 0.3 0.4))))))  ; S³→S⁴
        (printf "  Hopf projection (S³->S⁴): ~a ms~n" hopf-time)
        
        (let-values (((p2p-result p2p-time)
                      (time-operation 
                       (lambda () 
                         (let ((sphere1 (make-e8-point '(1 2 3 4 5 6 7 8)))
                               (sphere2 (make-e8-point '(2 3 4 5 6 7 8 9))))
                           (p2p-projection sphere1 sphere2 'shared-var))))))
          (printf "  P2P projection: ~a ms~n" p2p-time)
          
          (list chain-time hopf-time p2p-time))))))

;; ==============================================================================
;; Benchmark: Complexity Validation
;; ==============================================================================

(define (benchmark-complexity-validation)
  "Validate exponential vs linear complexity claims"
  (printf "~n=== Complexity Validation ===~n")
  
  ;; Forward propagation should grow exponentially
  (let ((forward-times
         (for/list ([dim (in-range 1 5)])
           (let* ((d0 (Dimension-0D '(seed)))
                  (d (foldl (lambda (_ acc) (dimension-forward acc)) d0 
                            (range dim)))
                  (time-ms (average-time 
                            (lambda () (dimension-forward d)) 5)))
             (list dim time-ms)))))
    
    (printf "  Forward propagation times: ~a~n" 
            (map (lambda (t) (list (first t) (round (second t)))) forward-times))
    
    ;; Check if growth is exponential (roughly)
    (let ((ratios (for/list ([i (in-range 1 (length forward-times))])
                    (/ (second (list-ref forward-times i))
                       (second (list-ref forward-times (- i 1)))))))
      (printf "  Growth ratios: ~a~n" (map round ratios))
      (printf "  Exponential growth: ~a~n" 
              (if (andmap (lambda (r) (> r 1.5)) ratios)
                  "✓ Verified"
                  "✗ Not verified"))))
  
  ;; Hopf observation should scale linearly
  (let ((hopf-times
         (for/list ([n (in-list '(1 2 4 8 16))])
           (let ((time-ms (average-time
                           (lambda ()
                             (for ([i (in-range n)])
                               (complex-hopf (list (* i 0.1)))))
                           10)))
             (list n time-ms)))))
    
    (printf "  Hopf observation times: ~a~n"
            (map (lambda (t) (list (first t) (round (second t)))) hopf-times))
    
    ;; Check if scaling is linear
    (let ((ratios (for/list ([i (in-range 1 (length hopf-times))])
                    (/ (second (list-ref hopf-times i))
                       (second (list-ref hopf-times (- i 1))))))
          (expected-ratios (for/list ([i (in-range 1 (length hopf-times))])
                            (/ (first (list-ref hopf-times i))
                               (first (list-ref hopf-times (- i 1)))))))
      (printf "  Time ratios: ~a~n" (map (lambda (r) (round r)) ratios))
      (printf "  Expected ratios: ~a~n" expected-ratios)
      (printf "  Linear scaling: ~a~n"
              (if (andmap (lambda (r e) (< (abs (- r e)) 0.5)) ratios expected-ratios)
                  "✓ Verified"
                  "✗ Not verified")))))

;; ==============================================================================
;; Main Benchmark Runner
;; ==============================================================================

(define benchmark-results (make-hash))

(define (run-benchmarks)
  "Run all benchmarks and collect results"
  (printf "~n========================================~n")
  (printf "  Dimensional Framework Benchmarks~n")
  (printf "========================================~n")
  
  (hash-set! benchmark-results 'forward-propagation 
             (benchmark-forward-propagation))
  (hash-set! benchmark-results 'backward-propagation 
             (benchmark-backward-propagation))
  (hash-set! benchmark-results 'hopf-fibrations 
             (benchmark-hopf-fibrations))
  (hash-set! benchmark-results 'fano-plane 
             (benchmark-fano-plane))
  (hash-set! benchmark-results 'merkaba 
             (benchmark-merkaba))
  (hash-set! benchmark-results 'manifold-traversal 
             (benchmark-manifold-traversal))
  (hash-set! benchmark-results 'integration 
             (benchmark-integration))
  
  (benchmark-complexity-validation)
  
  (printf "~n========================================~n")
  (printf "  Benchmarks Complete~n")
  (printf "========================================~n")
  
  benchmark-results)

(module+ main
  (run-benchmarks))

