#lang racket/base

;; Chain Complex Builder
;; Builds chain complexes C₀, C₁, C₂ from simplices
;; Part of H¹ Cohomology Calculator

(require "cech-complex.rkt"
         racket/contract
         racket/list
         racket/set)

(provide
 (contract-out
  [build-0-chains (-> (listof simplex?) (listof (listof integer?)))]
  [build-1-chains (-> (listof simplex?) (listof (listof integer?)))]
  [build-2-chains (-> (listof simplex?) (listof (listof integer?)))]
  [boundary-map (-> (listof (listof integer?)) (listof (listof integer?)) (listof (listof integer?)))]
  [incidence-matrix (-> (listof simplex?) (listof (listof integer?)))]))

;; Build 0-chains (vertices/0-simplices)
(define (build-0-chains simplices)
  "Build 0-chains from simplices (vertices)"
  (let ((vertices (set)))
    (for-each (lambda (simplex)
                (when (= (Simplex-dimension simplex) 0)
                  (set! vertices (set-add vertices (car (Simplex-vertices simplex))))))
              simplices)
    (map list (set->list vertices))))

;; Build 1-chains (edges/1-simplices)
(define (build-1-chains simplices)
  "Build 1-chains from simplices (edges)"
  (filter (lambda (chain)
            (= (length chain) 2))
          (map Simplex-vertices
               (filter (lambda (s)
                        (= (Simplex-dimension s) 1))
                      simplices))))

;; Build 2-chains (faces/2-simplices)
(define (build-2-chains simplices)
  "Build 2-chains from simplices (faces)"
  (filter (lambda (chain)
            (= (length chain) 3))
          (map Simplex-vertices
               (filter (lambda (s)
                        (= (Simplex-dimension s) 2))
                      simplices))))

;; Boundary map δⁿ: Cₙ → Cₙ₋₁
(define (boundary-map C-n C-n-minus-1)
  "Compute boundary map from n-chains to (n-1)-chains"
  (map (lambda (n-chain)
         (let ((boundary '()))
           ;; For each n-simplex, compute its boundary (n-1)-simplices
           (for ([i (in-range (length n-chain))])
             (let ((boundary-simplex (list-remove n-chain i)))
               ;; Check if boundary simplex exists in C-n-minus-1
               (when (member boundary-simplex C-n-minus-1 equal?)
                 (set! boundary (cons boundary-simplex boundary)))))
           boundary))
       C-n))

;; Helper: Remove element at index from list
(define (list-remove lst idx)
  "Remove element at index from list"
  (append (take lst idx)
          (drop lst (add1 idx))))

;; Incidence matrix for simplices
(define (incidence-matrix simplices)
  "Compute incidence matrix for simplices"
  (let* ((all-vertices (set))
         (all-edges '())
         (all-faces '()))
    ;; Collect all simplices by dimension
    (for-each (lambda (simplex)
                (let ((dim (Simplex-dimension simplex))
                      (vertices (Simplex-vertices simplex)))
                  (cond
                    [(= dim 0)
                     (set! all-vertices (set-add all-vertices (car vertices)))]
                    [(= dim 1)
                     (set! all-edges (cons vertices all-edges))]
                    [(= dim 2)
                     (set! all-faces (cons vertices all-faces))])))
              simplices)
    
    ;; Build incidence matrix: rows = higher-dim simplices, cols = lower-dim simplices
    (let ((matrix '()))
      ;; Edge-vertex incidence
      (for-each (lambda (edge)
                  (let ((row '()))
                    (for-each (lambda (vertex)
                               (set! row (cons (if (member vertex edge) 1 0) row)))
                             (set->list all-vertices))
                    (set! matrix (cons (reverse row) matrix))))
                all-edges)
      
      ;; Face-edge incidence
      (for-each (lambda (face)
                  (let ((row '()))
                    (for-each (lambda (edge)
                               (let ((edge-in-face? (and (member (car edge) face)
                                                         (member (cadr edge) face))))
                                 (set! row (cons (if edge-in-face? 1 0) row))))
                             all-edges)
                    (set! matrix (cons (reverse row) matrix))))
                all-faces)
      
      (reverse matrix))))

