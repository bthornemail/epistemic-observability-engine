#lang racket/base

;; Čech Complex Constructor
;; Constructs nerve N(U) from open cover of scope regions
;; Part of H¹ Cohomology Calculator

(require "scope-topology.rkt"
         racket/contract
         racket/list
         racket/set)

(provide
 (contract-out
  [build-cech-complex (-> (listof open-set?) (listof simplex?))]
  [compute-nerve (-> (listof open-set?) (listof simplex?))]
  [simplex? (-> any/c boolean?)]
  [intersection->simplex-with-sets (-> (listof integer?) integer? (listof open-set?) simplex?)]
  [compute-all-intersections (-> (listof open-set?) (listof (listof integer?)))])
 Simplex
 Simplex-vertices
 Simplex-dimension
 Simplex-bindings)

;; Simplex structure
(struct Simplex (vertices dimension bindings) #:transparent)

;; Type predicate
(define (simplex? x) (Simplex? x))

;; Compute all intersections of open sets
(define (compute-all-intersections open-sets)
  "Compute all non-empty intersections of open sets"
  (let ((intersections '()))
    ;; For each subset of open sets, check if intersection is non-empty
    (for* ([n (in-range 1 (add1 (length open-sets)))])
      (for-each (lambda (indices)
                  (let* ((sets (map (lambda (i) (list-ref open-sets i)) indices))
                         (common-bindings (foldl (lambda (s acc)
                                                  (set-intersect acc (list->set (Open-Set-visible-bindings s))))
                                                (list->set (Open-Set-visible-bindings (car sets)))
                                                (cdr sets))))
                    (when (not (set-empty? common-bindings))
                      (set! intersections (cons indices intersections)))))
                (combinations (length open-sets) n)))
    (reverse intersections)))

;; Generate all combinations of size k from n elements
(define (combinations n k)
  "Generate all combinations of size k from {0, 1, ..., n-1}"
  (cond
    [(= k 0) '(())]
    [(= k n) (list (range n))]
    [(> k n) '()]
    [else
     (let ((with-first (map (lambda (combo) (cons 0 combo))
                           (combinations (sub1 n) (sub1 k))))
           (without-first (combinations (sub1 n) k)))
       (append with-first
               (map (lambda (combo) (map add1 combo)) without-first)))]))


;; Convert intersection to simplex (with open-sets parameter)
(define (intersection->simplex-with-sets indices dimension open-sets)
  "Convert intersection indices to simplex with explicit open-sets"
  (let* ((sets (map (lambda (i) (list-ref open-sets i)) indices))
         (common-bindings (foldl (lambda (s acc)
                                  (set-intersect acc (list->set (Open-Set-visible-bindings s))))
                                (list->set (Open-Set-visible-bindings (car sets)))
                                (cdr sets))))
    (Simplex indices dimension (set->list common-bindings))))

;; Build Čech complex from scope cover
(define (build-cech-complex scope-cover)
  "Construct nerve N(U) from open cover of scope regions"
  (let* ((intersections (compute-all-intersections scope-cover))
         (simplices (map (lambda (indices)
                          (let ((dimension (sub1 (length indices))))
                            (intersection->simplex-with-sets indices dimension scope-cover)))
                        intersections)))
    simplices))

;; Compute nerve of open cover
(define (compute-nerve open-sets)
  "Nerve of open cover: vertices = sets, edges = intersections"
  (build-cech-complex open-sets))

