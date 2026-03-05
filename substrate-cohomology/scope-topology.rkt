#lang racket/base

;; Scope Topology Builder
;; Constructs scope topology from bindings (Zariski topology = Lexical scope)
;; Part of H¹ Cohomology Calculator

(require "binding-algebra.rkt"
         "../substrate-geometry/e8.rkt"
         racket/contract
         racket/list
         racket/set
         racket/string)

(provide
 (contract-out
  [build-scope-topology (-> (listof binding?) scope-topology?)]
  [scope-cover (-> scope-topology? (listof open-set?))]
  [zariski-open-set (-> binding? scope-topology? open-set?)]
  [scope-intersection (-> (listof open-set?) (listof intersection?))]
  [scope-topology? (-> any/c boolean?)]
  [open-set? (-> any/c boolean?)]
  [intersection? (-> any/c boolean?)])
 Scope-Topology
 Scope-Topology-bindings
 Scope-Topology-open-sets
 Scope-Topology-intersections
 Open-Set
 Open-Set-id
 Open-Set-binding
 Open-Set-scope
 Open-Set-visible-bindings)

;; Scope topology structure
(struct Scope-Topology (bindings open-sets intersections) #:transparent)

;; Open set (Zariski open set D(f))
(struct Open-Set (id binding scope visible-bindings) #:transparent)

;; Intersection of open sets
(struct Intersection (sets bindings) #:transparent)

;; Type predicates
(define (scope-topology? x) (Scope-Topology? x))
(define (open-set? x) (Open-Set? x))
(define (intersection? x) (Intersection? x))

;; Build scope topology from bindings
(define (build-scope-topology bindings)
  "Build scope topology from bindings"
  (let* ((open-sets (map (lambda (binding)
                          (zariski-open-set binding
                                           (Scope-Topology bindings '() '())))
                        bindings))
         (intersections (scope-intersection open-sets)))
    (Scope-Topology bindings open-sets intersections)))

;; Create open cover of scope regions
(define (scope-cover topology)
  "Create open cover of scope regions"
  (Scope-Topology-open-sets topology))

;; Zariski open set D(f) = scope where binding f is visible
(define (zariski-open-set binding topology)
  "Create Zariski open set for binding (scope where binding is visible)"
  (let* ((binding-scope (Binding-scope binding))
         (visible-bindings (filter (lambda (b)
                                   (or (string-prefix? (Binding-scope b) binding-scope)
                                       (string-prefix? binding-scope (Binding-scope b))
                                       (equal? (Binding-scope b) binding-scope)))
                                 (Scope-Topology-bindings topology))))
    (Open-Set (format "~a-~a" (Binding-name binding) (Binding-scope binding))
              binding
              binding-scope
              visible-bindings)))

;; Compute intersections of open sets
(define (scope-intersection open-sets)
  "Compute all intersections of open sets"
  (let ((intersections '()))
    (for* ([i (in-range (length open-sets))]
           [j (in-range (add1 i) (length open-sets))])
      (let* ((set-i (list-ref open-sets i))
             (set-j (list-ref open-sets j))
             (common-bindings (set-intersect (list->set (Open-Set-visible-bindings set-i))
                                            (list->set (Open-Set-visible-bindings set-j)))))
        (when (not (set-empty? common-bindings))
          (set! intersections
                (cons (Intersection (list i j)
                                   (set->list common-bindings))
                      intersections)))))
    intersections))

