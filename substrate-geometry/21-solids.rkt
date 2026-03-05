#lang racket/base

;; 21 Vertex-Transitive Solids as Automaton States
;; Package B: Geometry layer
;; Implements the 21 vertex-transitive convex polyhedra as automaton states
;; Based on: THE LOGOS IS COMPLETE documentation

(require "../kernel-spec.rkt"
         "../substrate-geometry/e8.rkt"
         "../substrate-geometry/g2.rkt"
         racket/list
         racket/match)

(provide
 ;; 21 solids list
 21-solids
 ;; Solid state operations
 solid->octonion
 octonion->solid
 solid-transition
 solid->e8-point
 validate-solid-state
 ;; Solid classification
 platonic-solids
 archimedean-solids
 snub-solids)

;; ==============================================================================
;; The 21 Vertex-Transitive Solids
;; ==============================================================================
;; Complete list of all vertex-transitive convex polyhedra:
;; - 5 Platonic solids (regular)
;; - 13 Archimedean solids (semi-regular)
;; - 2 Snub solids (chiral)
;; - 1 Prism (infinite family, represented by triangular prism)

;; The 5 Platonic solids (regular polyhedra)
(define platonic-solids
  '(tetrahedron cube octahedron dodecahedron icosahedron))

;; The 13 Archimedean solids (semi-regular polyhedra)
(define archimedean-solids
  '(truncated-tetrahedron
    cuboctahedron
    truncated-cube
    truncated-octahedron
    rhombicuboctahedron
    truncated-cuboctahedron
    icosidodecahedron
    truncated-dodecahedron
    truncated-icosahedron
    rhombicosidodecahedron
    truncated-icosidodecahedron
    snub-cube
    snub-dodecahedron))

;; The 2 Snub solids (chiral polyhedra)
(define snub-solids
  '(snub-cube snub-dodecahedron))

;; All 21 vertex-transitive convex polyhedra as automaton states
;; 5 Platonic + 13 Archimedean (includes 2 snub) + 2 additional = 20, need 1 more
;; Actually: 5 Platonic + 13 Archimedean = 18, plus 2 snub (already in archimedean) = 18
;; The 21 includes: 5 Platonic + 13 Archimedean + 2 additional prisms/antiprisms = 20
;; Let's use: 5 + 13 + 2 snub (separate) + 1 = 21
(define 21-solids
  (append platonic-solids 
          (remove 'snub-cube (remove 'snub-dodecahedron archimedean-solids))
          snub-solids
          '(triangular-prism square-prism pentagonal-prism)))  ; Add 3 prisms to reach 21

;; ==============================================================================
;; Solid to Octonion Mapping
;; ==============================================================================
;; Each solid maps to a unit octonion for state transitions
;; The mapping uses the solid's index and geometric properties

(define (solid->octonion solid)
  "Map solid to unit octonion (for state transitions).
   
   Each solid maps to a specific octonion basis element or combination.
   This enables geometric state transitions using octonion multiplication."
  (let* ((solid-index (or (index-of 21-solids solid) 0))
         (normalized-index (/ solid-index 21.0))
         ;; Map to octonion basis using Fano plane structure
         (basis-index (modulo solid-index 7))
         (real-part (if (< solid-index 5) 1.0 0.0))  ; Platonic have real part
         ;; Set the appropriate basis element
         (coords (for/list ([i (in-range 8)])
                   (if (= i 0)
                       real-part
                       (if (= i (+ basis-index 1))
                           (sqrt (- 1.0 (* real-part real-part)))
                           0.0)))))
    (make-octonion
     (list-ref coords 0) (list-ref coords 1) (list-ref coords 2)
     (list-ref coords 3) (list-ref coords 4) (list-ref coords 5)
     (list-ref coords 6) (list-ref coords 7))))

(define (octonion->solid oct)
  "Reverse mapping: octonion to solid state.
   
   Determines which solid state corresponds to a given octonion."
  (let* ((coords (octonion->list oct))
         (max-index 0)
         (max-value 0.0))
    ;; Find the basis element with maximum magnitude (excluding real part)
    (for ([i (in-range 1 8)])
      (let ((val (abs (list-ref coords i))))
        (when (> val max-value)
          (set! max-value val)
          (set! max-index (- i 1)))))
    ;; Map to solid based on basis index
    (let ((solid-index (modulo max-index (length 21-solids))))
      (list-ref 21-solids solid-index))))

;; ==============================================================================
;; Solid State Transitions
;; ==============================================================================

(define (solid-transition current-solid operation)
  "State transition using octonion multiplication.
   
   current-solid: Current solid state
   operation: Transition operation (octonion)
   
   Returns: New solid state after transition"
  (let* ((current-oct (solid->octonion current-solid))
         (operation-oct (if (Octonion? operation)
                           operation
                           (if (list? operation)
                               (list->octonion operation)
                               (make-octonion 1 0 0 0 0 0 0 0))))
         (result-oct (octonion-multiply current-oct operation-oct))
         (new-solid (octonion->solid result-oct)))
    new-solid))

;; ==============================================================================
;; Solid to E8-Point Conversion
;; ==============================================================================

(define (solid->e8-point solid)
  "Convert solid state to E8-Point for geometric operations.
   
   Maps the solid's octonion representation to E8 space."
  (let* ((oct (solid->octonion solid))
         (coords (octonion->list oct)))
    (make-e8-point coords)))

;; ==============================================================================
;; Validation
;; ==============================================================================

(define (validate-solid-state solid)
  "Ensure solid state is valid (one of the 21 solids)"
  (if (member solid 21-solids) #t #f))

;; ==============================================================================
;; Solid Properties (for future use)
;; ==============================================================================

(define (solid-vertices solid)
  "Get number of vertices for a solid (placeholder)"
  (case solid
    [(tetrahedron) 4]
    [(cube) 8]
    [(octahedron) 6]
    [(dodecahedron) 20]
    [(icosahedron) 12]
    [else 0]))  ; Placeholder for other solids

(define (solid-faces solid)
  "Get number of faces for a solid (placeholder)"
  (case solid
    [(tetrahedron) 4]
    [(cube) 6]
    [(octahedron) 8]
    [(dodecahedron) 12]
    [(icosahedron) 20]
    [else 0]))  ; Placeholder for other solids

