#lang info
(define collection "substrate-geometry")
(define deps '("base" "math-lib"))
(define build-deps '("rackunit-lib"))

;; New modules added for 0D-9D dimensional framework:
;; - dimensions.rkt: Core dimensional operations (forward/backward propagation)
;; - hopf.rkt: Hopf fibrations (S¹→S³→S², S³→S⁷→S⁴, S⁷→S¹⁵→S⁸)
;; - fano.rkt: Fano plane block design (7 points, 7 lines, λ=1)
;; - merkaba.rkt: Star tetrahedron (T⁺ ∪ T⁻ → O octahedral sphere)
;; - manifold.rkt: Manifold traversal over ring hierarchies (BFS/DFS)








