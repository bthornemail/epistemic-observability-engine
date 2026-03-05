#lang racket/base

;; JSON-RPC Handlers
;; RPC Interface Layer
;; Implements handlers for canonicalize, grant-access, evaluate-q

(require "../kernel-spec.rkt"
         "../substrate-core/logos-8tuple.rkt"
         "../substrate-geometry/weyl.rkt"
         "../substrate-geometry/e8.rkt"
         "../substrate-geometry/f4.rkt"
         "../substrate-geometry/e7.rkt"
         "../substrate-geometry/g2.rkt"
         "../substrate-geometry/h4.rkt"
         "../substrate-geometry/projection.rkt"
         "../substrate-geometry/inverse.rkt"
         "../substrate-logic/access-control.rkt"
         "../substrate-logic/nl-interface.rkt"
         "../substrate-observability/qstar.rkt"
         "../substrate-observability/parameterize.rkt"
         "../substrate-zk/circuit.rkt"
         "../substrate-zk/field-selection.rkt"
         "../substrate-cohomology/binding-algebra.rkt"
         "../substrate-cohomology/scope-topology.rkt"
         "../substrate-cohomology/cech-complex.rkt"
         "../substrate-cohomology/chain-complex.rkt"
         "../substrate-cohomology/cohomology.rkt"
         "../substrate-cohomology/validation.rkt"
         "../substrate-cohomology/mch-framework.rkt"
         "../substrate-cohomology/merkaba-primitives.rkt"
         "../utils/errors.rkt"
         "../utils/validation.rkt"
         racket/date
         json)

(provide
 handle-rpc-canonicalize
 handle-rpc-grant-access
 handle-rpc-evaluate-q
 handle-rpc-resolve-name
 handle-rpc-audit-role
 handle-rpc-register-semantic
 ;; F₄ RPC Methods
 handle-rpc-project-to-f4
 handle-rpc-f4-distance
 handle-rpc-render-24cell
 ;; E₇ RPC Methods
 handle-rpc-project-to-e7-56
 handle-rpc-e7-generation-distance
 ;; G₂ RPC Methods
 handle-rpc-update-uk-state
 handle-rpc-octonion-multiply
 ;; H₄ RPC Methods
 handle-rpc-zoom-role
 handle-rpc-render-600cell
 ;; ZK-STARK RPC Methods
 handle-rpc-zk-canonicalize
 handle-rpc-zk-verify
 ;; Logos Natural Language Interface RPC Methods
 handle-rpc-speak-to-logos
 handle-rpc-hear-from-logos
 handle-rpc-wordnet-query
 handle-rpc-2afa-simulate
 handle-rpc-logos-8tuple
 ;; H¹ Cohomology RPC Methods
 handle-rpc-h1-extract-binding-algebra
 handle-rpc-h1-build-scope-topology
 handle-rpc-h1-build-cech-complex
 handle-rpc-h1-build-chain-complex
 handle-rpc-h1-compute-h1
 handle-rpc-h1-compute-cyclomatic-complexity
 handle-rpc-h1-validate-hypothesis
 ;; MCH Framework RPC Methods
 handle-rpc-mch-ascend
 handle-rpc-mch-hopflift
 handle-rpc-mch-merkaba-primitive
 handle-rpc-mch-octonionic-closure)

;; Handle RPC canonicalize request
(define (handle-rpc-canonicalize vec)
  "Canonicalize E8 vector to dominant chamber"
  (handle-errors
   (lambda ()
     (let* ((valid-vec (validate-e8-point vec))
            (simple-roots (map (lambda (coords)
                                (let ((point (make-e8-point coords)))
                                  (Simple-Root point (e8-point-norm-sq point))))
                             (e8-get-simple-roots)))
            (canonical (canonicalize-to-dominant valid-vec simple-roots)))
       canonical))))

;; Handle RPC grant access request
(define (handle-rpc-grant-access agent-vec resource-vec)
  "Grant access from agent to resource based on geometric RBAC"
  (handle-errors
   (lambda ()
     (let* ((agent-point (validate-e8-point agent-vec))
            (resource-point (validate-e8-point resource-vec))
            (agent-path (E8-Point-coords agent-point))
            (role-cid "default-role")  ; Placeholder - would look up actual role
            (expiry (+ (get-current-seconds) 3600)))  ; 1 hour expiry
       (make-access-grant agent-path role-cid expiry)))))

;; Handle RPC evaluate Q* request (enhanced with semantic lookup)
(define (handle-rpc-evaluate-q vec-or-role action-or-resource)
  "Evaluate Q* optimization for given vector/role and action/resource.
   Supports both E8-Point and semantic role names."
  (handle-errors
   (lambda ()
     (let* ((point (if (E8-Point? vec-or-role)
                      vec-or-role
                      (or (semantic-lookup vec-or-role)
                          (validate-e8-point vec-or-role))))
            (resource-point (if (string? action-or-resource)
                              (or (semantic-lookup action-or-resource)
                                  (error (format "Unknown resource: ~a" action-or-resource)))
                              (validate-e8-point action-or-resource)))
            (actions (list "read" "write"))
            (result (optimize-action point actions)))
       result))))

;; Handle RPC resolve name request
(define (handle-rpc-resolve-name name)
  "Resolve a semantic name to its E8-Point and provenance path"
  (handle-errors
   (lambda ()
     (let* ((point (semantic-lookup name)))
       (if (not point)
           (raise-validation-error (format "Semantic name not found: ~a" name))
           (let ((path (get-role-provenance-path point)))
             (hasheq 'name name
                     'point (E8-Point-coords point)
                     'path (map (lambda (root)
                                  (hasheq 'coords (E8-Point-coords (Simple-Root-vector root))
                                          'length-sq (Simple-Root-length-sq root)))
                                path))))))))

;; Handle RPC audit role request
(define (handle-rpc-audit-role role-name)
  "Audit a role by returning its delegation reflection chain"
  (handle-errors
   (lambda ()
     (let* ((point (semantic-lookup role-name)))
       (if (not point)
           (raise-validation-error (format "Role not found: ~a" role-name))
           (let ((path (get-role-provenance-path point)))
             (hasheq 'role role-name
                     'delegation-path (map (lambda (root)
                                            (hasheq 'coords (E8-Point-coords (Simple-Root-vector root))
                                                    'length-sq (Simple-Root-length-sq root)))
                                          path)
                     'depth (length path))))))))

;; Handle RPC register semantic request
(define (handle-rpc-register-semantic name vec)
  "Register a semantic name for an E8-Point"
  (handle-errors
   (lambda ()
     (let* ((point (validate-e8-point vec))
            (registered (register-semantic name point)))
       (hasheq 'name name
               'point (E8-Point-coords registered)
               'registered #t)))))

;; Helper: Get current Unix timestamp
(require racket/date)
(define (get-current-seconds)
  "Get current Unix timestamp"
  (date->seconds (current-date)))

;; ==============================================================================
;; F₄ RPC Methods
;; ==============================================================================

(define (handle-rpc-project-to-f4 e8-point)
  "Project E8 point to F4 coordinates (4D observable projection)"
  (handle-errors
   (lambda ()
     (let* ((valid-point (validate-e8-point e8-point))
            (f4-point (project-e8-to-f4 valid-point)))
       (hasheq 'f4-coords (F4-Point-coords f4-point)
               'norm-sq (F4-Point-norm-sq f4-point))))))

(define (handle-rpc-f4-distance role1 role2)
  "Compute F4 distance between two roles for intuitive RBAC"
  (handle-errors
   (lambda ()
     (let* ((point1 (if (E8-Point? role1) role1 (validate-e8-point role1)))
            (point2 (if (E8-Point? role2) role2 (validate-e8-point role2)))
            (distance (f4-rbac-distance point1 point2)))
       (hasheq 'distance distance
               'role1 (E8-Point-coords point1)
               'role2 (E8-Point-coords point2))))))

(define (handle-rpc-render-24cell state)
  "Return 24-cell visualization data for State Presentation Agent"
  (handle-errors
   (lambda ()
     (let* ((e8-point (if (E8-Point? state) state (validate-e8-point state)))
            (f4-point (project-e8-to-f4 e8-point))
            (vertices (f4-construct-roots)))  ; 24-cell vertices from F4 roots
       (hasheq 'vertices (take vertices 24)
               'f4-projection (F4-Point-coords f4-point)
               'edges 96
               'faces 96)))))

;; ==============================================================================
;; E₇ RPC Methods
;; ==============================================================================

(define (handle-rpc-project-to-e7-56 e8-point)
  "Project E8 point to E7 56D fundamental representation (3 generations + Higgs)"
  (handle-errors
   (lambda ()
     (let* ((valid-point (validate-e8-point e8-point))
            (e7-56-vec (project-e8-to-e7-56 valid-point)))
       (hasheq 'e7-56-coords (E7-56-Vector-coords e7-56-vec)
               'dimension 56)))))

(define (handle-rpc-e7-generation-distance role1 role2)
  "Compute E7 distance representing generation gap in particle physics model"
  (handle-errors
   (lambda ()
     (let* ((point1 (if (E8-Point? role1) role1 (validate-e8-point role1)))
            (point2 (if (E8-Point? role2) role2 (validate-e8-point role2)))
            (e7-vec1 (project-e8-to-e7-56 point1))
            (e7-vec2 (project-e8-to-e7-56 point2))
            (distance (e7-56-distance e7-vec1 e7-vec2)))
       (hasheq 'generation-distance distance
               'role1 (E8-Point-coords point1)
               'role2 (E8-Point-coords point2))))))

;; ==============================================================================
;; G₂ RPC Methods
;; ==============================================================================

(define (handle-rpc-update-uk-state current-state neighborhood-state)
  "Update Unknown-Known state using G₂-structured octonion multiplication (non-associative)"
  (handle-errors
   (lambda ()
     (let* ((current-oct (if (Octonion? current-state)
                            current-state
                            (state->octonion current-state)))
            (neighbor-oct (if (Octonion? neighborhood-state)
                             neighborhood-state
                             (state->octonion neighborhood-state)))
            (updated (update-uk-state current-oct neighbor-oct)))
       (hasheq 'updated-state (octonion->list updated)
               'non-associative #t)))))

(define (handle-rpc-octonion-multiply a b)
  "Direct octonion multiplication (non-associative: (a·b)·c ≠ a·(b·c))"
  (handle-errors
   (lambda ()
     (let* ((oct-a (if (Octonion? a) a (list->octonion a)))
            (oct-b (if (Octonion? b) b (list->octonion b)))
            (result (octonion-multiply oct-a oct-b)))
       (hasheq 'result (octonion->list result)
               'non-associative #t)))))

;; ==============================================================================
;; H₄ RPC Methods
;; ==============================================================================

(define (handle-rpc-zoom-role role-path depth)
  "Infinite delegation drilldown using H₄ golden-ratio fractality (600-cell)"
  (handle-errors
   (lambda ()
     (let* ((base-point (if (E8-Point? role-path) role-path (validate-e8-point role-path)))
            (f4-base (project-e8-to-f4 base-point))
            (600-cell-vertices (get-600cell-vertices))
            ;; Golden-ratio interpolation for zoom
            (zoomed (h4-geodesic f4-base (make-f4-point (first 600-cell-vertices)) depth)))
       (hasheq 'zoomed-coords (F4-Point-coords zoomed)
               'depth depth
               '600-cell-vertex-count 120)))))

(define (handle-rpc-render-600cell state)
  "Return 600-cell visualization data for meditative/ceremonial use (golden-ratio)"
  (handle-errors
   (lambda ()
     (let* ((e8-point (if (E8-Point? state) state (validate-e8-point state)))
            (f4-point (project-e8-to-f4 e8-point))
            (vertices (get-600cell-vertices)))
       (hasheq 'vertices vertices
               'vertex-count 120
               'edges 720
               'faces 1200
               'cells 600
               'golden-ratio golden-ratio)))))

;; ==============================================================================
;; ZK-STARK RPC Methods
;; ==============================================================================

(define (handle-rpc-zk-canonicalize params)
  "ZK canonicalization with proof generation.
   
   Parameters: {\"vector\": [x1, x2, ..., x8], \"field_bits\": 256}
   Returns: {\"canonical\": [...], \"proof\": {...}, \"f_max\": 0.00886}"
  (handle-errors
   (lambda ()
     (let* ((vec (hash-ref params 'vector))
            (field-bits (hash-ref params 'field_bits 256))
            (e8-vec (if (E8-Point? vec) vec (validate-e8-point vec)))
            (field (find-suitable-prime field-bits))
            (result (zk-canonicalization-protocol e8-vec field))
            (canonical-vec (car result))
            (proof (cdr result)))
       (hasheq 'canonical (if (F4-Point? canonical-vec)
                             (F4-Point-coords canonical-vec)
                             (if (E8-Point? canonical-vec)
                                 (E8-Point-coords canonical-vec)
                                 canonical-vec))
               'proof (hasheq 'trace-length (length (ZK-Proof-trace proof))
                             'f-max (ZK-Proof-f-max proof)
                             'field (ZK-Proof-field proof)
                             'commitments (ZK-Proof-commitments proof))
               'f-max (ZK-Proof-f-max proof))))))

(define (handle-rpc-zk-verify params)
  "Verify ZK-STARK proof.
   
   Parameters: {\"proof\": {...}, \"input\": [...], \"output\": [...]}
   Returns: {\"valid\": true/false, \"f_max_bound\": 0.00886}"
  (handle-errors
   (lambda ()
     (let* ((proof-data (hash-ref params 'proof))
            (input-vec (hash-ref params 'input))
            (output-vec (hash-ref params 'output))
            (e8-input (if (E8-Point? input-vec) input-vec (validate-e8-point input-vec)))
            (e8-output (if (E8-Point? output-vec) output-vec (validate-e8-point output-vec)))
            (field (hash-ref proof-data 'field))
            (trace (hash-ref proof-data 'trace '()))
            (f-max (hash-ref proof-data 'f-max))
            (constraints (hash-ref proof-data 'constraints '()))
            (commitments (hash-ref proof-data 'commitments))
            ;; Reconstruct proof object
            (proof (ZK-Proof e8-input e8-output trace constraints f-max field commitments))
            (is-valid (verify-proof proof)))
       (hasheq 'valid is-valid
               'f-max-bound f-max)))))

;; ==============================================================================
;; Logos Natural Language Interface RPC Methods
;; ==============================================================================

(define (handle-rpc-speak-to-logos input)
  "Natural language input → geometric output.
   
   Parameters: {\"input\": \"natural language text\"}
   Returns: {\"state\": ..., \"geometric\": [...], \"accepted\": true/false}"
  (handle-errors
   (lambda ()
     (let* ((input-text (if (hash? input) (hash-ref input 'input "") input))
            (result (speak-to-logos input-text))
            (final-state (car result))
            (geometric-output (cdr result)))
       (hasheq
        'state (if (symbol? final-state) (symbol->string final-state) final-state)
        'geometric (E8-Point-coords geometric-output)
        'accepted #t)))))

(define (handle-rpc-hear-from-logos state)
  "Geometric state → natural language output.
   
   Parameters: {\"state\": \"solid-name\"} or E8-Point
   Returns: {\"output\": \"natural language text\"}"
  (handle-errors
   (lambda ()
     (let* ((state-symbol (if (hash? state)
                             (string->symbol (hash-ref state 'state "point"))
                             (if (symbol? state) state 'point)))
            (output (hear-from-logos state-symbol)))
       (hasheq
        'output output
        'state (if (symbol? state-symbol) (symbol->string state-symbol) state-symbol))))))

(define (handle-rpc-wordnet-query word)
  "WordNet lookup and Fano mapping.
   
   Parameters: {\"word\": \"word-to-query\"}
   Returns: {\"fano-point\": 1-7, \"word\": \"representative-word\"}"
  (handle-errors
   (lambda ()
     (let* ((word-str (if (hash? word) (hash-ref word 'word "") word))
            (word-sym (if (string? word-str) (string->symbol word-str) word-str))
            (fano-id (wordnet->fano word-sym))
            (representative (fano->wordnet fano-id)))
       (hasheq
        'word (if (string? word-str) word-str (symbol->string word-sym))
        'fano-point fano-id
        'representative-word (symbol->string representative))))))

(define (handle-rpc-2afa-simulate params)
  "Direct 2AFA simulation.
   
   Parameters: {\"input\": [...], \"automaton\": \"logos\"}
   Returns: {\"final-state\": ..., \"accepted\": true/false}"
  (handle-errors
   (lambda ()
     (let* ((input (hash-ref params 'input '()))
            (automaton-type (hash-ref params 'automaton "logos"))
            (automaton (if (string=? automaton-type "logos")
                         (make-logos-2afa)
                         (make-logos-2afa)))  ; Default to Logos
            (result (run-2afa automaton input))
            (final-state (car result))
            (accepted (cdr result)))
       (hasheq
        'final-state (if (symbol? final-state) (symbol->string final-state) final-state)
        'accepted accepted)))))

(define (handle-rpc-logos-8tuple params)
  "8-tuple operations.
   
   Parameters: {\"operation\": \"create|convert|validate\", ...}
   Returns: 8-tuple representation or validation result"
  (handle-errors
   (lambda ()
     (let* ((operation (hash-ref params 'operation "create"))
            (result (case operation
                     [("create" "make")
                      (let* ((Q (hash-ref params 'Q #t))
                            (Sigma (hash-ref params 'Sigma 'default))
                            (L (hash-ref params 'L '()))
                            (R (hash-ref params 'R '∞))
                            (delta (hash-ref params 'delta (lambda (x y) (cons x y))))
                            (s (hash-ref params 's 0))
                            (t (hash-ref params 't #\t))
                            (r (hash-ref params 'r (vector))))
                       (make-logos-8tuple Q Sigma L R delta s t r))]
                     [("convert" "to-octonion")
                      (let ((8tuple (hash-ref params '8tuple #f)))
                        (if 8tuple
                            (logos-8tuple->octonion 8tuple)
                            (error "8-tuple required for conversion")))]
                     [("to-e8" "to-e8-point")
                      (let ((8tuple (hash-ref params '8tuple #f)))
                        (if 8tuple
                            (logos-8tuple->e8-point 8tuple)
                            (error "8-tuple required for conversion")))]
                     [("validate")
                      (let ((8tuple (hash-ref params '8tuple #f)))
                        (if 8tuple
                            (validate-logos-8tuple 8tuple)
                            (error "8-tuple required for validation")))]
                     [else (error (format "Unknown operation: ~a" operation))])))
       (if (Logos-8Tuple? result)
           (hasheq
            '8tuple (hasheq
                    'Q (Logos-8Tuple-Q result)
                    'Sigma (Logos-8Tuple-Sigma result)
                    'L (Logos-8Tuple-L result)
                    'R (Logos-8Tuple-R result)
                    'delta "procedure"
                    's (Logos-8Tuple-s result)
                    't (Logos-8Tuple-t result)
                    'r (Logos-8Tuple-r result))
            'validated (validate-logos-8tuple result))
           (if (Octonion? result)
               (hasheq 'octonion (octonion->list result))
               (if (E8-Point? result)
                   (hasheq 'e8-point (E8-Point-coords result))
                   (hasheq 'result result))))))))

;; ==============================================================================
;; H¹ Cohomology RPC Handlers
;; ==============================================================================

;; Handle RPC extract binding algebra
(define (handle-rpc-h1-extract-binding-algebra code)
  "Extract binding algebra from R5RS code"
  (handle-errors
   (lambda ()
     (let ((binding-algebra (extract-binding-algebra code)))
       (hasheq 'bindings (map (lambda (b)
                               (hasheq 'name (if (symbol? (Binding-name b))
                                                (symbol->string (Binding-name b))
                                                (Binding-name b))
                                      'params (map (lambda (p)
                                                    (if (symbol? p)
                                                        (symbol->string p)
                                                        p))
                                                  (Binding-params b))
                                      'scope (Binding-scope b)
                                      'type (if (symbol? (Binding-type b))
                                               (symbol->string (Binding-type b))
                                               (Binding-type b))))
                             (Binding-Algebra-bindings binding-algebra))
               'ring (hasheq 'elements (length (Commutative-Ring-elements (Binding-Algebra-ring binding-algebra)))))))))

;; Handle RPC build scope topology
(define (handle-rpc-h1-build-scope-topology bindings-json)
  "Build scope topology from bindings"
  (handle-errors
   (lambda ()
     ;; Convert JSON bindings back to Binding structs (simplified)
     (let ((bindings (map (lambda (b-json)
                           (Binding (string->symbol (hash-ref b-json 'name))
                                   (map string->symbol (hash-ref b-json 'params))
                                   (hash-ref b-json 'body)
                                   (hash-ref b-json 'scope)
                                   (string->symbol (hash-ref b-json 'type))))
                         bindings-json))
           (topology (build-scope-topology bindings)))
       (hasheq 'bindings (length bindings)
               'open-sets (length (Scope-Topology-open-sets topology))
               'intersections (length (Scope-Topology-intersections topology)))))))

;; Handle RPC build Čech complex
(define (handle-rpc-h1-build-cech-complex topology-json)
  "Build Čech complex from scope topology"
  (handle-errors
   (lambda ()
     ;; Simplified: build from open sets
     (let ((open-sets (hash-ref topology-json 'open-sets '()))
           (cech (if (empty? open-sets)
                    '()
                    (build-cech-complex open-sets))))
       (hasheq 'simplices (length cech)
               'max-dimension (if (empty? cech)
                                 0
                                 (apply max (map Simplex-dimension cech))))))))

;; Handle RPC build chain complex
(define (handle-rpc-h1-build-chain-complex cech-json)
  "Build chain complex from Čech complex"
  (handle-errors
   (lambda ()
     (let ((simplices (hash-ref cech-json 'simplices '()))
           (C0 (build-0-chains simplices))
           (C1 (build-1-chains simplices))
           (C2 (build-2-chains simplices)))
       (hasheq 'C0 (length C0)
               'C1 (length C1)
               'C2 (length C2))))))

;; Handle RPC compute H¹
(define (handle-rpc-h1-compute-h1 cech-json)
  "Compute H¹ cohomology from Čech complex"
  (handle-errors
   (lambda ()
     (let ((simplices (hash-ref cech-json 'simplices '()))
           (h1 (compute-h1 simplices)))
       (hasheq 'h1 h1
               'beta1 h1
               'betti-numbers (hasheq 'b0 (compute-betti-number 0 simplices)
                                     'b1 h1
                                     'b2 (compute-betti-number 2 simplices)))))))

;; Handle RPC compute cyclomatic complexity
(define (handle-rpc-h1-compute-cyclomatic-complexity code)
  "Compute cyclomatic complexity V(G)"
  (handle-errors
   (lambda ()
     (let ((vg (compute-cyclomatic-complexity code)))
       (hasheq 'vg vg
               'edges 0  ; Placeholder
               'nodes 0  ; Placeholder
               'components 1)))))

;; Handle RPC validate hypothesis
(define (handle-rpc-h1-validate-hypothesis code k)
  "Validate H¹ = V(G) - k hypothesis"
  (handle-errors
   (lambda ()
     (let ((result (validate-h1-hypothesis code k)))
       (hasheq 'h1 (Validation-Result-h1 result)
               'vg (Validation-Result-vg result)
               'k k
               'expected (Validation-Result-expected result)
               'matches (Validation-Result-matches? result)
               'error (Validation-Result-error result))))))

;; ==============================================================================
;; MCH Framework RPC Handlers
;; ==============================================================================

;; Helper: Convert simplices to JSON
(define (simplices->json simplices)
  "Convert list of simplices to JSON format"
  (map (lambda (s)
         (hasheq 'vertices (Simplex-vertices s)
                 'dimension (Simplex-dimension s)
                 'bindings (Simplex-bindings s)))
       simplices))

;; Helper: Convert JSON to simplices
(define (json->simplices json-data)
  "Convert JSON to list of simplices"
  (map (lambda (s-json)
         (Simplex (hash-ref s-json 'vertices)
                  (hash-ref s-json 'dimension)
                  (hash-ref s-json 'bindings '())))
       json-data))

;; Helper: Convert Betti numbers to JSON
(define (betti-numbers->json betti)
  "Convert betti-numbers struct to JSON"
  (hasheq 'beta0 (betti-numbers-beta0 betti)
          'beta1 (betti-numbers-beta1 betti)
          'beta2 (betti-numbers-beta2 betti)
          'beta3 (betti-numbers-beta3 betti)
          'beta4 (betti-numbers-beta4 betti)
          'beta5 (betti-numbers-beta5 betti)
          'beta6 (betti-numbers-beta6 betti)
          'beta7 (betti-numbers-beta7 betti)))

;; Helper: Convert MCH result to JSON
(define (mch-result->json result)
  "Convert mch-result struct to JSON"
  (hasheq 'baseH1 (mch-result-base-h1 result)
          'liftedH1 (mch-result-lifted-h1 result)
          'bettiNumbers (betti-numbers->json (mch-result-betti-numbers result))
          'closureLevel (mch-result-closure-level result)
          'octonionicClosure (mch-result-octonionic-closure result)))

;; Handle RPC MCH ascend
(define (handle-rpc-mch-ascend params)
  "Perform full MCH ascent (9-layer Hopf lift with Merkaba primitives)"
  (handle-errors
   (lambda ()
     (let* ((simplices-json (hash-ref params 'simplices '()))
            (simplices (if (empty? simplices-json)
                          '()
                          (json->simplices simplices-json)))
            (options (hash-ref params 'options (hash)))
            (result (mch-ascend simplices #:options options)))
       (mch-result->json result)))))

;; Handle RPC MCH hopflift
(define (handle-rpc-mch-hopflift params)
  "Apply a single Hopf lift to simplices"
  (handle-errors
   (lambda ()
     (let* ((simplices-json (hash-ref params 'simplices '()))
            (simplices (if (empty? simplices-json)
                          '()
                          (json->simplices simplices-json)))
            (layer (hash-ref params 'layer 0))
            (primitive-str (hash-ref params 'primitive #f))
            (primitive (if primitive-str (string->symbol primitive-str) #f)))
       (cond
         [(= layer 9)
          ;; Octonionic lift
          (let ((lifted (hopf-lift-octonionic simplices)))
            (hasheq 'simplices (simplices->json lifted)
                    'bettiChange (hasheq 'beta1 -1 'beta3 1 'beta7 1)
                    'layer layer
                    'primitive primitive-str))]
         [else
          ;; S³→S² lift
          (let ((lifted (hopf-lift-s3-s2 simplices)))
            (hasheq 'simplices (simplices->json lifted)
                    'bettiChange (hasheq 'beta1 1)
                    'layer layer
                    'primitive primitive-str))])))))

;; Handle RPC MCH merkaba primitive
(define (handle-rpc-mch-merkaba-primitive params)
  "Add a Merkaba primitive to simplices"
  (handle-errors
   (lambda ()
     (let* ((simplices-json (hash-ref params 'simplices '()))
            (simplices (if (empty? simplices-json)
                          '()
                          (json->simplices simplices-json)))
            (primitive-str (hash-ref params 'primitive))
            (primitive (string->symbol primitive-str))
            (lifted (add-merkaba-primitive simplices primitive)))
       (hasheq 'simplices (simplices->json lifted)
               'primitive primitive-str
               'bettiChange (cond
                             [(member primitive '(tetrahedron cube octahedron dodecahedron icosahedron))
                              (hasheq 'beta1 1)]
                             [(member primitive '(snub-cube snub-dodecahedron))
                              (hasheq 'beta1 -1 'beta3 1 'beta7 1)]
                             [else (hasheq)]))))))

;; Handle RPC MCH octonionic closure
(define (handle-rpc-mch-octonionic-closure params)
  "Compute octonionic closure (final chiral transformation)"
  (handle-errors
   (lambda ()
     (let* ((simplices-json (hash-ref params 'simplices '()))
            (simplices (if (empty? simplices-json)
                          '()
                          (json->simplices simplices-json)))
            (lifted (hopf-lift-octonionic simplices))
            (betti (compute-full-homology lifted)))
       (hasheq 'reached #t
               'fanoPlaneEncoding (hasheq 'points '(1 2 3 4 5 6 7)
                                         'lines '((1 2 3) (1 4 5) (1 6 7)
                                                  (2 4 6) (2 5 7)
                                                  (3 4 7) (3 5 6)))
               'g2Symmetry #t
               'exceptionalLieAlgebra "G2"
               'bettiNumbers (betti-numbers->json betti))))))

