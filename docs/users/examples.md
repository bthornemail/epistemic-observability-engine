---
layout: default
title: Code Examples
description: Practical code examples for using the Epistemic Observability Engine
parent: For Users
nav_order: 3
---

# Code Examples

Practical examples for common tasks with the Epistemic Observability Engine.

## Natural Language Interface

### Example 1: Create Geometric Shapes

```racket
(require "substrate-logic/nl-interface.rkt")

;; Create different shapes via natural language
(let ((shapes '("create a cube"
                "create a tetrahedron"
                "create an icosahedron"
                "create a golden snubbed dodecahedron")))
  (for-each (lambda (cmd)
              (let ((result (speak-to-logos cmd)))
                (printf "Command: ~a\n" cmd)
                (printf "State: ~a\n" (car result))
                (printf "E8-Point: ~a\n\n" 
                        (E8-Point-coords (cdr result)))))
            shapes))
```

### Example 2: Multi-Agent Consensus

```racket
;; Process consensus commands
(let ((consensus-cmd "all agents agree on cube"))
  (let ((result (speak-to-logos consensus-cmd)))
    (printf "Consensus command: ~a\n" consensus-cmd)
    (printf "Final state: ~a\n" (car result))
    (printf "Accepted: ~a\n" #t)))
```

### Example 3: Hear from Logos

```racket
;; Convert geometric states to natural language
(let ((states '(cube tetrahedron octahedron dodecahedron icosahedron)))
  (for-each (lambda (state)
              (let ((nl (hear-from-logos state)))
                (printf "~a → ~a\n" state nl)))
            states))
```

## Observability Monitoring

### Example 1: Basic Monitoring

```racket
(require "substrate-observability/parameterize.rkt")

;; Monitor observability across different vertex counts
(let ((vec (make-epistemic-vector 1.0 2.0 1.0 4.0))
      (vertex-counts (list 10 100 1000 10000 100000)))
  (printf "V\t\tUK * φ(V)\n")
  (printf "--------------------------------\n")
  (for-each (lambda (v)
              (let ((state (parameterize-observability vec v)))
                (let ((result (* (Epistemic-Vector-uk vec)
                                (Observable-State-phi-multiplier state))))
                  (printf "~a\t\t~a\n" v result))))
            vertex-counts))
```

### Example 2: Observability Alerting

```racket
;; Monitor with threshold alerting
(define (monitor-with-alerts vec threshold)
  (lambda (v)
    (let ((state (parameterize-observability vec v)))
      (let ((value (* (Epistemic-Vector-uk vec)
                     (Observable-State-phi-multiplier state))))
        (when (> value threshold)
          (printf "⚠️  ALERT: Observability ~a exceeded threshold ~a at V=~a\n" 
                  value threshold v))
        value))))

;; Usage
(let ((monitor (monitor-with-alerts (make-epistemic-vector 1.0 2.0 1.0 4.0) 1000)))
  (map monitor (list 10 100 1000 10000)))
```

## 8-Tuple Operations

### Example 1: Create and Convert 8-Tuple

```racket
(require "substrate-core/logos-8tuple.rkt")

;; Create an 8-tuple and convert to different representations
(let ((8tuple (make-logos-8tuple 
               #t                    ; Q: States
               'alphabet              ; Sigma: Alphabet
               '()                    ; L: Left endmarker (0! = 1)
               '∞                     ; R: Right endmarker
               (lambda (s x) s)       ; delta: Transition
               0                      ; s: Start
               #\t                    ; t: Accept
               (vector))))            ; r: Reject
  
  ;; Convert to octonion
  (let ((oct (logos-8tuple->octonion 8tuple)))
    (printf "As octonion: ~a\n" oct))
  
  ;; Convert to E8-Point
  (let ((e8 (logos-8tuple->e8-point 8tuple)))
    (printf "As E8-Point: ~a\n" (E8-Point-coords e8)))
  
  ;; Validate
  (printf "Valid: ~a\n" (validate-logos-8tuple 8tuple)))
```

### Example 2: R5RS Type Mapping

```racket
;; Map 8-tuple to R5RS types
(let ((8tuple (make-logos-8tuple #t 'test '() '∞ 
                                  (lambda (x y) (cons x y)) 
                                  0 #\t (vector))))
  (let ((types (logos-8tuple->r5rs-types 8tuple)))
    (printf "R5RS Types: ~a\n" types)))
```

## Geometric Operations

### Example 1: Solid State Transitions

```racket
(require "substrate-geometry/21-solids.rkt"
         "substrate-geometry/g2.rkt")

;; Transition between solids
(let ((solids '(cube octahedron tetrahedron)))
  (for-each (lambda (solid)
              (let ((oct (solid->octonion solid))
                    (e8 (solid->e8-point solid)))
                (printf "~a:\n" solid)
                (printf "  Octonion: ~a\n" oct)
                (printf "  E8-Point: ~a\n" (E8-Point-coords e8))
                (printf "  Valid: ~a\n\n" (validate-solid-state solid))))
            solids))
```

### Example 2: Solid Operations

```racket
;; Apply operations to solids
(let ((operation (make-octonion 0 1 0 0 0 0 0 0)))
  (let ((new-solid (solid-transition 'cube operation)))
    (printf "Cube + operation → ~a\n" new-solid)))
```

## Universal Constants

### Example 1: Constant Mapping

```racket
(require "substrate-geometry/universal-constants.rkt")

;; Work with universal constants
(let ((constants '(c ℏ G φ π e α)))
  (for-each (lambda (const)
              (let ((oct (constant->octonion const))
                    (regime (measurement-regime const))
                    (e8 (constant->e8-point const)))
                (printf "~a:\n" const)
                (printf "  Regime: ~a\n" regime)
                (printf "  Octonion: ~a\n" oct)
                (printf "  E8-Point: ~a\n\n" (E8-Point-coords e8))))
            constants))
```

### Example 2: Regime Detection

```racket
;; Detect physical regime from constant
(let ((regimes (map measurement-regime '(c ℏ G φ π e α))))
  (printf "Regimes: ~a\n" regimes))
;; Output: (relativistic quantum gravitational geometric circular exponential electromagnetic)
```

## RPC API Examples

### Example 1: Health Check

```bash
# Check server health
curl http://localhost:8080/health
```

### Example 2: Natural Language via RPC

```bash
# Process natural language command
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "speak_to_logos",
    "params": {"input": "create a cube"},
    "id": 1
  }'
```

### Example 3: WordNet Query

```bash
# Query WordNet mapping
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "wordnet_query",
    "params": {"word": "test"},
    "id": 2
  }'
```

### Example 4: 8-Tuple Operations

```bash
# Create 8-tuple via RPC
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "logos_8tuple",
    "params": {
      "operation": "create",
      "Q": true,
      "Sigma": "test",
      "L": [],
      "R": "∞",
      "s": 0,
      "t": "t",
      "r": []
    },
    "id": 3
  }'
```

## Integration Examples

### Example 1: Complete Pipeline

```racket
;; Complete pipeline: natural language → geometry → observability
(define (complete-pipeline cmd vertex-count)
  ;; 1. Process natural language
  (let ((result (speak-to-logos cmd)))
    (let ((state (car result))
          (geometry (cdr result)))
      ;; 2. Create epistemic vector from geometry
      (let ((vec (make-epistemic-vector 
                  1.0 2.0 
                  (list-ref (E8-Point-coords geometry) 0)
                  4.0)))
        ;; 3. Apply observability parameterization
        (let ((observable (parameterize-observability vec vertex-count)))
          (hasheq 'command cmd
                  'state state
                  'geometry (E8-Point-coords geometry)
                  'observable observable))))))

;; Usage
(complete-pipeline "create a cube" 1000)
```

### Example 2: Batch Processing

```racket
;; Process multiple commands
(define (batch-process commands)
  (map (lambda (cmd)
         (let ((result (speak-to-logos cmd)))
           (hasheq 'command cmd
                   'state (car result)
                   'geometry (E8-Point-coords (cdr result))
                   'timestamp (current-seconds))))
       commands))

;; Usage
(batch-process '("create a cube"
                 "create a tetrahedron"
                 "create an icosahedron"))
```

## Error Handling

### Example: Safe Processing

```racket
;; Safe processing with error handling
(define (safe-process cmd)
  (with-handlers ([exn? (lambda (e)
                          (printf "Error: ~a\n" (exn-message e))
                          (hasheq 'error (exn-message e)
                                  'command cmd
                                  'success #f))])
    (let ((result (speak-to-logos cmd)))
      (hasheq 'command cmd
              'result result
              'success #t))))

;; Usage
(safe-process "create a cube")
(safe-process "invalid command")  ; Will handle error gracefully
```

## Next Steps

- **[API Reference](api-reference.md)** - Complete API documentation
- **[Use Cases](use-cases.md)** - Real-world applications
- **[Getting Started](../getting-started/)** - Installation and basics

