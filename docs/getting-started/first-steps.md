---
layout: default
title: First Steps
description: Common tasks and patterns for using the Epistemic Observability Engine
parent: Getting Started
nav_order: 3
---

# First Steps

Common tasks and patterns for working with the Epistemic Observability Engine.

## Common Tasks

### Task 1: Process Natural Language Commands

```racket
(require "substrate-logic/nl-interface.rkt")

;; Process a natural language command
(define (process-command cmd)
  (let ((result (speak-to-logos cmd)))
    (let ((state (car result))
          (geometry (cdr result)))
      (printf "Command: ~a\n" cmd)
      (printf "Resulting state: ~a\n" state)
      (printf "Geometric output: ~a\n" (E8-Point-coords geometry))
      result)))

;; Examples
(process-command "create a cube")
(process-command "create a golden snubbed dodecahedron")
(process-command "all agents agree on tetrahedron")
```

### Task 2: Monitor Observability

```racket
(require "substrate-observability/parameterize.rkt")

;; Monitor observability as system grows
(define (monitor-observability vec max-vertices)
  (printf "Monitoring observability (UK * φ(V)):\n")
  (printf "V\t\tUK * φ(V)\n")
  (printf "--------------------------------\n")
  (for ([v (in-range 1 (+ max-vertices 1) 100)])
    (let ((state (parameterize-observability vec v)))
      (let ((result (* (Epistemic-Vector-uk vec)
                      (Observable-State-phi-multiplier state))))
        (printf "~a\t\t~a\n" v result)))))

;; Usage
(let ((vec (make-epistemic-vector 1.0 2.0 1.0 4.0)))
  (monitor-observability vec 10000))
```

### Task 3: Work with 8-Tuples

```racket
(require "substrate-core/logos-8tuple.rkt")

;; Create and manipulate 8-tuples
(define (create-and-convert)
  (let ((8tuple (make-logos-8tuple 
                 #t 'test '() '∞ 
                 (lambda (x y) (cons x y)) 
                 0 #\t (vector))))
    
    ;; Convert to octonion
    (let ((oct (logos-8tuple->octonion 8tuple)))
      (printf "As octonion: ~a\n" oct))
    
    ;; Convert to E8-Point
    (let ((e8 (logos-8tuple->e8-point 8tuple)))
      (printf "As E8-Point: ~a\n" (E8-Point-coords e8)))
    
    ;; Validate
    (printf "Valid: ~a\n" (validate-logos-8tuple 8tuple))))

(create-and-convert)
```

### Task 4: Geometric State Transitions

```racket
(require "substrate-geometry/21-solids.rkt"
         "substrate-geometry/g2.rkt")

;; Transition between geometric states
(define (transition-demo)
  (let ((solids '(cube octahedron tetrahedron dodecahedron icosahedron)))
    (for-each (lambda (solid)
                (let ((oct (solid->octonion solid))
                      (e8 (solid->e8-point solid)))
                  (printf "~a:\n" solid)
                  (printf "  Octonion: ~a\n" oct)
                  (printf "  E8-Point: ~a\n" (E8-Point-coords e8))
                  (printf "  Valid: ~a\n\n" (validate-solid-state solid))))
              solids)))

(transition-demo)
```

### Task 5: Universal Constants

```racket
(require "substrate-geometry/universal-constants.rkt")

;; Work with universal constants
(define (constants-demo)
  (let ((constants '(c ℏ G φ π e α)))
    (for-each (lambda (const)
                (let ((oct (constant->octonion const))
                      (regime (measurement-regime const))
                      (e8 (constant->e8-point const)))
                  (printf "~a:\n" const)
                  (printf "  Regime: ~a\n" regime)
                  (printf "  Octonion: ~a\n" oct)
                  (printf "  E8-Point: ~a\n\n" (E8-Point-coords e8))))
              constants)))

(constants-demo)
```

## Patterns

### Pattern 1: Natural Language Pipeline

```racket
;; Complete pipeline: text → geometry → RPC
(define (nl-pipeline text)
  ;; 1. Process natural language
  (let ((result (speak-to-logos text)))
    (let ((state (car result))
          (geometry (cdr result)))
      ;; 2. Extract information
      (let ((coords (E8-Point-coords geometry)))
        ;; 3. Use in further processing
        (hasheq 'state state
                'geometry coords
                'success #t)))))
```

### Pattern 2: Observability Monitoring

```racket
;; Monitor and alert on observability changes
(define (monitor-with-alerts vec threshold)
  (lambda (v)
    (let ((state (parameterize-observability vec v)))
      (let ((value (* (Epistemic-Vector-uk vec)
                     (Observable-State-phi-multiplier state))))
        (when (> value threshold)
          (printf "ALERT: Observability exceeded threshold at V=~a\n" v))
        value))))
```

### Pattern 3: Batch Processing

```racket
;; Process multiple commands
(define (batch-process commands)
  (map (lambda (cmd)
         (let ((result (speak-to-logos cmd)))
           (hasheq 'command cmd
                   'result (car result)
                   'geometry (E8-Point-coords (cdr result)))))
       commands))

;; Usage
(batch-process '("create a cube"
                 "create a tetrahedron"
                 "create an icosahedron"))
```

## RPC API Patterns

### Pattern 1: Health Check

```bash
# Check server health
curl http://localhost:8080/health
```

### Pattern 2: Natural Language via RPC

```bash
# Process natural language command
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "speak_to_logos",
    "params": {"input": "your command here"},
    "id": 1
  }'
```

### Pattern 3: 8-Tuple Operations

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
    "id": 1
  }'
```

## Best Practices

### 1. Always Validate Input

```racket
(define (safe-speak-to-logos input)
  (if (string? input)
      (speak-to-logos input)
      (error 'safe-speak-to-logos "Input must be a string: ~a" input)))
```

### 2. Handle Errors Gracefully

```racket
(define (safe-process cmd)
  (with-handlers ([exn? (lambda (e)
                          (printf "Error processing ~a: ~a\n" cmd (exn-message e))
                          #f)])
    (speak-to-logos cmd)))
```

### 3. Use Type Checking

```racket
(require "kernel-spec.rkt")

(define (validate-e8-point-safe point)
  (if (E8-Point? point)
      point
      (error 'validate-e8-point-safe "Expected E8-Point: ~a" point)))
```

## Next Steps

- **[API Reference](../users/api-reference.md)** - Complete API documentation
- **[Use Cases](../users/use-cases.md)** - Real-world applications
- **[Architecture](../developers/architecture.md)** - System design
- **[Theory](../theory/)** - Mathematical foundations

