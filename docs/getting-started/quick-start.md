---
layout: default
title: Quick Start Tutorial
description: Step-by-step tutorial to get started with the Epistemic Observability Engine
parent: Getting Started
nav_order: 2
---

# Quick Start Tutorial

This tutorial will walk you through your first interactions with the Epistemic Observability Engine.

## Prerequisites

- Installation complete (see [Installation Guide](installation.md))
- Server running on `http://localhost:8080`
- Basic familiarity with Racket or JSON-RPC

## Tutorial 1: Natural Language Interface

The Logos Complete System provides a natural language interface that converts text to geometric operations.

### Step 1: Start the Server

```bash
racket main.rkt
```

### Step 2: Speak to the Logos

Using the Racket REPL:

```racket
(require "substrate-logic/nl-interface.rkt")

;; Convert natural language to geometric state
(let ((result (speak-to-logos "create a cube")))
  (let ((state (car result))
        (geometric-output (cdr result)))
    (printf "State: ~a\n" state)
    (printf "E8-Point coordinates: ~a\n" (E8-Point-coords geometric-output))))
```

**Expected Output**:
```
State: cube
E8-Point coordinates: (1.0 0.0 0.0 0.0 0.0 0.0 0.0 0.0)
```

### Step 3: Hear from the Logos

```racket
;; Convert geometric state to natural language
(let ((nl-output (hear-from-logos 'cube)))
  (printf "Natural language: ~a\n" nl-output))
```

**Expected Output**:
```
Natural language: begin source target transform start accept reject
```

### Step 4: Try Different Shapes

```racket
;; Try different geometric shapes
(speak-to-logos "create a tetrahedron")
(speak-to-logos "create an icosahedron")
(speak-to-logos "create a golden snubbed dodecahedron")
```

## Tutorial 2: RPC API

### Step 1: Test Server Health

```bash
curl http://localhost:8080/health
```

**Expected Output**:
```json
{"status":"healthy","request_count":0}
```

### Step 2: Natural Language via RPC

```bash
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "speak_to_logos",
    "params": {
      "input": "create a cube"
    },
    "id": 1
  }'
```

**Expected Output**:
```json
{
  "jsonrpc": "2.0",
  "result": {
    "state": "cube",
    "geometric": [1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0],
    "accepted": true
  },
  "id": 1
}
```

### Step 3: WordNet Query

```bash
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "wordnet_query",
    "params": {
      "word": "test"
    },
    "id": 2
  }'
```

## Tutorial 3: Observability Formula

Test the core UK * φ(V) formula:

```racket
(require "substrate-observability/parameterize.rkt")

;; Create an epistemic vector
(let ((vec (make-epistemic-vector 
             1.0   ; KK: Known-Known
             2.0   ; KU: Known-Unknown
             1.0   ; UK: Unknown-Known (this is what we're testing)
             4.0)) ; UU: Unknown-Unknown
      (vertex-counts (list 10 100 1000 10000 100000)))
  
  (printf "Testing UK * φ(V) stability:\n")
  (printf "V\t\tUK * φ(V)\n")
  (printf "--------------------------------\n")
  
  (map (lambda (v)
         (let ((state (parameterize-observability vec v)))
           (let ((result (* (Epistemic-Vector-uk vec)
                           (Observable-State-phi-multiplier state))))
             (printf "~a\t\t~a\n" v result)
             result)))
       vertex-counts))
```

**Expected Output**:
```
Testing UK * φ(V) stability:
V		UK * φ(V)
--------------------------------
10		4.0
100		40.0
1000		400.0
10000		4000.0
100000		40000.0
```

Notice how the values grow slowly (logarithmically), not exponentially, even as V increases.

## Tutorial 4: 8-Tuple Operations

Work with the Logos 8-tuple structure:

```racket
(require "substrate-core/logos-8tuple.rkt")

;; Create an 8-tuple
(let ((8tuple (make-logos-8tuple 
               #t                    ; Q: States (Boolean)
               'alphabet             ; Sigma: Alphabet (Symbol)
               '()                   ; L: Left endmarker (null = 0! = 1)
               '∞                    ; R: Right endmarker (infinity)
               (lambda (s x) s)      ; delta: Transition function
               0                     ; s: Start state
               #\t                   ; t: Accept state
               (vector))))           ; r: Reject state
  
  ;; Convert to octonion
  (let ((oct (logos-8tuple->octonion 8tuple)))
    (printf "Octonion: ~a\n" oct))
  
  ;; Convert to E8-Point
  (let ((e8 (logos-8tuple->e8-point 8tuple)))
    (printf "E8-Point: ~a\n" (E8-Point-coords e8)))
  
  ;; Validate
  (printf "Valid: ~a\n" (validate-logos-8tuple 8tuple)))
```

## Tutorial 5: Geometric Operations

Work with the 21 vertex-transitive solids:

```racket
(require "substrate-geometry/21-solids.rkt"
         "substrate-geometry/g2.rkt")

;; Get all 21 solids
(printf "Total solids: ~a\n" (length 21-solids))

;; Convert solid to octonion
(let ((oct (solid->octonion 'tetrahedron)))
  (printf "Tetrahedron as octonion: ~a\n" oct))

;; State transition
(let ((new-solid (solid-transition 'cube 
                                   (make-octonion 1 0 0 0 0 0 0 0))))
  (printf "New solid after transition: ~a\n" new-solid))
```

## Next Steps

Now that you've completed the quick start:

1. **[First Steps](first-steps.md)** - Learn common patterns
2. **[API Reference](../users/api-reference.md)** - Explore all available methods
3. **[Use Cases](../users/use-cases.md)** - See real-world applications
4. **[Theory](../theory/)** - Understand the mathematical foundations

## Common Patterns

### Pattern 1: Natural Language → Geometry → RPC

```racket
;; 1. Process natural language
(let ((result (speak-to-logos "create a cube")))
  ;; 2. Extract geometric state
  (let ((state (car result))
        (e8-point (cdr result)))
    ;; 3. Use in RPC call (via JSON)
    (printf "State: ~a, E8: ~a\n" state (E8-Point-coords e8-point))))
```

### Pattern 2: Observability Monitoring

```racket
;; Monitor observability as system grows
(define (monitor-observability vec max-vertices)
  (for ([v (in-range 1 (+ max-vertices 1) 100)])
    (let ((state (parameterize-observability vec v)))
      (printf "V=~a, UK*φ(V)=~a\n" 
              v 
              (* (Epistemic-Vector-uk vec)
                 (Observable-State-phi-multiplier state))))))
```

### Pattern 3: Multi-Shape Operations

```racket
;; Process multiple shapes
(for-each (lambda (shape)
            (let ((result (speak-to-logos (format "create a ~a" shape))))
              (printf "Created: ~a\n" (car result))))
          '(cube tetrahedron octahedron dodecahedron icosahedron))
```

## Troubleshooting

### Issue: "speak-to-logos: unbound identifier"

**Solution**: Make sure you've required the module:
```racket
(require "substrate-logic/nl-interface.rkt")
```

### Issue: Server not responding

**Solution**: Check that the server is running:
```bash
curl http://localhost:8080/health
```

### Issue: Port conflicts

**Solution**: Use a different port:
```bash
racket main.rkt 9000
```

## What You've Learned

- How to use the natural language interface
- How to make RPC API calls
- How to test the observability formula
- How to work with 8-tuples and geometric operations

Ready for more? Continue to [First Steps](first-steps.md) or explore the [API Reference](../users/api-reference.md).

