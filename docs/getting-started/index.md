---
layout: default
title: Getting Started
description: Installation and quick start guide for the Epistemic Observability Engine
nav_order: 2
has_children: true
---

# Getting Started

Welcome to the Epistemic Observability Engine! This guide will help you get up and running quickly.

## What You'll Learn

- How to install the system
- How to start the server
- Your first examples
- Next steps

## Prerequisites

- **Racket** (version 8.0 or later)
- Basic familiarity with Racket/Scheme (helpful but not required)
- Command line access

## Quick Installation

```bash
# Install Racket dependencies
raco pkg install base rackunit-lib math-lib net-lib web-server-lib json crypto-lib

# Build the package
raco pkg install .

# Verify installation
racket -e "(require \"kernel-spec.rkt\") (displayln \"Installation successful!\")"
```

## Start the Server

```bash
# Start JSON-RPC server (default port 8080)
racket main.rkt

# Or specify a custom port
racket main.rkt 9000
```

The server will start and be available at `http://localhost:8080/`

## Your First Example

### Example 1: Natural Language Interface

```racket
(require "substrate-logic/nl-interface.rkt")

;; Speak to the Logos: natural language → geometry
(let ((result (speak-to-logos "create a cube")))
  (let ((state (car result))
        (geometric-output (cdr result)))
    (printf "State: ~a\n" state)
    (printf "E8-Point: ~a\n" (E8-Point-coords geometric-output))))
```

### Example 2: Test Observability Formula

```racket
(require "substrate-observability/parameterize.rkt")

(let ((vec (make-epistemic-vector 1.0 2.0 1.0 4.0))
      (vertex-counts (list 10 100 1000 10000)))
  (map (lambda (v)
         (let ((state (parameterize-observability vec v)))
           (* (Epistemic-Vector-uk vec)
              (Observable-State-phi-multiplier state))))
       vertex-counts))
;; Result: Values grow slowly (logarithmically), not exponentially
```

### Example 3: RPC API Call

```bash
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "speak_to_logos",
    "params": {"input": "create a tetrahedron"},
    "id": 1
  }'
```

## Next Steps

1. **[Installation Guide](installation.md)** - Detailed installation instructions
2. **[Quick Start Tutorial](quick-start.md)** - Step-by-step tutorial
3. **[First Steps](first-steps.md)** - Common tasks and patterns
4. **[API Reference](../users/api-reference.md)** - Complete API documentation
5. **[Use Cases](../users/use-cases.md)** - Real-world applications

## Need Help?

- Check the [User Documentation](../users/) for API reference and examples
- See [Developer Documentation](../developers/) for architecture details
- Review [Research Documentation](../researchers/) for mathematical foundations

## What's Next?

Once you're comfortable with the basics:

- Explore the [Natural Language Interface](../users/api-reference.md#logos-methods)
- Learn about [Geometric Operations](../theory/exceptional-lie-groups.md)
- Understand the [8-Tuple Isomorphism](../researchers/8-tuple-correspondence.md)
- Read about [Practical Applications](../users/use-cases.md)

