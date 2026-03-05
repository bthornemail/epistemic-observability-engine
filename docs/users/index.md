---
layout: default
title: For Users
description: User documentation for the Epistemic Observability Engine
nav_order: 3
has_children: true
---

# For Users

Documentation for users of the Epistemic Observability Engine - API reference, use cases, and practical examples.

## Quick Links

- **[API Reference](api-reference.md)** - Complete JSON-RPC 2.0 API documentation
- **[Use Cases](use-cases.md)** - Real-world applications and examples
- **[Examples](examples.md)** - Code examples and patterns

## What Can You Do?

The Epistemic Observability Engine enables:

### 1. Natural Language Interface

Convert natural language commands to geometric operations:

```racket
(speak-to-logos "create a golden snubbed dodecahedron")
;; Returns: Geometric state with φ-scaling
```

### 2. Observability Monitoring

Maintain bounded uncertainty in large systems:

```racket
(parameterize-observability vec vertex-count)
;; Returns: Observable state with UK * φ(V) applied
```

### 3. Geometric Operations

Work with 21 vertex-transitive solids and exceptional Lie groups:

```racket
(solid->octonion 'cube)
;; Returns: Octonion representation of cube
```

### 4. Universal Constants

Use physical constants as measurement basis:

```racket
(constant->octonion 'c)
;; Returns: Speed of light as octonion
```

## Getting Started

1. **[Installation](../getting-started/installation.md)** - Install the system
2. **[Quick Start](../getting-started/quick-start.md)** - Your first examples
3. **[API Reference](api-reference.md)** - Explore the API

## Common Tasks

- [Process natural language commands](api-reference.md#speak_to_logos)
- [Monitor observability](use-cases.md#observability-monitoring)
- [Work with geometric states](api-reference.md#geometric-operations)
- [Use universal constants](api-reference.md#universal-constants)

## Need Help?

- Check the [Getting Started Guide](../getting-started/) for basics
- See [Developer Documentation](../developers/) for architecture
- Review [Research Documentation](../researchers/) for theory

