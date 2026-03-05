---
layout: default
title: Architecture
description: System architecture and design of the Epistemic Observability Engine
parent: For Developers
nav_order: 1
---

# Architecture

System architecture and design principles of the Epistemic Observability Engine.

## Overview

The system is organized into 4 core packages plus a JSON-RPC interface, all built on a single kernel specification.

## Package Structure

### Package A: `substrate-core`

**Purpose**: Core primitives and foundational structures

**Components**:
- **CBS (Canonical Binary Substrate)**: Content addressing with SHA-256
- **Store**: Content-addressed key-value storage
- **Provenance**: Merkle DAG for computation traces
- **Kernel**: Deterministic scheduler
- **Logos 8-Tuple**: 2DFA ≅ R5RS Types ≅ Octonion 8D isomorphism
- **Factorial Zero**: 0! = 1 foundational principle
- **Float Correspondence**: Virtual 0D/3D ↔ float mapping

**Dependencies**: None (foundation layer)

### Package B: `substrate-geometry`

**Purpose**: Geometric operations and exceptional Lie groups

**Components**:
- **E8 Lattice**: 240 E8 roots
- **Weyl Group**: Reflections and canonicalization
- **Projection**: Dimensional descent chain (E₈ → E₇ → E₆ → F₄ → 4D)
- **F₄ (4D)**: 24-cell projection
- **G₂ (14D)**: Octonion automorphisms
- **E₆ (78D)**: Unification layer
- **E₇ (133D, 56D rep)**: Reality engine
- **H₄ (4D)**: Golden-ratio fractality
- **21 Solids**: Vertex-transitive polyhedra
- **Universal Constants**: Physical constants mapping
- **Hopf Fibrations**: 9-level chain
- **Fano Plane**: Octonion multiplication

**Dependencies**: `substrate-core`

### Package C: `substrate-logic`

**Purpose**: Logic, access control, and natural language processing

**Components**:
- **Dual Pair Classifier**: Adjunction-based dispatch
- **Geometric RBAC**: Access control using E8Point distance
- **Natural Language Interface**: 2AFA over HOAS blackboard
  - `speak-to-logos`: NL → geometry
  - `hear-from-logos`: geometry → NL
  - WordNet integration

**Dependencies**: `substrate-core`, `substrate-geometry`

### Package D: `substrate-observability` (CRITICAL)

**Purpose**: Epistemic observability and optimization

**Components**:
- **Epistemic Vector**: KK/KU/UK/UU tensor
- **Parameterizer**: UK * φ(V) implementation
- **Q* Optimizer**: Cost minimization engine

**Dependencies**: All packages (uses everything)

## Kernel Specification

**File**: `kernel-spec.rkt`

**Purpose**: Single source of truth for all contracts

**Contains**:
- All struct definitions
- All function contracts
- All type specifications
- All invariants

**Principle**: Every implementation must satisfy contracts in `kernel-spec.rkt`

## JSON-RPC Interface

**File**: `rpc/server.rkt`

**Purpose**: External access point

**Methods**:
- Core: `canonicalize`, `grant_access`, `evaluate_q`
- Semantic: `resolve_name`, `audit_role`, `register_semantic`
- Geometric: `project_to_f4`, `f4_distance`, etc.
- Logos: `speak_to_logos`, `hear_from_logos`, etc.

## Design Principles

### 1. Exact Arithmetic

All geometric operations use exact arithmetic:
- No floating-point errors
- Rational numbers where possible
- Exact representation of E8 roots

### 2. Content Addressing

All data is content-addressed:
- SHA-256 hashing
- Merkle DAG structure
- Deterministic canonicalization

### 3. Provenance Tracking

All operations tracked:
- Merkle DAG for computation traces
- Immutable history
- Verifiable execution

### 4. Geometric Native

All operations use E8 geometry:
- E8-Points for all entities
- Weyl group for transformations
- Geometric distance for access control

### 5. Bounded Observability

Core formula: **UK * φ(V)**
- Prevents variance explosion
- Logarithmic growth guarantee
- Provable bounds

## Module Dependencies

```
kernel-spec.rkt (defines all contracts)
    ↓
substrate-core (foundation)
    ↓
substrate-geometry (uses core)
    ↓
substrate-logic (uses core + geometry)
    ↓
substrate-observability (uses all)
    ↓
rpc/server.rkt (exposes via JSON-RPC)
```

## Extension Points

### Adding New Geometric Operations

1. Define in `substrate-geometry/`
2. Add contract to `kernel-spec.rkt`
3. Use exact arithmetic
4. Add tests
5. Update documentation

### Adding New RPC Methods

1. Add handler in `rpc/handlers.rkt`
2. Register in `rpc/server.rkt`
3. Document in `docs/users/api-reference.md`
4. Add tests

### Adding New Observability Features

1. Extend `substrate-observability/`
2. Maintain UK * φ(V) bound
3. Add to `kernel-spec.rkt`
4. Comprehensive tests required

## Testing Architecture

**Structure**:
- Unit tests per module
- Integration tests in `tests/`
- Logos integration tests: `tests/logos-integration-tests.rkt`

**Coverage**:
- All contracts tested
- All RPC methods tested
- All geometric operations tested
- Observability formula verified

## Related Documentation

- **[Contributing](contributing.md)** - How to contribute
- **[Testing](testing.md)** - Testing guide
- **[User Documentation](../users/)** - API reference

