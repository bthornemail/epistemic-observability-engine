---
layout: default
title: For Developers
description: Developer documentation for the Epistemic Observability Engine
nav_order: 6
has_children: true
---

# For Developers

Documentation for developers working on the Epistemic Observability Engine - architecture, contributing, and testing.

## Quick Links

- **[Architecture](architecture.md)** - System architecture and design
- **[Contributing](contributing.md)** - How to contribute
- **[Testing](testing.md)** - Testing guide

## System Overview

The Epistemic Observability Engine is a Racket-based system organized into 4 core packages:

### Package Structure

```
epistemic-observability-engine/
├── substrate-core/          # Package A: Core primitives
├── substrate-geometry/      # Package B: Geometric operations
├── substrate-logic/        # Package C: Logic and NLP
├── substrate-observability/ # Package D: Observability (CRITICAL)
├── rpc/                     # JSON-RPC interface
└── tests/                   # Test suite
```

### Key Components

1. **Kernel Specification** (`kernel-spec.rkt`) - Single source of truth for all contracts
2. **JSON-RPC Server** (`rpc/server.rkt`) - External interface
3. **Test Suite** (`tests/`) - Comprehensive integration tests

## Development Setup

### Prerequisites

- Racket 8.0 or later
- Git
- Basic familiarity with Racket/Scheme

### Setup

```bash
# Clone repository
git clone https://github.com/your-username/epistemic-observability-engine.git
cd epistemic-observability-engine

# Install dependencies
raco pkg install base rackunit-lib math-lib net-lib web-server-lib json crypto-lib

# Build package
raco pkg install .

# Run tests
racket tests/all-tests.rkt
```

## Architecture

See [Architecture Guide](architecture.md) for:
- Package organization
- Module dependencies
- Design patterns
- Extension points

## Contributing

See [Contributing Guide](contributing.md) for:
- Code style guidelines
- Pull request process
- Testing requirements
- Documentation standards

## Testing

See [Testing Guide](testing.md) for:
- Running tests
- Writing new tests
- Test coverage
- Integration testing

## Code Organization

### Core Principles

1. **Single Source of Truth**: All contracts in `kernel-spec.rkt`
2. **Exact Arithmetic**: No floating-point errors
3. **Content Addressing**: SHA-256 hashing throughout
4. **Provenance Tracking**: Merkle DAG for all operations
5. **Geometric Native**: All operations use E8 geometry

### Module Dependencies

- `kernel-spec.rkt` → All packages (defines contracts)
- `substrate-core` → No dependencies (foundation)
- `substrate-geometry` → `substrate-core`
- `substrate-logic` → `substrate-core`, `substrate-geometry`
- `substrate-observability` → All packages (CRITICAL)

## Extension Points

### Adding New Geometric Operations

1. Define in `substrate-geometry/`
2. Add contract to `kernel-spec.rkt`
3. Implement exact arithmetic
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

## Related Documentation

- **[User Documentation](../users/)** - API reference and examples
- **[Research Documentation](../researchers/)** - Mathematical foundations
- **[Theory](../theory/)** - Theoretical principles

