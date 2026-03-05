---
layout: default
title: Contributing
description: How to contribute to the Epistemic Observability Engine
parent: For Developers
nav_order: 2
---

# Contributing

Thank you for your interest in contributing to the Epistemic Observability Engine!

## Getting Started

1. **Fork the repository**
2. **Clone your fork**
3. **Create a branch** for your changes
4. **Make your changes**
5. **Add tests**
6. **Submit a pull request**

## Code Style

### Racket Conventions

- Use `racket/base` as the base language
- Follow Racket naming conventions (kebab-case)
- Use contracts from `kernel-spec.rkt`
- Document all public functions

### Example

```racket
#lang racket/base

(require "kernel-spec.rkt")

(provide my-function)

;; my-function : Number -> Number
;; Computes something important
(define (my-function x)
  (contract-check (number? x))
  ;; Implementation
  x)
```

## Testing Requirements

### All Code Must Have Tests

- Unit tests for each function
- Integration tests for new features
- Edge case coverage
- Error handling tests

### Running Tests

```bash
# Run all tests
racket tests/all-tests.rkt

# Run specific test file
racket tests/logos-integration-tests.rkt
```

### Writing Tests

```racket
#lang racket/base

(require rackunit
         "substrate-core/my-module.rkt")

(test-case "My function tests"
  (check-equal? (my-function 1) 1)
  (check-exn exn:fail? (lambda () (my-function "invalid"))))
```

## Pull Request Process

1. **Update documentation** - Add/update relevant docs
2. **Add tests** - Ensure all tests pass
3. **Update CHANGELOG** - Document your changes
4. **Submit PR** - Include description of changes

### PR Checklist

- [ ] Code follows style guidelines
- [ ] All tests pass
- [ ] Documentation updated
- [ ] CHANGELOG updated
- [ ] No breaking changes (or documented)

## Areas for Contribution

### High Priority

- Performance optimizations
- Additional test coverage
- Documentation improvements
- Bug fixes

### Medium Priority

- New geometric operations
- Additional RPC methods
- Enhanced error messages
- Code examples

### Low Priority

- Code cleanup
- Refactoring
- Style improvements
- Comments

## Design Principles

### 1. Exact Arithmetic

All geometric operations must use exact arithmetic:
- No floating-point errors
- Rational numbers where possible
- Exact representation of E8 roots

### 2. Content Addressing

All data must be content-addressed:
- SHA-256 hashing
- Merkle DAG structure
- Deterministic canonicalization

### 3. Provenance Tracking

All operations must be tracked:
- Merkle DAG for computation traces
- Immutable history
- Verifiable execution

### 4. Geometric Native

All operations must use E8 geometry:
- E8-Points for all entities
- Weyl group for transformations
- Geometric distance for access control

### 5. Bounded Observability

Core formula must be maintained: **UK * φ(V)**
- Prevents variance explosion
- Logarithmic growth guarantee
- Provable bounds

## Questions?

- Open an issue for questions
- Check existing documentation
- Review code examples

## Related Documentation

- **[Architecture](architecture.md)** - System design
- **[Testing](testing.md)** - Testing guide
- **[User Documentation](../users/)** - API reference

