---
layout: default
title: Testing
description: Testing guide for the Epistemic Observability Engine
parent: For Developers
nav_order: 3
---

# Testing

Comprehensive testing guide for the Epistemic Observability Engine.

## Test Structure

```
tests/
├── all-tests.rkt              # Main test runner
├── logos-integration-tests.rkt # Logos integration tests
└── [module]-tests.rkt         # Per-module tests
```

## Running Tests

### All Tests

```bash
racket tests/all-tests.rkt
```

### Specific Test Suite

```bash
racket tests/logos-integration-tests.rkt
```

### From Racket REPL

```racket
(require "tests/all-tests.rkt")
(run-tests)
```

## Test Organization

### Unit Tests

Each module should have corresponding tests:
- `substrate-core/` → `tests/core-tests.rkt`
- `substrate-geometry/` → `tests/geometry-tests.rkt`
- etc.

### Integration Tests

Integration tests verify cross-module functionality:
- `logos-integration-tests.rkt` - Complete Logos system
- End-to-end workflows
- RPC method testing

## Writing Tests

### Basic Test Structure

```racket
#lang racket/base

(require rackunit
         "substrate-core/my-module.rkt")

(test-case "My function"
  (check-equal? (my-function 1) 1)
  (check-exn exn:fail? 
             (lambda () (my-function "invalid"))))
```

### Test Suites

```racket
(define my-tests
  (test-suite
   "My Module Tests"
   (test-case "Test 1" ...)
   (test-case "Test 2" ...)))

(run-tests my-tests)
```

### Contract Testing

```racket
(test-case "Contract validation"
  (check-true (valid-contract? (make-my-struct ...)))
  (check-false (valid-contract? (make-invalid-struct ...))))
```

## Test Coverage

### Required Coverage

- All public functions
- All error cases
- All edge cases
- All RPC methods
- All geometric operations

### Coverage Tools

```bash
# Using racket coverage tool
raco cover tests/all-tests.rkt
```

## Integration Testing

### Logos Integration Tests

The `logos-integration-tests.rkt` file contains comprehensive tests for:
- 8-tuple isomorphism
- Factorial zero principle
- 21 solids operations
- Universal constants
- Hopf fibrations
- Float correspondence
- Natural language interface

### RPC Testing

Test RPC methods via JSON-RPC:

```racket
(test-case "RPC speak_to_logos"
  (let ((result (call-rpc "speak_to_logos" 
                          (hasheq 'input "create a cube"))))
    (check-true (hash-has-key? result 'result))
    (check-equal? (hash-ref (hash-ref result 'result) 'state) 
                  "cube")))
```

## Continuous Integration

Tests should pass in CI:
- All tests must pass
- No warnings
- Code coverage requirements

## Test Best Practices

### 1. Test Names

Use descriptive test names:
```racket
(test-case "8-tuple converts to octonion correctly" ...)
```

### 2. Test Organization

Group related tests:
```racket
(test-suite "8-Tuple Operations"
  (test-case "Conversion to octonion" ...)
  (test-case "Conversion to E8-Point" ...)
  (test-case "Validation" ...))
```

### 3. Edge Cases

Always test edge cases:
```racket
(test-case "Edge cases"
  (check-equal? (my-function 0) 0)
  (check-equal? (my-function -1) (error ...))
  (check-equal? (my-function 1000000) ...))
```

### 4. Error Handling

Test error conditions:
```racket
(test-case "Error handling"
  (check-exn exn:fail? 
             (lambda () (my-function "invalid")))
  (check-exn exn:fail? 
             (lambda () (my-function #f))))
```

## Debugging Tests

### Verbose Output

```racket
(run-tests #:verbosity 'high)
```

### Single Test

```racket
(run-tests (test-case "My test" ...))
```

### Debug Mode

```racket
(require racket/trace)
(trace my-function)
(run-tests)
```

## Related Documentation

- **[Contributing](contributing.md)** - Contribution guidelines
- **[Architecture](architecture.md)** - System design
- **[User Documentation](../users/)** - API reference

