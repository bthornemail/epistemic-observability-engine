---
layout: default
title: API Reference
description: Complete JSON-RPC 2.0 API documentation for the Epistemic Observability Engine
parent: For Users
nav_order: 1
---

# RPC API Reference

## Overview

The Epistemic Observability Engine provides a JSON-RPC 2.0 interface for all operations. This document describes the available RPC methods, including the new Logos Complete Integration methods (v2.0).

## Base URL

```
http://localhost:8080/
```

## Request Format

All requests use JSON-RPC 2.0 format:

```json
{
  "jsonrpc": "2.0",
  "method": "method_name",
  "params": {
    "param1": "value1",
    "param2": "value2"
  },
  "id": 1
}
```

## Response Format

Success response:
```json
{
  "jsonrpc": "2.0",
  "result": { ... },
  "id": 1
}
```

Error response:
```json
{
  "jsonrpc": "2.0",
  "error": {
    "code": -32600,
    "message": "Invalid Request"
  },
  "id": 1
}
```

## Core Methods

### `canonicalize`
Canonicalize E8 vector to dominant chamber.

**Parameters:**
- `vector`: Array of 8 numbers (E8 coordinates)

**Returns:**
- Canonicalized E8-Point

### `grant_access`
Grant access from agent to resource based on geometric RBAC.

**Parameters:**
- `agent`: E8-Point coordinates
- `resource`: E8-Point coordinates

**Returns:**
- Access grant information

### `evaluate_q`
Evaluate Q* optimization for given vector/role and action/resource.

**Parameters:**
- `vector` or `role`: E8-Point or semantic role name
- `action` or `resource`: Action name or resource identifier

**Returns:**
- Q* optimization result

### `resolve_name`
Resolve a semantic name to its E8-Point and provenance path.

**Parameters:**
- `name`: Semantic name string

**Returns:**
- E8-Point coordinates and provenance path

### `audit_role`
Audit a role by returning its delegation reflection chain.

**Parameters:**
- `role`: Role name string

**Returns:**
- Delegation path and depth

### `register_semantic`
Register a semantic name for an E8-Point.

**Parameters:**
- `name`: Semantic name string
- `vector`: E8-Point coordinates

**Returns:**
- Registration confirmation

## F₄ Methods

### `project_to_f4`
Project E8 point to F4 coordinates (4D observable projection).

**Parameters:**
- `e8_point`: E8-Point coordinates

**Returns:**
- F4 coordinates and norm squared

### `f4_distance`
Compute F4 distance between two roles.

**Parameters:**
- `role1`: E8-Point coordinates
- `role2`: E8-Point coordinates

**Returns:**
- Distance value

### `render_24cell`
Return 24-cell visualization data.

**Parameters:**
- `state`: E8-Point coordinates

**Returns:**
- 24-cell vertices, edges, and faces

## E₇ Methods

### `project_to_e7_56`
Project E8 point to E7 56D fundamental representation.

**Parameters:**
- `e8_point`: E8-Point coordinates

**Returns:**
- E7 56D coordinates

### `e7_generation_distance`
Compute E7 distance representing generation gap.

**Parameters:**
- `role1`: E8-Point coordinates
- `role2`: E8-Point coordinates

**Returns:**
- Generation distance

## G₂ Methods

### `update_uk_state`
Update Unknown-Known state using G₂-structured octonion multiplication.

**Parameters:**
- `current_state`: Current state (octonion or state object)
- `neighborhood_state`: Neighborhood state

**Returns:**
- Updated state

### `octonion_multiply`
Direct octonion multiplication (non-associative).

**Parameters:**
- `a`: First octonion (array of 8 numbers)
- `b`: Second octonion (array of 8 numbers)

**Returns:**
- Result octonion

## H₄ Methods

### `zoom_role`
Infinite delegation drilldown using H₄ golden-ratio fractality.

**Parameters:**
- `role_path`: E8-Point coordinates
- `depth`: Zoom depth (default: 0.5)

**Returns:**
- Zoomed coordinates

### `render_600cell`
Return 600-cell visualization data.

**Parameters:**
- `state`: E8-Point coordinates

**Returns:**
- 600-cell vertices, edges, faces, and cells

## ZK-STARK Methods

### `zk.canonicalize`
ZK canonicalization with proof generation.

**Parameters:**
- `vector`: Array of 8 numbers
- `field_bits`: Field size in bits (default: 256)

**Returns:**
- Canonical vector, proof, and f_max

### `zk.verify`
Verify ZK-STARK proof.

**Parameters:**
- `proof`: Proof object
- `input`: Input vector
- `output`: Output vector

**Returns:**
- Validation result and f_max bound

## Logos Natural Language Interface Methods (v2.0)

### `speak_to_logos`
Natural language input → geometric output.

**Parameters:**
```json
{
  "input": "create a cube"
}
```

**Returns:**
```json
{
  "state": "cube",
  "geometric": [1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0],
  "accepted": true
}
```

**Example:**
```bash
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "speak_to_logos",
    "params": {
      "input": "create a tetrahedron"
    },
    "id": 1
  }'
```

### `hear_from_logos`
Geometric state → natural language output.

**Parameters:**
```json
{
  "state": "cube"
}
```

**Returns:**
```json
{
  "output": "begin source target transform start accept reject",
  "state": "cube"
}
```

**Example:**
```bash
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "hear_from_logos",
    "params": {
      "state": "tetrahedron"
    },
    "id": 1
  }'
```

### `wordnet_query`
WordNet lookup and Fano mapping.

**Parameters:**
```json
{
  "word": "test"
}
```

**Returns:**
```json
{
  "word": "test",
  "fano-point": 3,
  "representative-word": "target"
}
```

**Example:**
```bash
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "wordnet_query",
    "params": {
      "word": "hello"
    },
    "id": 1
  }'
```

### `2afa_simulate`
Direct 2AFA simulation.

**Parameters:**
```json
{
  "input": ["hello", "world"],
  "automaton": "logos"
}
```

**Returns:**
```json
{
  "final-state": "tetrahedron",
  "accepted": true
}
```

**Example:**
```bash
curl -X POST http://localhost:8080/ \
  -H "Content-Type: application/json" \
  -d '{
    "jsonrpc": "2.0",
    "method": "2afa_simulate",
    "params": {
      "input": ["test", "input"],
      "automaton": "logos"
    },
    "id": 1
  }'
```

### `logos_8tuple`
8-tuple operations (create, convert, validate).

**Parameters:**
```json
{
  "operation": "create",
  "Q": true,
  "Sigma": "test",
  "L": [],
  "R": "∞",
  "s": 0,
  "t": "t",
  "r": []
}
```

**Operations:**
- `create` or `make`: Create new 8-tuple
- `convert` or `to-octonion`: Convert 8-tuple to octonion
- `to-e8` or `to-e8-point`: Convert 8-tuple to E8-Point
- `validate`: Validate 8-tuple structure

**Returns:**
```json
{
  "8tuple": {
    "Q": true,
    "Sigma": "test",
    "L": [],
    "R": "∞",
    "delta": "procedure",
    "s": 0,
    "t": "t",
    "r": []
  },
  "validated": true
}
```

**Example:**
```bash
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

## Health and Metrics

### Health Check
```
GET /health
```

Returns server health status.

### Metrics
```
GET /metrics
```

Returns server metrics including request count.

## Error Codes

- `-32700`: Parse error
- `-32600`: Invalid Request
- `-32601`: Method not found
- `-32602`: Invalid params
- `-32603`: Internal error

## Notes

- All E8-Point coordinates are arrays of 8 numbers
- All octonion values are arrays of 8 numbers
- String parameters are case-sensitive
- The Logos methods (v2.0) integrate natural language processing with geometric operations
- WordNet integration uses hash-based mapping (external WordNet library can be added later)

