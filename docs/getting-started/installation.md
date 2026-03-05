---
layout: default
title: Installation
description: Detailed installation guide for the Epistemic Observability Engine
parent: Getting Started
nav_order: 1
---

# Installation Guide

Complete step-by-step installation instructions for the Epistemic Observability Engine.

## System Requirements

- **Operating System**: Linux, macOS, or Windows (with WSL recommended)
- **Racket**: Version 8.0 or later
- **Memory**: At least 512MB RAM
- **Disk Space**: ~50MB for installation

## Step 1: Install Racket

### Linux (Ubuntu/Debian)

```bash
sudo apt-get update
sudo apt-get install racket
```

### macOS

```bash
brew install racket
```

### Windows

Download the installer from [racket-lang.org](https://racket-lang.org/download/)

### Verify Installation

```bash
racket --version
# Should show version 8.0 or later
```

## Step 2: Install Dependencies

```bash
# Install required Racket packages
raco pkg install base rackunit-lib math-lib net-lib web-server-lib json crypto-lib
```

This installs:
- `base`: Core Racket libraries
- `rackunit-lib`: Testing framework
- `math-lib`: Mathematical functions
- `net-lib`: Network libraries
- `web-server-lib`: Web server for JSON-RPC
- `json`: JSON parsing and generation
- `crypto-lib`: Cryptographic functions

## Step 3: Clone or Download the Repository

```bash
# If using git
git clone https://github.com/your-username/epistemic-observability-engine.git
cd epistemic-observability-engine

# Or download and extract the ZIP file
```

## Step 4: Build the Package

```bash
# From the repository root
raco pkg install .
```

This will:
- Compile all Racket modules
- Install the package in your Racket environment
- Make all modules available for `require`

## Step 5: Verify Installation

```bash
# Test that the package loads correctly
racket -e "(require \"kernel-spec.rkt\") (displayln \"Installation successful!\")"

# Run the test suite
racket tests/all-tests.rkt
```

You should see:
```
Installation successful!
[Test results...]
```

## Step 6: Start the Server

```bash
# Start the JSON-RPC server (default port 8080)
racket main.rkt

# Or specify a custom port
racket main.rkt 9000
```

The server will output:
```
Starting Epistemic Observability Engine on port 8080
Server started successfully
```

## Troubleshooting

### Issue: "raco: command not found"

**Solution**: Make sure Racket is installed and in your PATH:
```bash
# Check if Racket is installed
which racket

# If not found, add Racket to PATH
export PATH=$PATH:/usr/local/racket/bin
```

### Issue: Package installation fails

**Solution**: Try installing packages individually:
```bash
raco pkg install base
raco pkg install rackunit-lib
# ... etc
```

### Issue: Port already in use

**Solution**: Use a different port:
```bash
racket main.rkt 9000
```

### Issue: Module not found errors

**Solution**: Make sure you're in the repository root and the package is installed:
```bash
cd /path/to/epistemic-observability-engine
raco pkg install .
```

## Next Steps

Once installation is complete:

1. **[Quick Start Tutorial](quick-start.md)** - Learn the basics
2. **[First Steps](first-steps.md)** - Common tasks
3. **[API Reference](../users/api-reference.md)** - Explore the API

## Development Setup

For development, you may also want:

```bash
# Install development tools
raco pkg install racket-langserver  # LSP support for editors
raco pkg install cover              # Code coverage
```

## Docker Installation (Alternative)

If you prefer Docker:

```bash
# Build the Docker image
docker build -t epistemic-observability-engine .

# Run the container
docker run -p 8080:8080 epistemic-observability-engine
```

See `Dockerfile` for details.

