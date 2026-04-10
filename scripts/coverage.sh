#!/bin/bash
set -euo pipefail

# Clean old coverage data
find . -name '*.coverage' -delete

# Run tests with instrumentation enabled
dune runtest --instrument-with bisect_ppx --force

# Generate text summary (per-file breakdown)
echo "=== Coverage Summary ==="
bisect-ppx-report summary --per-file

# Generate machine-readable Coveralls JSON
bisect-ppx-report coveralls coverage.json --service-name local

echo ""
echo "Detailed coverage data written to coverage.json"
echo "Run 'bisect-ppx-report html' for an HTML report in _coverage/"
