#!/bin/bash
# Usage: ./scripts/uncovered_lines.sh [file_prefix]
# Reads raw .coverage files from bisect_ppx and shows uncovered
# instrumentation points with file:line:column and source context.
#
# Must be run after: dune runtest --instrument-with bisect_ppx --force
# (or after ./scripts/coverage.sh)
#
# Arguments:
#   file_prefix - only show files matching this prefix (default: lib/)

set -euo pipefail

FILE_PREFIX="${1:-lib/}"
PROJECT_ROOT="$(cd "$(dirname "$0")/.." && pwd)"

# Find all coverage files
COVERAGE_FILES=$(find "$PROJECT_ROOT/_build" -name '*.coverage' 2>/dev/null)
if [ -z "$COVERAGE_FILES" ]; then
    echo "No .coverage files found. Run: ./scripts/coverage.sh" >&2
    exit 1
fi

python3 -c "
import sys, os

prefix = '$FILE_PREFIX'
project_root = '$PROJECT_ROOT'

# Merge all coverage data from all .coverage files
merged = {}  # filename -> {offset: total_count}

for cov_file in '''$COVERAGE_FILES'''.strip().split('\n'):
    with open(cov_file) as f:
        tokens = f.read().split()

    idx = 0
    assert tokens[idx] == 'BISECT-COVERAGE-4', f'unexpected header: {tokens[idx]}'
    idx += 1
    num_files = int(tokens[idx]); idx += 1

    for _ in range(num_files):
        name_len = int(tokens[idx]); idx += 1
        filename = tokens[idx]; idx += 1
        assert len(filename) == name_len
        num_points = int(tokens[idx]); idx += 1
        offsets = [int(tokens[idx + i]) for i in range(num_points)]
        idx += num_points
        num_counts = int(tokens[idx]); idx += 1
        assert num_counts == num_points
        counts = [int(tokens[idx + i]) for i in range(num_points)]
        idx += num_points

        if filename not in merged:
            merged[filename] = {}
        for offset, count in zip(offsets, counts):
            merged[filename][offset] = merged[filename].get(offset, 0) + count

# Collect stats and find uncovered points
files_with_prefix = sorted(f for f in merged if f.startswith(prefix))
total_files = len(files_with_prefix)
files_at_100 = 0
total_points = 0
total_covered = 0
uncovered_files = []

for filename in files_with_prefix:
    points = merged[filename]
    n_total = len(points)
    n_covered = sum(1 for c in points.values() if c > 0)
    total_points += n_total
    total_covered += n_covered
    if n_covered == n_total:
        files_at_100 += 1
    else:
        uncovered_files.append((filename, n_covered, n_total))

# Print summary
pct = 100.0 * total_covered / total_points if total_points > 0 else 100.0
print(f'Coverage: {total_covered}/{total_points} ({pct:.1f}%)')
print(f'Files: {total_files} matching prefix \"{prefix}\", {files_at_100} at 100%')
print()

if not uncovered_files:
    print('All files have 100% coverage!')
    sys.exit(0)

# Convert character offset to (line, col) in source text
def offset_to_pos(source, off):
    line = 1
    col = 0
    for i, ch in enumerate(source):
        if i == off:
            return line, col
        if ch == '\n':
            line += 1
            col = 0
        else:
            col += 1
    return line, col

# Show uncovered points for each file
for filename, n_covered, n_total in uncovered_files:
    source_path = os.path.join(project_root, filename)
    if not os.path.exists(source_path):
        source_path = os.path.join(project_root, '_build', 'default', filename)
    if not os.path.exists(source_path):
        print(f'=== {filename} ({n_covered}/{n_total}) — source not found ===')
        continue

    with open(source_path) as f:
        source = f.read()
        lines = source.split('\n')

    uncovered = sorted(
        [(off, cnt) for off, cnt in merged[filename].items() if cnt == 0],
        key=lambda x: x[0]
    )

    print(f'=== {filename} ({n_covered}/{n_total} points covered) ===')
    print()
    for off, _ in uncovered:
        line, col = offset_to_pos(source, off)
        if line <= len(lines):
            src_line = lines[line - 1]
            marker = ' ' * col + '^'
            print(f'  {filename}:{line}:{col}')
            print(f'    {src_line}')
            print(f'    {marker}')
            print()
    print()
"
