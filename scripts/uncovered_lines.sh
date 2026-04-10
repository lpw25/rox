#!/bin/bash
# Usage: ./scripts/uncovered_lines.sh [coverage.json] [file_prefix]
# Extracts uncovered lines (coverage == 0) from a Coveralls-format coverage.json
# and displays the actual source code at those lines.
#
# Arguments:
#   coverage.json  - path to coverage file (default: coverage.json)
#   file_prefix    - only show files matching this prefix (default: lib/)

COVERAGE_FILE="${1:-coverage.json}"
FILE_PREFIX="${2:-lib/}"
PROJECT_ROOT="$(cd "$(dirname "$0")/.." && pwd)"

if [ ! -f "$COVERAGE_FILE" ]; then
    echo "Error: $COVERAGE_FILE not found" >&2
    exit 1
fi

# Extract file names matching prefix
file_count=$(jq --arg prefix "$FILE_PREFIX" \
    '[.source_files[] | select(.name | startswith($prefix))] | length' \
    "$COVERAGE_FILE")

echo "Files matching prefix '$FILE_PREFIX': $file_count"
echo ""

# For each source file, extract uncovered line numbers and show source
jq -r --arg prefix "$FILE_PREFIX" '
    .source_files[]
    | select(.name | startswith($prefix))
    | .coverage as $cov
    | [range(0; $cov | length) | select($cov[.] == 0) | . + 1] as $lines
    | select($lines | length > 0)
    | "\(.name)\t\($lines | join(","))"
' "$COVERAGE_FILE" | while IFS=$'\t' read -r filename lines; do
    echo "=== $filename ==="
    echo "Uncovered lines: $lines"
    echo ""

    # Read each uncovered line from source
    IFS=',' read -ra line_nums <<< "$lines"
    for line_num in "${line_nums[@]}"; do
        source_path="$PROJECT_ROOT/$filename"
        if [ -f "$source_path" ]; then
            source_line=$(sed -n "${line_num}p" "$source_path")
            printf "  L%-4d %s\n" "$line_num" "$source_line"
        else
            printf "  L%-4d (file not found: %s)\n" "$line_num" "$source_path"
        fi
    done
    echo ""
done
