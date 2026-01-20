#!/bin/bash
# render_quarto.sh
# Wrapper script to render Quarto documents from project root
# Usage: ./render_quarto.sh briefs/03_predictive_modeling.qmd
# Or: ./render_quarto.sh briefs/ (to render all)

set -e  # Exit on error

QMD_FILE="$1"
if [ -z "$QMD_FILE" ]; then
    echo "Usage: $0 <path/to/file.qmd>"
    echo "Example: $0 briefs/03_predictive_modeling.qmd"
    exit 1
fi

# Get project root (assuming script is in root)
PROJECT_ROOT="$(cd "$(dirname "$0")" && pwd)"
QMD_PATH="$PROJECT_ROOT/$QMD_FILE"
QMD_FILENAME=$(basename "$QMD_FILE")
TEMP_ROOT_PATH="$PROJECT_ROOT/$QMD_FILENAME"

# Check if it's a directory (render all .qmd files in it)
if [ -d "$QMD_PATH" ]; then
    echo "📋 Rendering all .qmd files in $QMD_FILE..."
    find "$QMD_PATH" -name "*.qmd" -type f | while read -r file; do
        "$0" "$file"
    done
    exit 0
fi

# Check file exists
if [ ! -f "$QMD_PATH" ]; then
    echo "❌ Error: File not found: $QMD_PATH"
    exit 1
fi

# Copy to root
echo "📋 Copying $QMD_FILE to project root..."
cp "$QMD_PATH" "$TEMP_ROOT_PATH"

# Cleanup function
cleanup() {
    if [ -f "$TEMP_ROOT_PATH" ]; then
        echo "🧹 Cleaning up temporary file..."
        rm "$TEMP_ROOT_PATH"
    fi
}

# Set trap to cleanup on exit
trap cleanup EXIT

# Render from root
echo "📝 Rendering $QMD_FILENAME from project root..."
cd "$PROJECT_ROOT"
quarto render "$QMD_FILENAME"

# Move output files to correct location (output/reports/)
OUTPUT_DIR="$PROJECT_ROOT/output/reports"
mkdir -p "$OUTPUT_DIR"

# Get base name without extension
BASE_NAME="${QMD_FILENAME%.*}"

# Move HTML file
HTML_OUTPUT="$PROJECT_ROOT/${BASE_NAME}.html"
if [ -f "$HTML_OUTPUT" ]; then
    echo "📦 Moving output to $OUTPUT_DIR..."
    mv "$HTML_OUTPUT" "$OUTPUT_DIR/"
fi

# Clean up intermediate files
KNIT_FILE="$PROJECT_ROOT/${BASE_NAME}.knit.md"
if [ -f "$KNIT_FILE" ]; then
    rm "$KNIT_FILE"
fi

echo "✅ Done! Output is in output/reports/"

