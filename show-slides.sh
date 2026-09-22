#!/usr/bin/env bash
# Build the slide deck, then open it in VS Code.
# Usage: ./show-slides.sh
# Inputs:  slides/ (built via ./build-slides.sh)
# Outputs: slides/slides.pdf (opened in the `code` editor)
set -euo pipefail
# ./build-slides.sh
code slides/slides.pdf
