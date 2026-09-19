#!/usr/bin/env bash
# Run: ./build-slides.sh    (from any directory)
# Inputs: slides/slides.tex, paper/post_hoc.bib, and referenced figures.
# Outputs: slides/slides.pdf (+ synctex), with refreshed %-SLIDE-NN comments.
#          Handout mode is toggled with \animatetrue / \animatefalse in slides.tex.

set -euo pipefail

repo_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$repo_dir/Slides"

python3 number_slides.py slides.tex

rm -f slides.{aux,bbl,bcf,blg,log,nav,out,pdfsync,run.xml,snm,synctex.gz,toc,vrb}

pdflatex -interaction=nonstopmode -halt-on-error -synctex=1 slides.tex

if [[ -f slides.bcf ]]; then
    biber slides
    pdflatex -interaction=nonstopmode -halt-on-error -synctex=1 slides.tex
fi

pdflatex -interaction=nonstopmode -halt-on-error -synctex=1 slides.tex

# Nudge VS Code Remote's file watcher via a rename event.
tmp_pdf="$(mktemp slides.pdf.XXXXXX)"
cp slides.pdf "$tmp_pdf"
chmod --reference=slides.pdf "$tmp_pdf"
mv -f "$tmp_pdf" slides.pdf
touch slides.pdf
