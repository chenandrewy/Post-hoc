#!/usr/bin/env bash
# Run: ./build.sh            (from any directory)
# Inputs: slides.tex; figures are read from ../Paper/exhibits/
# Outputs: slides.pdf (+ synctex), with refreshed %-SLIDE-NN comments in slides.tex.
#          Handout mode is toggled with \animatetrue / \animatefalse at the top of slides.tex.
set -euo pipefail
cd "$(dirname "$0")"

python3 number_slides.py slides.tex

rm -f slides.{aux,bbl,bcf,blg,log,nav,out,run.xml,snm,synctex.gz,toc,vrb}

pdflatex -interaction=nonstopmode -halt-on-error -synctex=1 slides.tex
pdflatex -interaction=nonstopmode -halt-on-error -synctex=1 slides.tex
