#!/usr/bin/env bash
# Run: ./build-slides.sh [--anim | --handout | --both] [-o NAME]    (from any directory)
#   (no mode)   Use the \animatetrue / \animatefalse toggle in slides.tex.
#   --anim      Force animated overlays, whatever the toggle says.
#   --handout   Force handout mode (no overlays), whatever the toggle says.
#   --both      Build both: NAME-anim.pdf and NAME-handout.pdf.
#   -o NAME     Output basename in slides/ (".pdf" optional). Default: slides.
# The mode is forced by predefining \forceanimate or \forcehandout on the
# pdflatex command line; slides.tex itself is never modified.
# Inputs: slides/slides.tex, paper/post_hoc.bib, and referenced figures.
# Outputs: slides/NAME.pdf (+ synctex) per mode built, with refreshed
#          %-SLIDE-NN comments in slides.tex.

set -euo pipefail

usage() { sed -n '2,9s/^# \{0,1\}//p' "${BASH_SOURCE[0]}"; }

mode=source
name=slides
while [[ $# -gt 0 ]]; do
    case "$1" in
        --anim)    mode=anim ;;
        --handout) mode=handout ;;
        --both)    mode=both ;;
        -o|--output)
            [[ $# -ge 2 ]] || { echo "build-slides.sh: $1 needs a name" >&2; exit 2; }
            name="$2"; shift ;;
        -h|--help) usage; exit 0 ;;
        *) echo "build-slides.sh: unknown argument: $1" >&2; usage >&2; exit 2 ;;
    esac
    shift
done
name="${name%.pdf}"
if [[ -z "$name" || "$name" == */* ]]; then
    echo "build-slides.sh: -o takes a bare file name (written to slides/)" >&2
    exit 2
fi

repo_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$repo_dir/slides"

python3 number_slides.py slides.tex

# build JOBNAME [anim|handout|source]
build() {
    local job="$1" force="$2" src="slides.tex"
    case "$force" in
        anim)    src='\def\forceanimate{}\input{slides.tex}' ;;
        handout) src='\def\forcehandout{}\input{slides.tex}' ;;
    esac

    rm -f "$job".{aux,bbl,bcf,blg,log,nav,out,pdfsync,run.xml,snm,synctex.gz,toc,vrb}

    local latex=(pdflatex -jobname="$job" -interaction=nonstopmode -halt-on-error -synctex=1)
    "${latex[@]}" "$src"
    if [[ -f "$job.bcf" ]]; then
        biber "$job"
        "${latex[@]}" "$src"
    fi
    "${latex[@]}" "$src"

    # Nudge VS Code Remote's file watcher via a rename event.
    local tmp_pdf
    tmp_pdf="$(mktemp "$job.pdf.XXXXXX")"
    cp "$job.pdf" "$tmp_pdf"
    chmod --reference="$job.pdf" "$tmp_pdf"
    mv -f "$tmp_pdf" "$job.pdf"
    touch "$job.pdf"
}

case "$mode" in
    both)
        build "$name-anim" anim
        build "$name-handout" handout
        ;;
    *)
        build "$name" "$mode"
        ;;
esac
