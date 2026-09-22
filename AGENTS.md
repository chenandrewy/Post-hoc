# Repository Instructions

- Build the slide deck with `./build-slides.sh` after any edits.
- Before responding to a request that involves slide numbers, check the source markers with `python3 slides/number_slides.py --check slides/slides.tex`. If they are stale and slide edits are authorized, run `python3 slides/number_slides.py slides/slides.tex` and use the refreshed `%-SLIDE-NN` comments. If edits are not authorized, do not rewrite the file; verify the number against the PDF or explain that the source markers are stale.

# Current Focus

- We're working on `slides/`
- Updating `code/`
- Assume user modifies slides between each turn.

# Git usage

- worktrees go in `.wt/` at the repo root,  e.g. `.wt/feature-branch`

# Do not edit files until user gives the OK.

- The user often wants to discuss ideas before editing. 
- "thoughts?" "what do you think?" or just ending with a "?" implies that that files should not be edited.
