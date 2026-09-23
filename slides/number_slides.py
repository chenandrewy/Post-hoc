#!/usr/bin/env python3
"""Add deterministic Beamer frame-number comments to a LaTeX slide deck.

Run: ``python3 number_slides.py [path/to/slides.tex]``
Input: a main Beamer ``.tex`` file and files included via ``\\input``.
Output: source files with fresh ``%-SLIDE-NN`` comments, or a ``--check`` result.

Follows ``\\input{...}`` from the given main file so frame numbers stay
consistent across a multi-file deck. Each included ``.tex`` file is rewritten
in place with fresh ``%-SLIDE-NN`` comments before its active frames. LaTeX
content after an unescaped ``%`` is ignored, so commented-out frames do not
affect numbering.
"""

from __future__ import annotations

import argparse
import re
import sys
from dataclasses import dataclass
from pathlib import Path


MANAGED_COMMENT_RE = re.compile(r"^\s*%(?:\s*%)*-SLIDES?-\d+\b.*(?:\n)?$")
BEGIN_FRAME_RE = re.compile(r"\\begin\{frame\}")
END_FRAME_RE = re.compile(r"\\end\{frame\}")
ADD_COUNTER_RE = re.compile(
    r"^\s*\\addtocounter\s*\{\s*framenumber\s*\}\s*\{\s*([+-]?\d+)\s*\}"
)
SKIPCOUNT_RE = re.compile(r"^\s*\\skipcount\b")
INPUT_RE = re.compile(r"^\s*\\input\s*\{([^}]+)\}\s*(%.*)?\n?$")


@dataclass(frozen=True)
class FrameMarker:
    source: Path
    line_index: int
    number: int
    title: str


@dataclass(frozen=True)
class FlatLine:
    source: Path
    line_index: int
    content: str


def strip_managed_comments(lines: list[str]) -> list[str]:
    return [line for line in lines if not MANAGED_COMMENT_RE.match(line)]


def uncommented_tex(line: str) -> str:
    """Return the part of a TeX source line before its first active ``%``.

    A percent sign is escaped when preceded by an odd-length run of
    backslashes. This handles ordinary LaTeX comments while preserving uses
    such as ``\\%`` in frame titles and content.
    """
    for index, char in enumerate(line):
        if char != "%":
            continue
        backslashes = 0
        cursor = index - 1
        while cursor >= 0 and line[cursor] == "\\":
            backslashes += 1
            cursor -= 1
        if backslashes % 2 == 0:
            return line[:index]
    return line


def find_balanced_brace(text: str, start: int) -> tuple[str, int] | None:
    if start >= len(text) or text[start] != "{":
        return None

    depth = 0
    escaped = False
    chars: list[str] = []
    for index in range(start, len(text)):
        char = text[index]
        if escaped:
            if depth > 0:
                chars.append(char)
            escaped = False
            continue
        if char == "\\":
            if depth > 0:
                chars.append(char)
            escaped = True
            continue
        if char == "{":
            depth += 1
            if depth > 1:
                chars.append(char)
            continue
        if char == "}":
            depth -= 1
            if depth == 0:
                return "".join(chars), index + 1
            chars.append(char)
            continue
        if depth > 0:
            chars.append(char)

    return None


def skip_optional_argument(text: str, start: int) -> int:
    index = start
    while index < len(text) and text[index].isspace():
        index += 1
    if index >= len(text) or text[index] != "[":
        return index

    depth = 0
    escaped = False
    while index < len(text):
        char = text[index]
        if escaped:
            escaped = False
        elif char == "\\":
            escaped = True
        elif char == "[":
            depth += 1
        elif char == "]":
            depth -= 1
            if depth == 0:
                return index + 1
        index += 1
    return start


def frame_title(begin_line: str, frame_lines: list[str]) -> str:
    match = BEGIN_FRAME_RE.search(begin_line)
    if not match:
        return "Untitled"

    index = skip_optional_argument(begin_line, match.end())
    while index < len(begin_line) and begin_line[index].isspace():
        index += 1
    balanced = find_balanced_brace(begin_line, index)
    if balanced:
        title = " ".join(balanced[0].split())
        if title:
            return title

    if any(r"\titlepage" in line for line in frame_lines):
        return "Title page"
    return "Untitled"


def is_non_numbered_frame(begin_line: str) -> bool:
    match = BEGIN_FRAME_RE.search(begin_line)
    if not match:
        return False

    index = skip_optional_argument(begin_line, match.end())
    option_text = begin_line[match.end() : index]
    return "noframenumbering" in option_text


def resolve_input_path(base_dir: Path, target: str) -> Path:
    target = target.strip()
    candidate = (base_dir / target).resolve()
    if candidate.suffix == "":
        candidate = candidate.with_suffix(".tex")
    return candidate


def load_tree(
    path: Path,
    stripped_per_file: dict[Path, list[str]],
) -> list[FlatLine]:
    """Recursively expand ``\\input{...}`` starting at ``path``.

    Populates ``stripped_per_file`` with each file's lines after managed
    comments are removed, and returns a flat sequence of FlatLines (with the
    ``\\input`` lines themselves omitted, replaced by their expansion) so
    frame discovery sees the deck as Beamer will.
    """
    path = path.resolve()
    if path in stripped_per_file:
        return []

    raw = path.read_text().splitlines(keepends=True)
    stripped = strip_managed_comments(raw)
    stripped_per_file[path] = stripped

    flat: list[FlatLine] = []
    base_dir = path.parent
    for idx, line in enumerate(stripped):
        active_line = uncommented_tex(line)
        m = INPUT_RE.match(active_line)
        if m:
            child = resolve_input_path(base_dir, m.group(1))
            flat.extend(load_tree(child, stripped_per_file))
            continue
        flat.append(FlatLine(source=path, line_index=idx, content=active_line))
    return flat


def discover_markers(flat: list[FlatLine]) -> list[FrameMarker]:
    markers: list[FrameMarker] = []
    frame_number = 0
    index = 0

    while index < len(flat):
        line = flat[index].content

        add_counter_match = ADD_COUNTER_RE.match(line)
        if add_counter_match:
            frame_number += int(add_counter_match.group(1))
            index += 1
            continue
        if SKIPCOUNT_RE.match(line):
            frame_number -= 1
            index += 1
            continue

        if BEGIN_FRAME_RE.search(line):
            begin = flat[index]
            frame_lines = [line]
            non_numbered = is_non_numbered_frame(line)
            index += 1
            while index < len(flat):
                frame_lines.append(flat[index].content)
                if END_FRAME_RE.search(flat[index].content):
                    break
                index += 1

            markers.append(
                FrameMarker(
                    source=begin.source,
                    line_index=begin.line_index,
                    number=frame_number + 1,
                    title=frame_title(begin.content, frame_lines),
                )
            )
            if not non_numbered:
                frame_number += 1
            index += 1
            continue

        index += 1

    return markers


def render_file(
    stripped: list[str],
    markers_for_file: dict[int, FrameMarker],
    width: int,
) -> str:
    rendered: list[str] = []
    for index, line in enumerate(stripped):
        marker = markers_for_file.get(index)
        if marker:
            rendered.append(f"%-SLIDE-{marker.number:0{width}d} {marker.title}\n")
        rendered.append(line)
    return "".join(rendered)


def main(argv: list[str]) -> int:
    parser = argparse.ArgumentParser(
        description=(
            "Insert deterministic %-SLIDE-NN comments before Beamer frames. "
            "Follows \\input{} from the given main file."
        )
    )
    parser.add_argument(
        "tex_file",
        nargs="?",
        type=Path,
        default=Path("beamer/slides.tex"),
        help="main TeX file to number (default: beamer/slides.tex)",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="fail if any included file does not already contain current slide markers",
    )
    args = parser.parse_args(argv)

    stripped_per_file: dict[Path, list[str]] = {}
    flat = load_tree(args.tex_file, stripped_per_file)
    markers = discover_markers(flat)

    max_number = max((m.number for m in markers), default=0)
    width = max(2, len(str(max_number)))

    markers_by_file: dict[Path, dict[int, FrameMarker]] = {
        p: {} for p in stripped_per_file
    }
    for m in markers:
        markers_by_file[m.source][m.line_index] = m

    any_stale = False
    for path, stripped in stripped_per_file.items():
        original = path.read_text()
        rendered = render_file(stripped, markers_by_file[path], width)
        if original == rendered:
            continue
        any_stale = True
        if args.check:
            print(f"{path}: slide markers are stale", file=sys.stderr)
        else:
            path.write_text(rendered)
            print(f"{path}: updated slide markers")

    if args.check:
        if any_stale:
            return 1
        print(f"{args.tex_file}: slide markers are current")
        return 0

    if not any_stale:
        print(f"{args.tex_file}: slide markers already current")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
