#!/usr/bin/env python3
# -----------------------------------------------------------------------------
# (C) Crown copyright Met Office. All rights reserved.
# The file LICENCE, distributed with this code, contains details of the terms
# under which the code may be used.
# -----------------------------------------------------------------------------
"""
Script to clone and merge git sources

With --check, the sources are merged into a scratch directory (deleted
afterwards unless --path is given) to find, before a suite is run, every
problem its extract task would hit: branches that cannot be fetched, are on a
different release than the first entry (see RELEASE_CHECK) or conflict. The
same merge code is used as in the extract task, so a clean check means a
clean extract of the same commits. Use --pin to write a copy of the
dependencies file with each ref pinned to the commit checked, so that the
suite merges exactly those commits.

Exit status: 0 if every source merged, 1 if any problem was found.
"""

import argparse
import copy
import os
import shutil
import sys
import tempfile
import yaml
from pathlib import Path
from get_git_sources import (
    MergeProblemsError,
    clone_and_merge,
    set_https,
    validate_dependencies,
)
import logging

logger = logging.getLogger(__name__)


def parse_args(argv=None):
    """
    Parse arguments
    """

    parser = argparse.ArgumentParser(description="Extract and merge git sources")
    parser.add_argument(
        "-d",
        "--dependencies",
        default=Path(__file__).parent,
        type=Path,
        help="Path to the dependencies.yaml file",
    )
    parser.add_argument(
        "-p",
        "--path",
        type=Path,
        default=None,
        help="The path to extract the sources to. If part of a cylc suite, it will "
        "default to $CYLC_WORKFLOW_SHARE_DIR/source, otherwise __file__/source",
    )
    parser.add_argument(
        "-m",
        "--mirrors",
        action="store_true",
        help="If true, attempts to use local git mirrors",
    )
    parser.add_argument(
        "--mirror_loc",
        default="/data/users/gitassist/git_mirrors",
        help="Location of github mirrors",
    )
    parser.add_argument(
        "--tokens",
        action="store_true",
        help="If true, https github sources will be used, requiring github "
        "authentication via Personal Access Tokens",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="Check the dependencies before running a suite: merge into a "
        "scratch directory, deleted afterwards unless --path is given, and "
        "report every problem found",
    )
    parser.add_argument(
        "--pin",
        type=Path,
        help="If every source merges, write a copy of the dependencies file to "
        "this path with each ref replaced by the commit merged",
    )
    args = parser.parse_args(argv)
    args.dependencies = args.dependencies.resolve()
    if args.dependencies.is_dir():
        args.dependencies = args.dependencies / "dependencies.yaml"

    args.scratch = args.check and not args.path
    if args.scratch:
        args.path = Path(tempfile.mkdtemp(prefix="merge_check_"))
    elif not args.path:
        args.path = Path(os.getenv("CYLC_WORKFLOW_SHARE_DIR", __file__)) / "source"
    args.path = args.path.resolve()

    return args


def merge_all(args) -> int:
    """
    Clone and merge every dependency, reporting the problems of all of them.
    Returns the exit status.
    """

    dependencies = yaml.safe_load(args.dependencies.read_text())
    validate_dependencies(dependencies)
    original = copy.deepcopy(dependencies)

    if args.tokens:
        dependencies = set_https(dependencies)

    problems = []
    warnings = []
    pinned = {}
    for dependency, sources in dependencies.items():
        dest = args.path / dependency
        try:
            merged = clone_and_merge(
                sources, dest, args.mirrors, args.mirror_loc, warnings
            )
        except MergeProblemsError as err:
            problems.append(err)
            continue
        # Pin the refs, keeping the sources as written (not converted to https)
        entries = original[dependency]
        if isinstance(entries, dict):
            entries = [entries]
        pinned[dependency] = [
            {**entry, "ref": m["ref"]} for entry, m in zip(entries, merged)
        ]

    if problems:
        print("\n".join(str(p) for p in problems), file=sys.stderr)
    if warnings:
        print(
            "\nWarnings:\n" + "\n".join(f"  - {w}" for w in warnings),
            file=sys.stderr,
        )

    if problems:
        print(
            f"\nMerge {'check' if args.check else 'of sources'} FAILED for: "
            + ", ".join(p.dependency for p in problems),
            file=sys.stderr,
        )
        if args.pin:
            print(
                f"Not writing {args.pin}: fix the problems above first", file=sys.stderr
            )
        return 1

    if args.pin:
        args.pin.write_text(yaml.safe_dump(pinned, sort_keys=False))
        print(f"Pinned dependencies written to {args.pin}")
    if args.check:
        print(
            "Merge check passed: every source merges"
            + ("" if args.scratch else f" (sources in {args.path})")
        )
    return 0


def main(argv=None) -> int:
    """
    Main Function
    """

    args = parse_args(argv)

    logging.basicConfig(level=logging.INFO)

    try:
        return merge_all(args)
    finally:
        if args.scratch:
            shutil.rmtree(args.path, ignore_errors=True)


if __name__ == "__main__":
    sys.exit(main())
