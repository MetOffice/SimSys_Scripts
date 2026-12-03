# -----------------------------------------------------------------------------
# (C) Crown copyright Met Office. All rights reserved.
# The file LICENCE, distributed with this code, contains details of the terms
# under which the code may be used.
# -----------------------------------------------------------------------------
"""
Helper functions for cloning git sources in command line builds

Merge conflicts are resolved file by file using rules read from environment
variables. Paths are relative to the top-level of the repo:

CONFLICT_RULES
    Comma-separated `pattern=strategy` rules; the first matching rule wins.
    A pattern containing `*`, `?` or `[` is a glob matched against the whole
    path (`*` also matches `/`), otherwise it matches that file or everything
    under that directory. Strategies:
      ours   - keep the version merged so far (removed if it has none)
      theirs - take the version from the branch being merged (removed if it
               has none)
      union  - keep the lines from both sides, for list-like files; if only
               one side has the file, keep it
      fail   - leave the conflict for the user
CONFLICT_IGNORES
    Comma-separated paths resolved with `ours`, checked after CONFLICT_RULES.
    If neither variable is set, DEFAULT_CONFLICT_RULES is used.
CONFLICT_RERERE_CACHE
    Directory for a shared `git rerere` cache. If set, conflicts that someone
    has already resolved and committed in a clone using the same cache are
    resolved automatically with that recorded resolution.

Before merging, the release (newest YYYY.MM.N tag contained) of each branch of
the dependencies listed in RELEASE_CHECK (comma-separated, default lfric_apps,
empty to disable) is compared with the first entry's. A branch containing a
newer release, or based on a release from an older year and month, is
rejected; one on an older patch release of the same year and month is merged
with a warning.

With the local mirrors, a fork's ref is fetched as <user>/<ref> (branches) and,
if not found, as the tag refs/tags/<ref>, as the mirrors keep fork tags
without the user.

clone_and_merge() fetches every branch and checks its release before merging
any, then leaves out branches that cannot be fetched, are on a different
release or have unresolved conflicts, and merges the rest, so a single run
reports every problem (as one MergeProblemsError).
"""

import fnmatch
import os
import re
import subprocess
import tempfile
from datetime import datetime
from typing import Optional, Union
from pathlib import Path
from shutil import rmtree
import shlex
import logging

logger = logging.getLogger(__name__)


class SubprocessRunError(Exception):
    def __init__(self, command, returncode, stdout, stderr):
        self.command = command
        self.returncode = returncode
        self.stdout = stdout
        self.stderr = stderr
        self.message = (
            f"Errorcode {returncode} raised when running command '{command}\n\n"
            f"stdout:\n{stdout}\n\nstderr:\n{stderr}"
        )
        super().__init__(self.message)


def run_command(
    command: str, check: bool = True, capture: bool = True, timeout: int = 600
) -> Optional[subprocess.CompletedProcess]:
    """
    Run a subprocess command and return the result object
    Inputs:
        - command, str with command to run
    Outputs:
        - result object from subprocess.run
    """

    args = shlex.split(command)

    try:
        result = subprocess.run(
            args,
            capture_output=capture,
            text=capture,
            timeout=timeout,
            shell=False,
            check=False,
        )
        if check and result.returncode != 0:
            err_msg = (result.stderr or "").strip()
            logger.error(f"[FAIL] Command failed: {command}\nError: {err_msg}")
            raise SubprocessRunError(
                command, result.returncode, result.stdout, result.stderr
            )
        return result

    except (subprocess.TimeoutExpired, FileNotFoundError) as e:
        logger.error(f"[FAIL] Execution error for '{args[0]}': {e}")
        raise


def validate_dependencies(dependencies: dict) -> None:
    """
    Check that the dependencies file dictionary matches format expectations.
    Each dictionary value should be a list of dictionaries (or a single dictionary)
    Those dictionaries should have a "source" and a "ref" key
    """
    if not isinstance(dependencies, dict):
        raise TypeError(
            "The dependencies object should be a dict with keys as source repositories"
        )
    for item, values in dependencies.items():
        err_message = (
            f"The dependency {item} does not contain a list of dictionaries (or a "
            "single dictionary) with keys of 'source' and 'ref'.\nPlease edit your "
            "dependencies.yaml file to satisfy this."
        )

        if isinstance(values, dict):
            values = [values]
        if not isinstance(values, list):
            raise TypeError(err_message)

        for entry in values:
            if not isinstance(entry, dict):
                raise TypeError(err_message)
            if "source" not in entry or "ref" not in entry:
                raise ValueError(err_message)


def datetime_str() -> str:
    """
    Create and return a datetime string at the current time
    """
    return datetime.now().strftime("%Y-%m-%d %H:%M:%S")


class ReleaseMismatchError(RuntimeError):
    """A branch is based on a different release than the base"""


class MergeConflictError(RuntimeError):
    """A branch has merge conflicts that the conflict rules do not resolve"""


class MergeProblemsError(RuntimeError):
    """
    Every problem found while merging the sources of one dependency: branches
    that could not be fetched, are on a different release, or conflict
    """

    def __init__(self, dependency: str, problems: list[str]):
        self.dependency = dependency
        self.problems = problems
        lines = [
            "",
            f"{len(problems)} problem(s) found merging the {dependency} sources.",
        ]
        if len(problems) > 1:
            lines.append(
                "Branches with a problem are left out, so each later branch is "
                "checked against the branches above it that merged."
            )
        for n, problem in enumerate(problems, 1):
            lines += ["", f"--- Problem {n} of {len(problems)} " + "-" * 40, problem]
        super().__init__("\n".join(lines))


def clone_and_merge(
    opts: Union[list, dict],
    loc: Path,
    use_mirrors: bool,
    mirror_loc: Path,
    warnings: list[str] | None = None,
) -> list[dict[str, str]]:
    """
    Wrapper script for calling get_source and merge_source for a single dependency

    Every later entry is fetched and, for dependencies in RELEASE_CHECK, has its
    release checked before anything is merged. Entries that cannot be fetched,
    are on a different release or have unresolved conflicts are left out and
    the rest are still merged, so that one run reports every problem, raised
    together as a MergeProblemsError.

    opts: dict or list of dicts for a dependency in the dependencies file
    loc: path to location to clone to
    use_mirrors: bool, use local git mirrors if true
    mirror_loc: path to local git mirrors
    warnings: if given, warnings that do not stop the merge (branches on an
        older patch release) are appended to it as well as logged

    Returns the entries with each ref replaced by the commit merged, except a
    first entry synced from a local working copy, which is kept as it is.
    """
    if not isinstance(opts, list):
        opts = [opts]
    for values in opts:
        if values["ref"] is None:
            values["ref"] = ""

    # Clone the first provided source
    first, later = opts[0], opts[1:]
    get_source(first["source"], first["ref"], loc, use_mirrors, mirror_loc)
    pinned = [dict(first)]
    if ".git" in first["source"]:
        pinned[0]["ref"] = run_git(loc, "rev-parse", "HEAD").stdout.strip()

    # Fetch every later source and check its release before merging any
    problems = []
    fetched = {}
    for i, values in enumerate(later):
        try:
            fetched[i] = fetch_source(
                values["source"], values["ref"], loc, use_mirrors, mirror_loc
            )
        except SubprocessRunError as err:
            problems.append(fetch_failure(values, err))
    if release_checked(loc.name) and fetched:
        fetch_release_tags(loc)
        for i, sha in list(fetched.items()):
            try:
                warning = check_release(later[i]["source"], later[i]["ref"], loc, sha)
            except ReleaseMismatchError as err:
                problems.append(str(err).strip("\n"))
                del fetched[i]
                continue
            if warning:
                logger.warning(warning)
                if warnings is not None:
                    warnings.append(warning)

    # For all other sources, attempt to merge into the first
    for i, values in enumerate(later):
        if i not in fetched:
            continue
        try:
            sha = merge_source(
                values["source"], values["ref"], loc, use_mirrors, mirror_loc
            )
        except MergeConflictError as err:
            problems.append(str(err).strip("\n"))
            run_command(f"git -C {loc} merge --abort", check=False)
            continue
        pinned.append({**values, "ref": sha})

    if problems:
        raise MergeProblemsError(loc.name, problems)
    return pinned


def fetch_failure(values: dict, err: SubprocessRunError) -> str:
    """
    Describe a dependencies.yaml entry that could not be fetched
    """

    lines = (err.stderr or "").strip().splitlines()
    # Prefer git's "fatal:" line over the generic advice that follows it
    reason = [line for line in lines if line.startswith("fatal:")] or lines[-1:]
    return "\n".join(
        [
            "The following branch could not be fetched:",
            "",
            f"source: {values['source']}",
            f"ref: {values['ref']}",
            "",
            f"git reported: {reason[0] if reason else err.returncode}",
            *[line for line in lines if line.startswith("(also tried")],
            (
                "Check the source and ref in dependencies.yaml, and that you can "
                "access the repository."
            ),
        ]
    )


def get_source(
    source: str,
    ref: str,
    dest: Path,
    use_mirrors: bool = False,
    mirror_loc: Path = Path(""),
) -> None:
    """
    Call functions to clone or rsync git source
    """

    if ".git" in source:
        if use_mirrors:
            logger.info(
                f"[{datetime_str()}] Cloning {dest.name} from {mirror_loc} at ref {ref}"
            )
            mirror_repo = re.split("[:/]", source)[-1]
            mirror_loc = Path(mirror_loc) / "MetOffice" / mirror_repo
            clone_repo_mirror(source, ref, mirror_loc, dest)
        else:
            logger.info(
                f"[{datetime_str()}] Cloning {dest.name} from {source} at ref {ref}"
            )
            clone_repo(source, ref, dest)
    else:
        logger.info(f"[{datetime_str()}] Syncing {dest.name} at ref {ref}")
        sync_repo(source, ref, dest)


def remote_location(
    source: Path | str, ref: str, use_mirrors: bool, mirror_loc: Path
) -> tuple[Path | str, str]:
    """
    Return the remote to fetch a source from and the ref to fetch
    """

    if not any(
        [g for g in ["https:", "git@", "localmirrors:"] if str(source).startswith(g)]
    ):
        if not ref:
            raise Exception(
                f"Cannot merge local source '{source}' with empty ref.\n"
                "Please enter a valid git ref - if you use a branch, then the latest "
                "commit to that branch will be used."
            )
        remote_path = source
        fetch = ref
    elif use_mirrors:
        mirror_repo = re.split("[:/]", source)[-1]
        remote_path = Path(mirror_loc) / "MetOffice" / mirror_repo
        fetch = determine_mirror_fetch(source, ref)
    else:
        # Not using a clone or the mirrors
        remote_path = source
        fetch = ref
    return remote_path, fetch


def fetch_from_local_remote(
    source: Path | str,
    ref: str,
    dest: Path,
    use_mirrors: bool,
    mirror_loc: Path,
) -> str:
    """
    Fetch a source into dest's FETCH_HEAD through a temporary remote "local"
    and return the commit fetched. The caller must remove the remote.
    """

    remote_path, fetch = remote_location(source, ref, use_mirrors, mirror_loc)
    # Remove a remote left behind by an interrupted run
    run_command(f"git -C {dest} remote remove local", check=False)
    run_command(f"git -C {dest} remote add local {remote_path}")

    command = f"git -C {dest} fetch local {fetch}"
    result = run_command(command, check=False)
    if result.returncode and fetch != ref:
        # The mirrors keep fork branches as <user>/<branch> but fork tags
        # without the user, as refs/tags/<tag>, so try the ref as a tag
        tag = run_command(f"git -C {dest} fetch local refs/tags/{ref}", check=False)
        if not tag.returncode:
            logger.info(f"{fetch} is not in the mirror; using the tag {ref}")
            result = tag
    if result.returncode:
        stderr = result.stderr
        if fetch != ref:
            stderr = f"{stderr}\n(also tried the tag refs/tags/{ref})"
        logger.error(f"[FAIL] Command failed: {command}")
        raise SubprocessRunError(command, result.returncode, result.stdout, stderr)
    return run_git(dest, "rev-parse", "FETCH_HEAD^{commit}").stdout.strip()


def fetch_source(
    source: Path | str,
    ref: str,
    dest: Path,
    use_mirrors: bool = False,
    mirror_loc: Path = Path(""),
) -> str:
    """
    Fetch a source into dest without merging it and return the commit fetched
    """

    try:
        return fetch_from_local_remote(source, ref, dest, use_mirrors, mirror_loc)
    finally:
        run_command(f"git -C {dest} remote remove local", check=False)


def merge_source(
    source: Union[Path, str],
    ref: str,
    dest: Path,
    use_mirrors: bool = False,
    mirror_loc: Path = Path(""),
) -> str:
    """
    Merge git source into a local git clone. Assumes dest is a git clone that this
    source can be merged into. Returns the commit merged.
    Raises MergeConflictError, leaving the merge in progress, if conflicts
    remain after applying the conflict rules.
    """

    logger.info(
        f"[{datetime.now().strftime('%Y-%m-%d %H:%M:%S')}] Merging "
        f"{source} at ref {ref} into {dest.name}"
    )

    try:
        sha = fetch_from_local_remote(source, ref, dest, use_mirrors, mirror_loc)

        enable_rerere(dest, dest.name)

        command = f"git -C {dest} merge --no-gpg-sign --no-edit FETCH_HEAD"
        result = run_command(command, check=False)
        if result.returncode:
            # A merge left in progress means conflicts, possibly all already
            # resolved by rerere; anything else is a real failure
            if merge_in_progress(dest):
                handle_merge_conflicts(source, ref, dest, dest.name)
            else:
                raise SubprocessRunError(
                    command, result.returncode, result.stdout, result.stderr
                )
    finally:
        # Remove the added remote
        run_command(f"git -C {dest} remote remove local", check=False)
    return sha


CONFLICT_STRATEGIES = ("ours", "theirs", "union", "fail")
DEFAULT_CONFLICT_RULES = "dependencies.yaml=ours,rose-stem=ours,CONTRIBUTORS.md=union"
DEFAULT_RELEASE_CHECK = "lfric_apps"
RELEASE_TAG = re.compile(r"^\d{4}\.\d{2}\.\d+$")


def release_key(tag: str) -> tuple[int, ...]:
    return tuple(int(n) for n in tag.split("."))


def newest_release(loc: Path, rev: str) -> Optional[str]:
    """
    Return the newest release tag (YYYY.MM.N) contained in rev, or None
    """

    tags = run_git(loc, "tag", "--merged", rev).stdout.split()
    releases = [t for t in tags if RELEASE_TAG.match(t)]
    if not releases:
        return None
    return max(releases, key=release_key)


def release_checked(dependency: str) -> bool:
    """
    Return whether branches of dependency must be on the base release: it is
    listed in RELEASE_CHECK (default lfric_apps; empty to disable)
    """

    checked = os.environ.get("RELEASE_CHECK", DEFAULT_RELEASE_CHECK).split(",")
    return dependency in [c.strip() for c in checked]


def fetch_release_tags(dest: Path) -> None:
    """
    Release tags are not fetched with a single ref, so get them from the
    repository the base was cloned from
    """

    result = run_command(
        f"git -C {dest} fetch -q --no-tags --no-write-fetch-head origin "
        "+refs/tags/*:refs/tags/*",
        check=False,
    )
    if result.returncode:
        logger.warning(
            f"Could not fetch release tags for {dest.name} from origin; the "
            "release check uses the tags already in the clone\n"
            f"{(result.stderr or '').strip()}"
        )


def check_release(source: str, ref: str, dest: Path, rev: str) -> str | None:
    """
    Check the release that commit rev of the branch is based on against the
    source merged so far (HEAD). Call fetch_release_tags first.

    Raises ReleaseMismatchError if the branch contains a newer release, which
    would bring newer upstream changes into the base, or is based on a release
    from an older year and month. Returns a warning if it is only on an older
    patch release (same YYYY.MM), which usually merges cleanly; else None.
    """

    base = newest_release(dest, "HEAD")
    branch = newest_release(dest, rev)
    if base is None or branch is None:
        logger.warning(
            f"Cannot determine the release of {ref} or of the {dest.name} base; "
            "skipping the release check"
        )
        return None
    if base == branch:
        return None

    older = release_key(branch) < release_key(base)
    if older and release_key(branch)[:2] == release_key(base)[:2]:
        return (
            f"{dest.name} {ref} ({source}) is based on the older patch release "
            f"{branch}; the base is {base}. It is merged, but rebasing it onto "
            f"{base} is recommended."
        )

    relation = "an older" if older else "a newer"
    raise ReleaseMismatchError(
        "\n".join(
            [
                "",
                (
                    f"The following branch is based on {relation} {dest.name} release "
                    "than the base:"
                ),
                "",
                f"source: {source}",
                f"ref: {ref}",
                f"branch release: {branch}",
                f"base release: {base}",
                "",
                (
                    "All branches must be based on the same release as the first "
                    "entry. Options:"
                ),
                (
                    f"  1. Remove the branch: remove or comment out its entry under "
                    f"'{dest.name}' in dependencies.yaml."
                ),
                (
                    f"  2. Rebase it: ask the branch owner to rebase {ref} onto {base}, "
                    "or use a version of the branch that is based on it."
                ),
            ]
        )
    )


def parse_conflict_rules(rules: str) -> list[tuple[str, str]]:
    """
    Parse comma-separated `pattern=strategy` rules into (pattern, strategy) pairs
    """

    parsed = []
    for item in rules.split(","):
        item = item.strip()
        if not item:
            continue
        pattern, sep, strategy = item.rpartition("=")
        strategy = strategy.strip()
        if not sep or not pattern.strip() or strategy not in CONFLICT_STRATEGIES:
            raise ValueError(
                f"Invalid conflict rule '{item}': expected 'pattern=strategy' with "
                f"strategy one of {', '.join(CONFLICT_STRATEGIES)}"
            )
        parsed.append((pattern.strip(), strategy))
    return parsed


def get_conflict_rules() -> list[tuple[str, str]]:
    """
    Build the conflict rules from CONFLICT_RULES and CONFLICT_IGNORES, falling back
    to DEFAULT_CONFLICT_RULES if neither is set
    """

    rules = parse_conflict_rules(os.environ.get("CONFLICT_RULES", ""))
    ignores = os.environ.get("CONFLICT_IGNORES", "")
    rules += [(p.strip(), "ours") for p in ignores.split(",") if p.strip()]
    return rules or parse_conflict_rules(DEFAULT_CONFLICT_RULES)


def path_matches(path: str, pattern: str) -> bool:
    """
    Glob patterns match the whole path; plain patterns match the file itself or
    anything below that directory
    """

    if any(c in pattern for c in "*?["):
        return fnmatch.fnmatchcase(path, pattern)
    pattern = pattern.rstrip("/")
    return path == pattern or path.startswith(pattern + "/")


def match_conflict_rule(path: str, rules: list[tuple[str, str]]) -> str:
    """
    Return the strategy of the first rule matching path, or "fail"
    """

    for pattern, strategy in rules:
        if path_matches(path, pattern):
            return strategy
    return "fail"


def run_git(loc: Path, *args: str) -> subprocess.CompletedProcess:
    """
    Run a git command with arguments passed as a list, so paths are never split
    """

    result = subprocess.run(
        ["git", "-C", str(loc), *args], capture_output=True, text=True, check=False
    )
    if result.returncode:
        raise SubprocessRunError(
            f"git -C {loc} {' '.join(args)}",
            result.returncode,
            result.stdout,
            result.stderr,
        )
    return result


def get_unmerged_stages(loc: Path) -> dict[str, set[int]]:
    """
    Return the index stages present for each unmerged path:
    1 = common ancestor, 2 = ours (merged so far), 3 = theirs (being merged)
    """

    stages: dict[str, set[int]] = {}
    output = run_git(loc, "ls-files", "-u", "-z").stdout
    for entry in output.split("\0"):
        if not entry:
            continue
        info, path = entry.split("\t", 1)
        stages.setdefault(path, set()).add(int(info.split()[2]))
    return stages


def resolve_conflict(loc: Path, path: str, stages: set[int], strategy: str) -> str:
    """
    Resolve one unmerged path with the given strategy and stage the result.
    Returns a short description of what was done.
    """

    if strategy == "union":
        if {2, 3} <= stages:
            return union_merge(loc, path, stages)
        # Only one side has the file (modify/delete): keep it
        strategy = "ours" if 2 in stages else "theirs"

    stage = 2 if strategy == "ours" else 3
    if stage in stages:
        run_git(loc, "checkout", f"--{strategy}", "--", path)
        run_git(loc, "add", "-f", "--", path)
        return f"kept {strategy}"
    run_git(loc, "rm", "-q", "-f", "--", path)
    return f"removed ({strategy} has no version)"


def union_merge(loc: Path, path: str, stages: set[int]) -> str:
    """
    Merge both sides of path keeping the lines from each side of every conflict
    """

    with tempfile.TemporaryDirectory() as tmp:
        files = {}
        for stage, name in ((1, "base"), (2, "ours"), (3, "theirs")):
            files[name] = Path(tmp) / name
            content = b""
            if stage in stages:
                content = subprocess.run(
                    ["git", "-C", str(loc), "show", f":{stage}:{path}"],
                    capture_output=True,
                    check=True,
                ).stdout
            files[name].write_bytes(content)
        # Exit status is the number of conflicts (always 0 with --union), or
        # negative (> 127 here) on error
        merged = subprocess.run(
            [
                "git",
                "merge-file",
                "--union",
                "-p",
                str(files["ours"]),
                str(files["base"]),
                str(files["theirs"]),
            ],
            capture_output=True,
            check=False,
        )
        if merged.returncode > 127:
            raise SubprocessRunError(
                "git merge-file --union", merged.returncode, "", merged.stderr
            )
    (loc / path).write_bytes(merged.stdout)
    run_git(loc, "add", "-f", "--", path)
    return "combined both sides"


def handle_merge_conflicts(source: str, ref: str, loc: Path, dependency: str) -> None:
    """
    Resolve each conflicted file using the first matching conflict rule (see the
    module docstring). Raise an error listing any files left unresolved, otherwise
    commit the merge.
    """

    rules = get_conflict_rules()
    unresolved = {}
    for path, stages in sorted(get_unmerged_stages(loc).items()):
        strategy = match_conflict_rule(path, rules)
        if strategy == "fail":
            unresolved[path] = stages
            continue
        action = resolve_conflict(loc, path, stages, strategy)
        logger.warning(f"Resolved merge conflict in {path} ({strategy}): {action}")

    if unresolved:
        raise MergeConflictError(
            conflict_report(source, ref, loc, dependency, unresolved)
        )

    run_command(f"git -C {loc} commit --no-gpg-sign --no-edit")


def describe_conflict(stages: set[int], ref: str) -> str:
    """
    Describe a conflict from the index stages present for the path
    """

    if 2 not in stages:
        return f"deleted by an earlier branch, modified in {ref}"
    if 3 not in stages:
        return f"modified by an earlier branch, deleted in {ref}"
    if 1 not in stages:
        return f"added by an earlier branch and by {ref}"
    return f"changed by an earlier branch and by {ref}"


def earlier_changes(loc: Path, path: str) -> list[str]:
    """
    Return the subjects of commits already merged into the source (not in the
    branch being merged) that changed path; merges of earlier dependencies.yaml
    entries read "Merge branch '<ref>' of <source>". Best effort only.
    """

    try:
        output = run_git(
            loc,
            "log",
            "--first-parent",
            "--format=%s",
            "HEAD",
            "^MERGE_HEAD",
            "--",
            path,
        ).stdout
    except SubprocessRunError:
        return []
    return list(dict.fromkeys(line for line in output.splitlines() if line))[:3]


def conflict_report(
    source: str, ref: str, loc: Path, dependency: str, unresolved: dict[str, set[int]]
) -> str:
    """
    Build the error message for unresolved conflicts, with options to fix them
    """

    owner = re.split("[:/]", str(source).rstrip("/"))
    owner = owner[-2] if len(owner) >= 2 else str(source)
    lines = [
        "",
        (
            "A merge conflict has been identified while merging the following branch "
            f"into the {dependency} source:"
        ),
        "",
        f"source: {source}",
        f"ref: {ref}",
        "",
        "with conflicting files:",
    ]
    for path, stages in unresolved.items():
        lines.append(f"  {path}")
        lines.append(f"      {describe_conflict(stages, ref)}")
        for subject in earlier_changes(loc, path):
            lines.append(f"      earlier change: {subject}")
    lines += [
        "",
        (
            "These will need changing in the source branches to be usable together. "
            "Options:"
        ),
        (
            f"  1. Drop the branch: if {ref} is not needed for this run, remove or "
            f"comment out its entry under '{dependency}' in dependencies.yaml."
        ),
        (
            f"  2. Ask the branch owner ({owner}) to resolve it, e.g. by rebasing "
            f"{ref} onto the same release as the first entry, or by merging in the "
            "earlier branch it conflicts with (see 'earlier change' above)."
        ),
        (
            "  3. Create a resolution branch: start from the first entry's ref, merge "
            "the entries above and this one, fix the files above, push it and use it "
            "in place of this entry."
        ),
        (
            "  4. If keeping one side is acceptable (e.g. housekeeping files), add a "
            "rule such as '<path>=ours' to CONFLICT_RULES."
        ),
    ]
    return "\n".join(lines)


def merge_in_progress(loc: Path) -> bool:
    """
    Return whether a merge has been started but not committed
    """

    result = run_command(f"git -C {loc} rev-parse -q --verify MERGE_HEAD", check=False)
    return result.returncode == 0


def enable_rerere(loc: Path, dependency: str) -> None:
    """
    If CONFLICT_RERERE_CACHE is set, turn on git rerere in the clone with its
    resolution cache shared at $CONFLICT_RERERE_CACHE/<dependency>
    """

    cache = os.environ.get("CONFLICT_RERERE_CACHE")
    if not cache:
        return
    shared = Path(cache) / dependency
    shared.mkdir(parents=True, exist_ok=True)
    rr_cache = loc / ".git" / "rr-cache"
    if not rr_cache.is_symlink():
        if rr_cache.exists():
            rmtree(rr_cache)
        rr_cache.symlink_to(shared.resolve())
    run_command(f"git -C {loc} config rerere.enabled true")
    run_command(f"git -C {loc} config rerere.autoUpdate true")


def check_existing(loc: Path) -> bool:
    """
    Return whether the repository already exists. If it does but isn't a git
    repo, exit now as we don't want to overwrite it.
    """

    if loc.exists():
        if not Path(loc / ".git").exists():
            raise FileExistsError(
                f"The destination, '{loc}', already exists but isn't a git directory. "
                "Exiting so as to not overwrite it."
            )
        return True
    return False


def clone_repo_mirror(
    repo_source: str,
    repo_ref: str,
    mirror_loc: Path,
    loc: Path,
) -> None:
    """
    Clone a repo source using a local git mirror.
    Assume the mirror is set up as per the Met Office
    - repo_source: ssh url of the source repository
    - repo_ref: git ref for the source. An empty string will get the default branch
    - mirror_loc: path to the local git mirrors
    - loc: path to clone the repository to
    """

    fetch = determine_mirror_fetch(repo_source, repo_ref) if repo_ref else "HEAD"
    if check_existing(loc):
        # If not provided a ref, pull the latest version of the current branch.
        if not repo_ref:
            run_command(f"git -C {loc} pull")
            return
        # Update existing repository.
        run_command(f"git -C {loc} fetch origin {fetch}")
        run_command(f"git -C {loc} checkout FETCH_HEAD")
    else:
        # Clone if the repo doesn't exist. If the mirror is local we don't copy
        # the objects to make it much faster.
        try:
            run_command(f"git clone --shared --no-checkout {mirror_loc} {loc}")
            run_command(f"git -C {loc} checkout {fetch}")
        except SubprocessRunError:
            logger.error(
                "Cloning from local mirror failed. "
                "Check your local guidance on how to set up mirror access."
            )
            raise


def determine_mirror_fetch(repo_source: str, repo_ref: str) -> str:
    """
    Determine the fetch ref for the git mirrors
    """

    repo_source = repo_source.removeprefix("git@github.com:")
    repo_source = repo_source.removeprefix("https://github.com/")
    user = repo_source.split("/")[0]
    # Check that the user is different to the Upstream User
    if "MetOffice" in user:
        user = None

    # If the ref is a hash then we don't need the fork user as part of the fetch.
    # Equally, if the user is the Upstream User, it's not needed
    if not user or re.match(r"^\s*([0-9a-f]{40})\s*$", repo_ref):
        fetch = repo_ref
    else:
        fetch = f"{user}/{repo_ref}"

    return fetch


def clone_repo(repo_source: str, repo_ref: str, loc: Path) -> None:
    """
    Clone the repo and checkout the provided ref
    Only if a remote source
    - repo_source: ssh url of the source repository
    - repo_ref: git ref for the source. An empty string will get the default branch
    - loc: path to clone the repository to
    """

    if not check_existing(loc):
        # Create a clean clone location
        loc.mkdir(parents=True)

        # This process is equivalent to doing a git clone
        # It saves a small amount of space by not fetching all refs
        commands = (
            f"git -C {loc} init",
            f"git -C {loc} remote add origin {repo_source}",
            f"git -C {loc} fetch origin {repo_ref}",
            f"git -C {loc} checkout FETCH_HEAD",
            f"git -C {loc} fetch origin main:main",
        )
        for command in commands:
            run_command(command)
    else:
        commands = (
            f"git -C {loc} fetch origin {repo_ref}",
            f"git -C {loc} checkout FETCH_HEAD",
        )
        for command in commands:
            run_command(command)


def sync_repo(repo_source: Union[str, Path], repo_ref: str, loc: Path) -> None:
    """
    Rsync a local git clone and checkout the provided ref
    """

    repo_source = str(repo_source)

    # Remove if this clone already exists
    if loc.exists():
        rmtree(loc)

    # Create a clean clone location
    loc.mkdir(parents=True)

    exclude_dirs = []
    try:
        host, path = repo_source.split(":", 1)
        result = run_command(f"ssh {host} git -C {path} status --ignored -s")
    except ValueError:
        # In case the path does not contain `host:` - see if it can be accessed locally
        result = run_command(f"git -C {repo_source} status --ignored -s")
    for ignore_file in result.stdout.split("\n"):
        ignore_file = ignore_file.strip()
        if not ignore_file.startswith("!!"):
            continue
        ignore_file = ignore_file.removeprefix("!!").strip()
        exclude_dirs.append(ignore_file)

    # Trailing slash required for rsync
    command = f"rsync -av {repo_source}/ {loc}"
    for item in exclude_dirs:
        command = f"{command} --exclude '{item}'"
    run_command(command)

    # Fetch the main branch from origin
    # Ignore errors - these are likely because the main branch already exists
    # Instead write them as warnings
    command = f"git -C {loc} fetch origin main:main"
    result = run_command(command, check=False)
    if result and result.returncode:
        logger.warning(
            "Fetching main from origin resulted in an error."
            "This is likely due to the main branch already existing"
            f"\nError message:\n\n{result.stderr}"
        )

    if repo_ref:
        command = f"git -C {loc} checkout {repo_ref}"
        run_command(command)


def set_https(dependencies: dict) -> dict:
    """
    Change sources in a dependencies dictionary to use https instead of ssh
    """

    logger.info("Modifying Dependencies to use https")
    for dependency, opts in dependencies.items():
        if not isinstance(opts, list):
            opts = [opts]
        for i, values in enumerate(opts):
            if values["source"].startswith("git@github.com:"):
                values["source"] = values["source"].replace(
                    "git@github.com:", "https://github.com/"
                )
                opts[i] = values
        dependencies[dependency] = opts

    return dependencies
