# -----------------------------------------------------------------------------
# (C) Crown copyright Met Office. All rights reserved.
# The file LICENCE, distributed with this code, contains details of the terms
# under which the code may be used.
# -----------------------------------------------------------------------------
"""
Unit tests for check_merge_conflicts
"""

import json
import subprocess

import pytest

from .. import check_merge_conflicts
from ..check_merge_conflicts import main, parse_rules, path_matches


def git(loc, *args):
    subprocess.run(["git", "-C", str(loc), *args], check=True, capture_output=True)


@pytest.fixture
def upstream(tmp_path, monkeypatch):
    """
    A repository with release tags and branches:
      2026.07.0 - older release
      2026.07.1 - base release
      2026.07.3 - main: changes a.F90, deletes rose-stem/old.txt
      drift     - from 2026.07.1 with main (2026.07.3) merged in
      rs        - from 2026.07.1: changes a.F90 and rose-stem/old.txt
      clean     - from 2026.07.1: adds a new file
      older     - from 2026.07.0: adds a new file
    """

    for var in ("CONFLICT_RULES", "CONFLICT_IGNORES", "RELEASE_CHECK"):
        monkeypatch.delenv(var, raising=False)
    for role in ("AUTHOR", "COMMITTER"):
        monkeypatch.setenv(f"GIT_{role}_NAME", "Testing")
        monkeypatch.setenv(f"GIT_{role}_EMAIL", "Testing")

    repo = tmp_path / "upstream"
    (repo / "rose-stem").mkdir(parents=True)
    git(repo, "init", "-q", "-b", "main")
    (repo / "README").write_text("old release\n")
    git(repo, "add", ".")
    git(repo, "commit", "-q", "-m", "older")
    git(repo, "tag", "2026.07.0")
    (repo / "a.F90").write_text("1\n2\n3\n")
    (repo / "rose-stem" / "old.txt").write_text("old\n")
    git(repo, "add", ".")
    git(repo, "commit", "-q", "-m", "base")
    git(repo, "tag", "2026.07.1")

    (repo / "a.F90").write_text("1\nmain\n3\n")
    git(repo, "rm", "-q", "rose-stem/old.txt")
    git(repo, "commit", "-q", "-am", "main")
    git(repo, "tag", "2026.07.3")

    git(repo, "switch", "-q", "-c", "drift", "2026.07.1")
    (repo / "d.F90").write_text("d\n")
    git(repo, "add", ".")
    git(repo, "commit", "-q", "-m", "drift")
    git(repo, "merge", "-q", "--no-edit", "main")

    git(repo, "switch", "-q", "-c", "rs", "2026.07.1")
    (repo / "a.F90").write_text("1\nrs\n3\n")
    (repo / "rose-stem" / "old.txt").write_text("changed\n")
    git(repo, "commit", "-q", "-am", "rs")

    git(repo, "switch", "-q", "-c", "clean", "2026.07.1")
    (repo / "new.F90").write_text("new\n")
    git(repo, "add", ".")
    git(repo, "commit", "-q", "-m", "clean")

    git(repo, "switch", "-q", "-c", "older", "2026.07.0")
    (repo / "old.F90").write_text("old\n")
    git(repo, "add", ".")
    git(repo, "commit", "-q", "-m", "older branch")
    git(repo, "switch", "-q", "main")
    return repo


def check(tmp_path, upstream, refs, *args):
    """
    Write a dependencies.yaml merging refs onto 2026.07.1 and run the check.
    Returns the exit status and the JSON report for the repository.
    """

    entries = "".join(
        f"  - source: {upstream}\n    ref: {ref}\n" for ref in ["2026.07.1", *refs]
    )
    deps = tmp_path / "dependencies.yaml"
    deps.write_text(f"repo:\n{entries}")
    report = tmp_path / "report.json"
    status = main(
        [
            str(deps),
            "--cache-dir",
            str(tmp_path / "cache"),
            "--json",
            str(report),
            "--conflict-ignores",
            "rose-stem",
            *args,
        ]
    )
    return status, json.loads(report.read_text())["repositories"]["repo"]


def test_rules():
    rules = parse_rules("*/versions.py=theirs, rose-stem=ours")
    assert rules == [("*/versions.py", "theirs"), ("rose-stem", "ours")]
    assert path_matches("a/rose-meta/versions.py", "*/versions.py")
    assert path_matches("rose-stem/app/x.conf", "rose-stem")
    assert not path_matches("rose-stemmed/x", "rose-stem")
    for bad in ("rose-stem", "rose-stem=newest"):
        with pytest.raises(ValueError):
            parse_rules(bad)


def test_clean_merges_pass(tmp_path, upstream, capsys):
    status, rep = check(tmp_path, upstream, ["clean", "rs"])
    assert status == 0
    assert [s["outcome"] for s in rep["steps"]] == ["clean", "clean"]
    assert "Extract would succeed" in capsys.readouterr().out


def test_legacy_reports_drift_and_ours_failure(tmp_path, upstream):
    status, rep = check(tmp_path, upstream, ["drift", "rs"], "--resolver", "legacy")
    assert status == 1
    drift = rep["drift"]
    assert [d["status"] for d in drift.values()] == ["ahead", "ok"]
    assert next(iter(drift.values()))["branch_release"] == "2026.07.3"

    merged, failed = rep["steps"]
    assert merged["outcome"] == "clean"
    assert failed["outcome"] == "fail-ours"
    assert failed["missing_ours"] == ["rose-stem/old.txt"]
    assert failed["conflicts"] == {"code": ["a.F90"]}


def test_rules_resolve_one_sided_files(tmp_path, upstream):
    status, rep = check(tmp_path, upstream, ["drift", "rs"])
    assert status == 1
    failed = rep["steps"][1]
    assert failed["outcome"] == "fail-conflict"
    assert failed["missing_ours"] == []
    assert failed["auto_resolved"] == ["rose-stem/old.txt"]
    assert failed["conflicts"] == {"code": ["a.F90"]}
    assert [n for row in rep["pairwise"].values() for n in row.values()] == [1, 1]


def test_release_check(tmp_path, upstream):
    """
    Branches on an older or newer release fail when the repository is release
    checked, and are only a warning otherwise
    """

    refs = ["older", "drift", "clean"]
    status, rep = check(tmp_path, upstream, refs, "--release-check", "repo")
    assert status == 1
    assert [d["status"] for d in rep["drift"].values()] == ["older", "ahead", "ok"]
    outcomes = [s["outcome"] for s in rep["steps"]]
    assert outcomes == ["fail-release", "fail-release", "clean"]

    status, rep = check(tmp_path, upstream, ["older", "clean"], "--no-fetch")
    assert status == 0
    assert [s["outcome"] for s in rep["steps"]] == ["clean", "clean"]


def test_release_mismatch_not_merged(tmp_path, upstream, capsys):
    """
    A branch failing the release check is not merged into the simulation, so
    later branches are not blamed for conflicts it brings in
    """

    status, rep = check(tmp_path, upstream, ["drift", "rs"], "--release-check", "repo")
    assert status == 1
    rejected, later = rep["steps"]
    assert rejected["outcome"] == "fail-release"
    assert "later steps are checked without it" in rejected["message"]
    # rs only conflicts with the newer release that drift brings in
    assert later["outcome"] == "clean"
    assert later["conflicts"] == {}
    assert "pairwise" not in rep
    assert "combination of branches" not in capsys.readouterr().out


def test_legacy_has_no_release_check(tmp_path, upstream):
    """
    The legacy get_git_sources.py does not check releases, so drift is only a
    warning with --resolver legacy
    """

    status, rep = check(
        tmp_path,
        upstream,
        ["older", "clean"],
        "--resolver",
        "legacy",
        "--release-check",
        "repo",
    )
    assert status == 0
    assert [d["status"] for d in rep["drift"].values()] == ["older", "ok"]
    assert [s["outcome"] for s in rep["steps"]] == ["clean", "clean"]


def test_fetch_by_commit_hash(tmp_path, upstream):
    """
    Refs given as a full commit hash are fetched
    """

    sha = subprocess.run(
        ["git", "-C", str(upstream), "rev-parse", "clean"],
        check=True,
        capture_output=True,
        text=True,
    ).stdout.strip()
    status, rep = check(tmp_path, upstream, [sha])
    assert status == 0
    fetched = [e["sha"] for e in rep["entries"].values() if e["ref"] == sha]
    assert fetched == [sha]


@pytest.mark.parametrize(
    "version, ok",
    [("git version 2.37.9", False), ("git version 2.38.0", True), ("2.52.0", True)],
)
def test_git_version_check(monkeypatch, version, ok):
    def fake_run(*args, **kwargs):
        return subprocess.CompletedProcess(args, 0, stdout=version, stderr="")

    monkeypatch.setattr(check_merge_conflicts.subprocess, "run", fake_run)
    error = check_merge_conflicts.git_version_error()
    assert (error is None) == ok
    if not ok:
        assert "2.38 or later" in error
