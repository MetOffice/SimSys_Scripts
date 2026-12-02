# -----------------------------------------------------------------------------
# (C) Crown copyright Met Office. All rights reserved.
# The file LICENCE, distributed with this code, contains details of the terms
# under which the code may be used.
# -----------------------------------------------------------------------------
"""
Unit tests for get_git_sources
"""

import os
import subprocess
from shlex import split
from pathlib import Path
import pytest

from ..get_git_sources import (
    SubprocessRunError,
    validate_dependencies,
    determine_mirror_fetch,
    set_https,
    clone_repo,
    clone_repo_mirror,
    sync_repo,
    check_existing,
    merge_source,
    get_conflict_rules,
    match_conflict_rule,
    run_command,
)


@pytest.fixture(scope="session")
def setup_sources(tmpdir_factory):
    """
    Setup a tempdir for cloning into, a mirror of SimSys_Scripts and a local clone of
    SimSys_Scripts
    Use SimSys_Scripts as a public repo
    """

    location = tmpdir_factory.mktemp("data")
    os.chdir(location)

    # Setup local mirror
    subprocess.run(
        split("git clone --mirror https://github.com/MetOffice/SimSys_Scripts.git"),
        check=True,
    )

    # Create local clone
    subprocess.run(
        split("git clone https://github.com/MetOffice/SimSys_Scripts.git"), check=True
    )
    subprocess.run(split("git -C SimSys_Scripts checkout 2025.12.1"))

    # Create a non-git repo to test check_existing
    existing = Path(location) / "empty_dir"
    existing.mkdir()

    # Create 2 clones with conflicting commits
    for i in range(2):
        subprocess.run(split(f"cp -r SimSys_Scripts merge{i}"), check=True)
        subprocess.run(split(f"git -C merge{i} switch -c merge{i}"), check=True)
        with open(f"merge{i}/merge.txt", "w") as f:
            f.write(f"merge{i}")
        subprocess.run(split(f"git -C merge{i} add merge.txt"), check=True)
        subprocess.run(
            split(f"git  -C merge{i} commit -a -m 'merge conflict'"),
            check=True,
        )

    return Path(location)


def test_clone_repo(setup_sources):
    """
    Test cloning from a github source
    """

    output_loc = setup_sources / "github_clone"
    assert (
        clone_repo(
            "https://github.com/MetOffice/SimSys_Scripts.git", "2025.12.1", output_loc
        )
        is None
    )
    assert Path(output_loc / ".git").is_dir() is True


def test_clone_repo_mirror(setup_sources):
    """
    Test rsyncing a local clone
    """

    output_loc = setup_sources / "mirror_clone"
    mirror_loc = setup_sources / "SimSys_Scripts.git"
    assert (
        clone_repo_mirror(
            "https://github.com/MetOffice/SimSys_Scripts.git",
            "2025.12.1",
            mirror_loc,
            output_loc,
        )
        is None
    )
    assert Path(output_loc / ".git").is_dir() is True


def test_sync_repo(setup_sources):
    """
    Test cloning from a github source
    """

    # Cant test syncing with a hostname in github actions
    source_loc = setup_sources / "SimSys_Scripts"
    output_loc = setup_sources / "sync_clone"
    assert sync_repo(source_loc, "2025.12.1", output_loc) is None
    assert Path(output_loc / ".git").is_dir() is True


def test_merge_sources(setup_sources):
    """
    Test merge_source
    """

    target_clone = setup_sources / "SimSys_Scripts"

    # Test Remote Source merges cleanly
    assert (
        merge_source(
            "https://github.com/MetOffice/SimSys_Scripts.git",
            "main",
            target_clone,
        )
        is None
    )
    # Test Local Source Merges Cleanly
    assert (
        merge_source(setup_sources / "merge0", "merge0", target_clone, "SimSys_Scripts")
        is None
    )
    # Test Local Source Doesn't Merge
    with pytest.raises(RuntimeError):
        merge_source(setup_sources / "merge1", "merge1", target_clone, "SimSys_Scripts")
    # Test Local Source without ref raises error
    with pytest.raises(Exception):
        merge_source(setup_sources / "merge0", "", target_clone, "SimSys_Scripts")


def test_check_exists(setup_sources):
    """
    Test check_existing
    """

    assert check_existing(setup_sources / "SimSys_Scripts") is True
    assert check_existing(setup_sources / "does_not_exist") is False

    with pytest.raises(FileExistsError):
        check_existing(setup_sources / "empty_dir")


def test_validate_dependencies():
    valid = {
        "repo1": {"source": "abc", "ref": "123"},
        "repo2": [{"source": "abc", "ref": "123"}, {"source": "abc", "ref": "123"}],
    }
    assert validate_dependencies(valid) is None

    invalid_dependencies = set()
    invalid_dependencies.add(1)
    with pytest.raises(TypeError):
        validate_dependencies(invalid_dependencies)

    invalid_repo_type = {"repo1": invalid_dependencies}
    with pytest.raises(TypeError):
        validate_dependencies(invalid_repo_type)

    invalid_list = {"repo1": [invalid_dependencies]}
    with pytest.raises(TypeError):
        validate_dependencies(invalid_list)

    missing_source = {"repo1": {"ref": "123"}}
    with pytest.raises(ValueError):
        validate_dependencies(missing_source)

    missing_ref = {"repo1": {"source": "abc"}}
    with pytest.raises(ValueError):
        validate_dependencies(missing_ref)


def test_determine_mirror_fetch():
    """
    Test determine_mirror_fetch
    """

    # Test MetOffice User
    assert (
        determine_mirror_fetch("git@github.com:MetOffice/SimSys_Scripts.git", "ref")
        == "ref"
    )
    assert (
        determine_mirror_fetch("https://github.com/MetOffice/SimSys_Scripts.git", "ref")
        == "ref"
    )

    # Test using hash
    commit_hash = "ba965768395de47de064a60ee769471e3868e02d"
    assert (
        determine_mirror_fetch(
            "git@github.com:user_name/SimSys_Scripts.git", commit_hash
        )
        == commit_hash
    )
    assert (
        determine_mirror_fetch(
            "https://github.com/user_name/SimSys_Scripts.git", commit_hash
        )
        == commit_hash
    )

    # Test using user and branch
    user_name = "user_name"
    branch = "branch"
    assert (
        determine_mirror_fetch(f"git@github.com:{user_name}/SimSys_Scripts.git", branch)
        == f"{user_name}/{branch}"
    )
    assert (
        determine_mirror_fetch(
            f"https://github.com/{user_name}/SimSys_Scripts.git", branch
        )
        == f"{user_name}/{branch}"
    )


def test_set_https():
    """
    Test set_https
    """

    input_dict = {
        "repo1": {
            "source": "git@github.com:MetOffice/SimSys_Scripts.git",
            "ref": "123",
        },
        "repo2": [
            {"source": "git@github.com:MetOffice/lfric_apps.git", "ref": "123"},
            {"source": "git@github.com:MetOffice/lfric_apps.git", "ref": "456"},
        ],
        "repo3": {
            "source": "https://github.com/MetOffice/lfric_core.git",
            "ref": "123",
        },
        "repo4": {"source": "hostname:/path/to/repository", "ref": "123"},
    }
    output_dict = {
        "repo1": [
            {"source": "https://github.com/MetOffice/SimSys_Scripts.git", "ref": "123"}
        ],
        "repo2": [
            {"source": "https://github.com/MetOffice/lfric_apps.git", "ref": "123"},
            {"source": "https://github.com/MetOffice/lfric_apps.git", "ref": "456"},
        ],
        "repo3": [
            {"source": "https://github.com/MetOffice/lfric_core.git", "ref": "123"}
        ],
        "repo4": [{"source": "hostname:/path/to/repository", "ref": "123"}],
    }

    assert set_https(input_dict) == output_dict


def git(loc, *args):
    return subprocess.run(
        ["git", "-C", str(loc), *args], check=True, capture_output=True, text=True
    ).stdout


@pytest.fixture
def conflicting_repos(tmp_path, monkeypatch):
    """
    A clone at "dest" and a branch "theirs" in "fork" that conflict on:
      rose-stem/kgo.txt - deleted in dest, modified in fork (one-sided)
      CONTRIBUTORS.md   - a different line added on each side
      code.F90          - a different change on each side
    """

    for var in ("CONFLICT_RULES", "CONFLICT_IGNORES", "CONFLICT_RERERE_CACHE"):
        monkeypatch.delenv(var, raising=False)
    for role in ("AUTHOR", "COMMITTER"):
        monkeypatch.setenv(f"GIT_{role}_NAME", "Testing")
        monkeypatch.setenv(f"GIT_{role}_EMAIL", "Testing")

    upstream = tmp_path / "upstream"
    (upstream / "rose-stem").mkdir(parents=True)
    git(upstream, "init", "-q", "-b", "main")
    (upstream / "rose-stem" / "kgo.txt").write_text("kgo\n")
    (upstream / "CONTRIBUTORS.md").write_text("alice\n")
    (upstream / "code.F90").write_text("x = 1\n")
    git(upstream, "add", ".")
    git(upstream, "commit", "-q", "-m", "base")

    fork = tmp_path / "fork"
    git(tmp_path, "clone", "-q", str(upstream), str(fork))
    git(fork, "switch", "-q", "-c", "theirs")
    (fork / "rose-stem" / "kgo.txt").write_text("new kgo\n")
    (fork / "CONTRIBUTORS.md").write_text("alice\ncarol\n")
    (fork / "code.F90").write_text("x = 3\n")
    git(fork, "commit", "-q", "-am", "theirs")

    git(upstream, "rm", "-q", "rose-stem/kgo.txt")
    (upstream / "CONTRIBUTORS.md").write_text("alice\nbob\n")
    (upstream / "code.F90").write_text("x = 2\n")
    git(upstream, "commit", "-q", "-am", "ours")

    def make_dest(name="dest"):
        # The clone directory name is the dependency name, which keys the
        # shared rerere cache, so clones go in separate parents
        dest = tmp_path / name / "lfric_apps"
        dest.parent.mkdir()
        git(tmp_path, "clone", "-q", str(upstream), str(dest))
        return dest

    return make_dest, fork


def test_conflict_rules(monkeypatch):
    """
    Test rule parsing and matching
    """

    monkeypatch.delenv("CONFLICT_IGNORES", raising=False)
    monkeypatch.delenv("CONFLICT_RULES", raising=False)
    rules = get_conflict_rules()
    assert match_conflict_rule("rose-stem/site/kgo.txt", rules) == "ours"
    assert match_conflict_rule("CONTRIBUTORS.md", rules) == "union"
    assert match_conflict_rule("rose-stemmed/file", rules) == "fail"

    monkeypatch.setenv("CONFLICT_RULES", "*/versions.py=theirs, rose-stem/app=fail")
    monkeypatch.setenv("CONFLICT_IGNORES", "rose-stem")
    rules = get_conflict_rules()
    assert match_conflict_rule("science/a/rose-meta/b/versions.py", rules) == "theirs"
    assert match_conflict_rule("versions.py", rules) == "fail"
    # First matching rule wins, CONFLICT_IGNORES come after CONFLICT_RULES
    assert match_conflict_rule("rose-stem/app/x.conf", rules) == "fail"
    assert match_conflict_rule("rose-stem/site/kgo.txt", rules) == "ours"

    for bad in ("rose-stem", "rose-stem=newest", "=ours"):
        monkeypatch.setenv("CONFLICT_RULES", bad)
        with pytest.raises(ValueError):
            get_conflict_rules()


def test_merge_resolves_with_rules(conflicting_repos, monkeypatch):
    """
    One-sided files under an "ours" path no longer crash, union keeps both sides
    and unmatched conflicts are still reported
    """

    make_dest, fork = conflicting_repos

    dest = make_dest("unresolved")
    with pytest.raises(RuntimeError, match="code.F90") as err:
        merge_source(fork, "theirs", dest)
    message = str(err.value)
    assert "changed by an earlier branch and by theirs" in message
    assert "earlier change: ours" in message
    assert "Drop the branch" in message

    monkeypatch.setenv(
        "CONFLICT_RULES", "code.F90=theirs,rose-stem=ours,CONTRIBUTORS.md=union"
    )
    dest = make_dest()
    assert merge_source(fork, "theirs", dest) is None
    assert not (dest / "rose-stem" / "kgo.txt").exists()
    assert (dest / "CONTRIBUTORS.md").read_text() == "alice\nbob\ncarol\n"
    assert (dest / "code.F90").read_text() == "x = 3\n"
    assert git(dest, "status", "--porcelain") == ""
    assert len(git(dest, "log", "-1", "--format=%P").split()) == 2


def test_merge_reuses_shared_rerere(conflicting_repos, tmp_path, monkeypatch):
    """
    A resolution committed in one clone is reused by another sharing the cache
    """

    make_dest, fork = conflicting_repos
    monkeypatch.setenv("CONFLICT_RERERE_CACHE", str(tmp_path / "rerere"))

    first = make_dest("first")
    with pytest.raises(RuntimeError, match="code.F90"):
        merge_source(fork, "theirs", first)
    (first / "code.F90").write_text("x = 5\n")
    git(first, "add", "code.F90")
    git(first, "commit", "-q", "--no-edit")

    second = make_dest("second")
    assert merge_source(fork, "theirs", second) is None
    assert (second / "code.F90").read_text() == "x = 5\n"


def test_subprocess_run_error_order():
    """
    The failing command and its return code are reported the right way round
    """

    command = "git -C /does/not/exist status"
    with pytest.raises(SubprocessRunError) as err:
        run_command(command)
    assert err.value.command == command
    assert err.value.returncode == 128


@pytest.fixture
def release_repos(tmp_path, monkeypatch):
    """
    An upstream with releases 2026.07.0 < 2026.07.1 < 2026.07.3 and branches:
      same  - from 2026.07.1
      older - from 2026.07.0
      newer - from 2026.07.1 with 2026.07.3 merged in
    and a function making an lfric_apps clone at 2026.07.1
    """

    monkeypatch.delenv("RELEASE_CHECK", raising=False)
    for role in ("AUTHOR", "COMMITTER"):
        monkeypatch.setenv(f"GIT_{role}_NAME", "Testing")
        monkeypatch.setenv(f"GIT_{role}_EMAIL", "Testing")

    upstream = tmp_path / "upstream"
    upstream.mkdir()
    git(upstream, "init", "-q", "-b", "main")
    for tag in ("2026.07.0", "2026.07.1", "2026.07.3"):
        (upstream / f"{tag}.txt").write_text(tag)
        git(upstream, "add", ".")
        git(upstream, "commit", "-q", "-m", tag)
        git(upstream, "tag", tag)
    for branch, start in (("same", "2026.07.1"), ("older", "2026.07.0")):
        git(upstream, "switch", "-q", "-c", branch, start)
        (upstream / f"{branch}.txt").write_text(branch)
        git(upstream, "add", ".")
        git(upstream, "commit", "-q", "-m", branch)
    git(upstream, "switch", "-q", "-c", "newer", "same")
    git(upstream, "merge", "-q", "--no-edit", "2026.07.3")
    git(upstream, "switch", "-q", "main")

    def make_dest(name):
        dest = tmp_path / name / "lfric_apps"
        dest.parent.mkdir()
        git(tmp_path, "clone", "-q", str(upstream), str(dest))
        git(dest, "checkout", "-q", "2026.07.1")
        return dest

    return make_dest, upstream


def test_merge_checks_release(release_repos, monkeypatch):
    """
    Branches based on an older or newer release than the base are rejected
    """

    make_dest, upstream = release_repos

    assert merge_source(upstream, "same", make_dest("same")) is None
    for branch, relation in (("older", "an older"), ("newer", "a newer")):
        dest = make_dest(branch)
        with pytest.raises(RuntimeError, match=f"based on {relation} lfric_apps"):
            merge_source(upstream, branch, dest)
        # Nothing merged and the temporary remote removed
        assert not (dest / f"{branch}.txt").exists()
        assert "local" not in git(dest, "remote")

    monkeypatch.setenv("RELEASE_CHECK", "")
    assert merge_source(upstream, "older", make_dest("disabled")) is None
