"""Shared machinery for the ecosystem sweeps.

Two tools run real, unaudited ecosystem code under mutsu:

* `dist-compat-sweep.py` — the sampling diagnostic ("does `use <module>` work?"),
  bucketing load failures by root cause;
* `ecosystem-sweep.py` — the exhaustive parity ledger (ADR-0085): every
  distribution's own test suite, run on both rakudo and mutsu.

They share the index reader, the tarball cache, the sandbox wrapper and the TAP
parser, so the security-relevant code (the `bwrap` confinement above all) exists
in one place rather than in two copies that drift.

See docs/ecosystem-parity.md and docs/dist-compat-sweep.md.
"""

from __future__ import annotations

import hashlib
import io
import json
import os
import re
import shutil
import stat
import subprocess
import sys
import tarfile
import tempfile
import time
import urllib.error
import urllib.parse
import urllib.request

# --- ecosystem indexes -------------------------------------------------------

FEZ_URL = "https://360.zef.pm/"
FEZ_CDN = "https://360.zef.pm/"
FEZ_LOCAL = os.path.expanduser("~/.zef/store/fez/fez.json")
# The Raku Ecosystem Archive: the legacy p6c/CPAN distributions that never moved
# to fez. Without it a quarter of the corpus has an unsatisfiable dependency
# closure -- see the coverage table in docs/ecosystem-parity.md section 3.
REA_URL = "https://raw.githubusercontent.com/Raku/REA/main/META.json"

CACHE_DIR = os.path.expanduser("~/.cache/mutsu-ecosystem")

# Names the compiler supplies; never a distribution to resolve. `CORE` is the
# name of rakudo's own core distribution (`CORE:ver<6.d>:auth<perl>`, which a
# distribution lists to require a language version -- Learn::Raku::With) and
# `v6` is the language-version pragma (Touch); neither is an ecosystem
# distribution, so treating them as unresolvable left both `blocked_dep`.
CORE_PROVIDED = {
    "Test", "NativeCall", "nqp", "Telemetry", "MONKEY", "MONKEY-SEE-NO-EVAL",
    "experimental", "lib", "Pod::To::Text", "CORE", "v6",
}


def _rakudo_core_library() -> set[str]:
    """The modules of rakudo's own core library, as vendored verbatim in
    `modules/Rakudo-Core` (its META6 `provides`). rakudo resolves each with no
    installed distribution (`raku -e 'use RakuAST::Deparse::Highlight'`), so a
    dependency on one is compiler-provided, never an ecosystem distribution to
    resolve. Without this, Rakuast::RakuDoc::Render, Elucid8::Build and
    Air-Plugin-RakuDoc were `blocked_dep` on RakuAST::Deparse::Highlight."""
    meta = os.path.join(
        os.path.dirname(os.path.dirname(os.path.abspath(__file__))),
        "modules", "Rakudo-Core", "META6.json",
    )
    try:
        with open(meta, encoding="utf-8") as fh:
            return set(json.load(fh).get("provides") or {})
    except (OSError, ValueError):
        return set()


CORE_PROVIDED |= _rakudo_core_library()

_DEP_NAME = re.compile(r"^([A-Za-z_][A-Za-z0-9_-]*(?:::[A-Za-z0-9_-]+)*)")
# A dependency string is a name followed by zero or more `:key<value>`
# adverbs, mirroring zef's own `Zef::Identity` grammar
# (`^^ <name> [':' <key> <value>]* $$`, vendor/zef/lib/Zef/Identity.rakumod).
# Anything left over after the name -- most commonly a raw git/http(s) URL a
# distribution author pasted into `depends` instead of a module name, e.g.
# App::RakuCron's `"https://github.com/FCO/Configuration.git"` -- fails that
# grammar in real zef too (`Zef::Identity.new($url).name` is `Any`), and
# `Zef::Distribution.depends-specs` drops it silently (`.grep(*.name)`). This
# tail-validation matches that: an entry whose adverb tail does not fully
# parse is dropped rather than truncated to whatever `_DEP_NAME` matched
# before the first invalid character -- which used to turn that URL into a
# bogus "https" dependency that no distribution actually has.
_DEP_ADVERB_TAIL = re.compile(r"^(?::[A-Za-z_][A-Za-z0-9_-]*<[^<>]*>)*$")
_TEST_FILE = re.compile(r"\.(t|rakutest)$")
_SOURCE_FILE = re.compile(r"\.(rakumod|pm6|pm|raku|rakutest|t)$")

# Compiler-guts and NativeCall signals. Neither changes a verdict -- a
# distribution is measured either way -- but recording which axis a failure sits
# on keeps "needs an nqp:: op" from being triaged as an ordinary interpreter bug.
GUTS_SIGNAL = re.compile(
    r"QAST|Metamodel::Primitives|NQPHLL|:from<NQP>|EXPORTHOW|define_slang|"
    r"package_declarator:sym|use\s+experimental\s*:\s*macro|Slang::|\buse\s+nqp\b"
)
NATIVE_SIGNAL = re.compile(r"\buse\s+NativeCall\b|:from<C>|\bis\s+native\b")


def source_axis(root: str) -> str:
    """'guts' / 'native' / 'pure', from the distribution's own sources."""
    text = []
    for dirpath, _dirs, names in os.walk(root):
        for name in names:
            if not _SOURCE_FILE.search(name):
                continue
            try:
                with open(os.path.join(dirpath, name), encoding="utf8", errors="ignore") as fh:
                    text.append(fh.read())
            except OSError:
                pass
    joined = "".join(text)
    if GUTS_SIGNAL.search(joined):
        return "guts"
    if NATIVE_SIGNAL.search(joined):
        return "native"
    return "pure"


def version_key(v):
    """Order versions the way Raku's `Version` does, so "the newest release"
    is the one zef would pick.

    A leading `v` is not a part (`v0.1.1` is `0.1.1`), an alphabetic part
    sorts below a numeric one (`Version.new("readline.0.1.6") < v0.1.8`), and
    the whatever-version `*` sorts below every real one. Comparing the raw
    text instead made `v0.1.1`, `*` and `readline.0.1.6` outrank every
    numbered release, so the sweep measured a years-old tarball (often one
    predating META6.json) for IRC::TextColor, Readline, HTML::Template and
    SQL::NamedPlaceholder.
    """
    text = str(v).strip()
    if re.match(r"^v\d", text):
        text = text[1:]
    if text in ("", "*"):
        return [(-1, "")]
    key = []
    for part in re.split(r"[.\-+]", text):
        if part.isdigit():
            key.append((1, int(part)))
        elif part == "*":
            key.append((-1, ""))
        else:
            key.append((0, part))
    return key


def dep_names(meta: dict, *, include_test: bool = True) -> list[str]:
    """Every dependency name in a META6 entry, flattened.

    `depends` is allowed to be a plain list or the nested
    `{runtime: {requires: [...]}}` form, and entries carry adverbs
    (`Foo::Bar:ver<1.2>:auth<zef:x>`) or, occasionally, prose. Returns bare
    names; `:from<native>` / `:from<bin>` entries are dropped (they are C
    libraries and executables, not distributions).
    """
    out: list[str] = []

    def walk(node):
        if isinstance(node, list):
            out.extend(x for x in node if isinstance(x, str))
        elif isinstance(node, dict):
            for value in node.values():
                walk(value)

    walk(meta.get("depends") or [])
    if include_test:
        walk(meta.get("test-depends") or [])

    names = []
    for raw in out:
        if ":from<native>" in raw or ":from<bin>" in raw:
            continue
        stripped = raw.strip()
        m = _DEP_NAME.match(stripped)
        if not m:
            continue
        if not _DEP_ADVERB_TAIL.match(stripped[m.end():]):
            continue
        names.append(m.group(1))
    return names


def _entry_url(entry: dict) -> str | None:
    """Normalize the two index shapes to one fetch URL: fez carries a `path`
    relative to its CDN, REA a full `source-url`."""
    if entry.get("path"):
        return FEZ_CDN + entry["path"]
    return entry.get("source-url")


def _download(url: str, pauses=(10, 30, 90)) -> bytes:
    """What `url` holds. An index host that is overloaded for a moment (HTTP
    5xx or 429, or no answer) is asked again after each of `pauses` seconds: a
    single 503 cost the whole sweep of 2026-12-27.
    """
    for pause in (*pauses, None):
        try:
            with urllib.request.urlopen(url, timeout=180) as response:
                return response.read()
        except OSError as error:
            # HTTPError and URLError are OSErrors; only the former has a code.
            code = getattr(error, "code", None)
            passing = code is None or code >= 500 or code == 429
            if pause is None or not passing:
                raise
            print(f"{url}: {error}; asking again in {pause}s", file=sys.stderr)
            time.sleep(pause)
    raise AssertionError("the last attempt returns or raises")


def _fetch_json(url: str, cache_path: str, refresh: bool):
    if refresh or not os.path.exists(cache_path):
        os.makedirs(os.path.dirname(cache_path), exist_ok=True)
        data = _download(url)
        with open(cache_path, "wb") as fh:
            fh.write(data)
    with open(cache_path, "rb") as fh:
        raw = fh.read()
    return json.loads(raw), hashlib.sha256(raw).hexdigest()


def load_fez_index(path: str = FEZ_LOCAL) -> dict:
    """The local fez index zef/mzef maintain, latest version of each dist.

    This is what `dist-compat-sweep.py` has always read; it is kept as its own
    entry point so that tool's behaviour does not change.
    """
    if not os.path.exists(path):
        sys.exit(f"missing {path} — run an mzef/zef ecosystem op first")
    with open(path, encoding="utf-8") as fh:
        entries = json.load(fh)
    return _latest_by_name(entries)


def _latest_by_name(entries, into: dict | None = None) -> dict:
    best = {} if into is None else into
    for entry in entries:
        if not isinstance(entry, dict) or not entry.get("name"):
            continue
        if not _entry_url(entry):
            continue
        name = entry["name"]
        if name not in best or version_key(entry.get("version", "0")) > version_key(
            best[name].get("version", "0")
        ):
            best[name] = entry
    return best


def _provides_by_module(entries) -> dict[str, str]:
    """Map every provided module to the newest indexed distribution.

    Unlike the distribution pool, this must inspect every version. A module
    can disappear from a distribution's metadata after it is split out or
    renamed, while an older release remains a valid provider for dependents.
    Ties keep the first index entry, preserving the fez-before-REA preference
    used by the merged distribution pool.
    """
    providers = {}
    provider_versions = {}
    for entry in entries:
        if not isinstance(entry, dict) or not entry.get("name"):
            continue
        if not _entry_url(entry):
            continue
        name = entry["name"]
        version = version_key(entry.get("version", "0"))
        for module in (entry.get("provides") or {}):
            if module not in providers or version > provider_versions[module]:
                providers[module] = name
                provider_versions[module] = version
    return providers


class Index:
    """The merged fez + REA ecosystem index.

    `targets` are the fez distributions (what gets measured); `dists` is the
    merged pool used to satisfy dependencies, so a legacy REA-only dependency
    resolves without becoming a measurement target itself.
    """

    def __init__(self, targets: dict, dists: dict, provides: dict, snapshot: dict):
        self.targets = targets
        # The fez membership, fixed at load time: a REA-only sweep replaces
        # `targets` with the REA-only set, and a record's `source.index` must
        # still say which index the distribution came from.
        self.fez_names = frozenset(targets)
        self.rea_targets = {}
        self.dists = dists
        self.provides = provides
        self.snapshot = snapshot

    def resolve_name(self, name: str) -> str | None:
        """A dependency name to a distribution name: it may be the dist itself,
        or a module some other dist `provides`."""
        if name in self.dists:
            return name
        return self.provides.get(name)

    def closure(self, dist: str, *, extra_supplied: set[str] | None = None):
        """Transitive dependency closure of `dist`, excluding `dist`.

        Returns `(resolved, unresolved)`. `extra_supplied` names are treated as
        already available (used to ask, separately, what mutsu's bundled
        batteries would have supplied — never to widen the closure itself; see
        ADR-0085 D5).
        """
        supplied = extra_supplied or set()
        seen = {dist}
        resolved: set[str] = set()
        unresolved: set[str] = set()
        stack = [dist]
        while stack:
            current = stack.pop()
            entry = self.dists.get(current)
            if entry is None:
                continue
            for name in dep_names(entry):
                if name in CORE_PROVIDED or name in supplied:
                    continue
                target = self.resolve_name(name)
                if target is None:
                    unresolved.add(name)
                elif target not in seen:
                    seen.add(target)
                    resolved.add(target)
                    stack.append(target)
        return sorted(resolved), sorted(unresolved)

    def url(self, dist: str) -> str | None:
        entry = self.dists.get(dist)
        return _entry_url(entry) if entry else None


def load_index(cache_dir: str = CACHE_DIR, *, refresh: bool = False,
               with_rea: bool = True) -> Index:
    """Fetch (or reuse) both indexes and merge them, highest version winning."""
    fez, fez_digest = _fetch_json(FEZ_URL, os.path.join(cache_dir, "index", "fez.json"), refresh)
    targets = _latest_by_name(fez)
    dists = dict(targets)
    snapshot = {"fez": {"url": FEZ_URL, "sha256": fez_digest, "dists": len(targets)}}
    if with_rea:
        rea, rea_digest = _fetch_json(REA_URL, os.path.join(cache_dir, "index", "rea.json"), refresh)
        before = len(dists)
        _latest_by_name(rea, dists)
        snapshot["rea"] = {"url": REA_URL, "sha256": rea_digest,
                           "dists_added": len(dists) - before}
    all_entries = list(fez)
    if with_rea:
        all_entries.extend(rea)
    provides = _provides_by_module(all_entries)
    snapshot["modules"] = len(provides)
    index = Index(targets, dists, provides, snapshot)
    if with_rea:
        rea_targets = _latest_by_name(rea)
        index.rea_targets = {name: entry for name, entry in rea_targets.items()
                             if name not in targets}
        index.rea_members = set(rea_targets)
    else:
        index.rea_members = set()
    return index


# --- tarball cache -----------------------------------------------------------

def fetch_tarball(url: str, cache_dir: str) -> str:
    """Download `url` once into `cache_dir` and return the local path."""
    os.makedirs(cache_dir, exist_ok=True)
    name = urllib.parse.unquote(urllib.parse.urlparse(url).path).lstrip("/")
    safe = re.sub(r"[^A-Za-z0-9._-]", "_", name)[-160:]
    # A name alone can collide once two indexes are merged; the digest of the
    # full URL keeps two same-named tarballs from sharing a cache slot.
    cache_path = os.path.join(cache_dir, f"{hashlib.sha256(url.encode()).hexdigest()[:12]}-{safe}")
    if not os.path.exists(cache_path):
        # REA's `source-url` carries a non-ASCII dist name unescaped
        # (Acme::ಠ_ಠ), which http.client refuses to put on the request line;
        # percent-encode it, leaving the already-escaped parts alone.
        fetch_url = urllib.parse.quote(url, safe=":/?#[]@!$&'()*+,;=%~")
        with urllib.request.urlopen(fetch_url, timeout=120) as response:
            data = response.read()
        # A per-writer temporary name: the sweep fetches in a thread pool, and
        # two distributions sharing a dependency used to race on one fixed
        # `.part` name -- the loser's `os.replace` found the file already moved
        # and the whole distribution was recorded as a harness error
        # (L10N::EN, FileNotFoundError on its `.part`).
        fd, tmp = tempfile.mkstemp(dir=cache_dir, suffix=".part")
        try:
            with os.fdopen(fd, "wb") as fh:
                fh.write(data)
            os.replace(tmp, cache_path)
        except BaseException:
            if os.path.exists(tmp):
                os.unlink(tmp)
            raise
    return cache_path


def _data_filter_dropping_escaping_links(member, dest_path):
    """tarfile's `data` filter, except that a symlink or hard link pointing at
    an absolute path or outside the archive is skipped instead of aborting
    the whole extraction.

    Such a link is an author's stray local symlink (`CHANGES-old.md ->
    /home/<author>/...`); its target exists on no other machine, so the link is
    dangling for every installer and dropping it changes nothing either
    interpreter can see. Raising instead (`AbsoluteLinkError`) left Gnome::Gtk3,
    GOTO, App::Urls, Sway::PreviewKeys and Collection-Plugin-Development
    unmeasured. Every other `data`-filter refusal (absolute or escaping member
    paths, device files) still aborts.
    """
    try:
        return tarfile.data_filter(member, dest_path)
    except (tarfile.AbsoluteLinkError, tarfile.LinkOutsideDestinationError):
        return None


def extract_dist(tar_path: str, dest: str) -> str | None:
    """Extract into `dest` and return the distribution root (the directory
    holding META6.json), or None when there is no META6.json."""
    os.makedirs(dest, exist_ok=True)
    with tarfile.open(tar_path) as tf:
        tf.extractall(dest, filter=_data_filter_dropping_escaping_links)
    if os.path.exists(os.path.join(dest, "META6.json")):
        return dest
    subdirs = [os.path.join(dest, e) for e in os.listdir(dest)]
    subdirs = [d for d in subdirs if os.path.isdir(d)]
    if len(subdirs) == 1 and os.path.exists(os.path.join(subdirs[0], "META6.json")):
        return subdirs[0]
    for d in subdirs:
        if os.path.exists(os.path.join(d, "META6.json")):
            return d
    return None


def read_meta6(root: str) -> dict | None:
    path = os.path.join(root, "META6.json")
    try:
        with open(path, encoding="utf-8", errors="replace") as fh:
            return json.load(fh)
    except Exception:
        return None


def provides_overlay(root: str, overlay: str) -> str | None:
    """Expose META6 `provides` at ordinary module paths for a flat -I run.

    The overlay is private to one sweep run. It never changes the extracted
    distribution or the shared dependency cache, and both interpreters receive
    its path at the same position in their -I lists.
    """
    meta = read_meta6(root) or {}
    provides = meta.get("provides") or {}
    if not isinstance(provides, dict):
        raise ValueError("META6 provides must be an object")
    root_real = os.path.realpath(root)
    added = False
    for module, relative in sorted(provides.items()):
        if (not isinstance(module, str) or not module
                or any(not part or part in (".", "..") or "/" in part or "\\" in part
                       for part in module.split("::"))):
            raise ValueError(f"invalid META6 provides module: {module!r}")
        if not isinstance(relative, str) or os.path.isabs(relative):
            raise ValueError(f"invalid META6 provides path: {relative!r}")
        source = os.path.realpath(os.path.join(root, relative))
        if os.path.commonpath((root_real, source)) != root_real:
            raise ValueError(f"META6 provides path escapes distribution: {relative!r}")
        if not os.path.isfile(source):
            continue
        suffix = os.path.splitext(source)[1]
        if suffix not in (".rakumod", ".pm6", ".pm", ".raku"):
            continue
        # mutsu's -I loader searches .rakumod/.pm6/.pm; an installed repo can
        # also register a .raku source through META6.
        search_suffix = ".rakumod" if suffix == ".raku" else suffix
        standard = os.path.join("lib", *module.split("::")) + search_suffix
        if os.path.normpath(relative) == standard:
            continue
        destination = os.path.join(overlay, *module.split("::")) + search_suffix
        os.makedirs(os.path.dirname(destination), exist_ok=True)
        os.symlink(source, destination)
        added = True
    return overlay if added else None


def find_test_files(root: str, *, include_xt: bool = False) -> list[str]:
    """Test files under the distribution's test directories.

    `xt/` is author tooling (style, pod, META lint) that tests the distribution
    rather than the language, and is what `zef test` leaves alone; it is
    excluded unless asked for.
    """
    subdirs = ["t", "test"] + (["xt"] if include_xt else [])
    files = []
    for sub in subdirs:
        directory = os.path.join(root, sub)
        if not os.path.isdir(directory):
            continue
        for dirpath, _dirs, names in os.walk(directory):
            files.extend(os.path.join(dirpath, n) for n in names if _TEST_FILE.search(n))
    return sorted(files)


# --- sandbox -----------------------------------------------------------------

def have_bwrap() -> bool:
    return shutil.which("bwrap") is not None


# Environment variables a sandboxed distribution must not see. The sandbox has
# no network, but what a test prints lands in committed `ecosystem/` records,
# and on a CI runner `ACTIONS_RUNTIME_TOKEN` / `ACTIONS_ID_TOKEN_REQUEST_*`
# grant cache and artifact writes (docs/security.md, "Ecosystem sweep").
_SECRET_ENV = re.compile(
    r"TOKEN|SECRET|PASSW|PRIVATE|CREDENTIAL|API_?KEY|_KEY$|^ACTIONS_|^GH_|^NPM_|^NODE_AUTH",
    re.I)

# Credential files the read-only root bind would otherwise expose: directories
# get an empty tmpfs, files are replaced by /dev/null. Only paths that exist
# are masked (bwrap cannot mount over a missing path).
_SECRET_DIRS = ("~/.ssh", "~/.gnupg", "~/.config/gh", "~/.aws", "~/.docker")
_SECRET_FILES = ("~/.netrc", "~/.git-credentials", "~/.npmrc",
                 "~/.cargo/credentials", "~/.cargo/credentials.toml")
_REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def _sandbox_secret_masks(environ=None) -> list[str]:
    environ = os.environ if environ is None else environ
    args = []
    for name in sorted(environ):
        if _SECRET_ENV.search(name):
            args += ["--unsetenv", name]
    for d in _SECRET_DIRS:
        path = os.path.expanduser(d)
        if os.path.isdir(path):
            args += ["--tmpfs", path]
    for f in _SECRET_FILES + (os.path.join(_REPO_ROOT, ".env"),):
        path = os.path.expanduser(f)
        if os.path.isfile(path):
            args += ["--ro-bind", "/dev/null", path]
    return args


def sandbox_wrap(cmd, root, sbx_home, mem_kb=6_000_000, nproc=400, *,
                 writable=(), cache_dir=None):
    """Wrap `cmd` so untrusted distribution code runs with NO network, a
    read-only filesystem, an isolated throwaway HOME, its own PID namespace,
    and rlimits. `sbx_home` must already exist (a fresh tmpfs is mounted over
    it, so ordinary HOME writes are discarded). `cache_dir`, when given, is
    a private directory inside the same temporary workdir as the writable
    distribution copy. It persists only until that distribution's run ends
    and is mounted under the throwaway HOME after the tmpfs, so each test file
    can reuse precompilation without exposing the host's real cache.

    Loading a module, let alone running its test suite, executes arbitrary
    BEGIN/CHECK phasers and load-time code from an unaudited distribution.
    Downloading and extracting happen OUTSIDE the sandbox; only the interpreter
    run is confined, and it needs no network.

    `writable` re-binds specific paths read-write over the read-only root. The
    parity sweep passes the throwaway copy of the distribution under test: real
    suites write scratch files next to their fixtures, and a read-only cwd would
    turn that into a failure on both interpreters -- symmetric, so not a false
    regression, but it would silently shrink the measurable baseline. Only pass
    a path you are willing to see destroyed.

    `NO_NETWORK_TESTING=1` is set for both interpreters: it is the ecosystem's
    conventional guard for skipping network-touching tests (LWP::Simple,
    URI::FetchFile, and others check it directly). The sandbox already makes
    the network unreachable via `--unshare-all`, so this does not change
    behavior that depends on the network actually working -- it only lets a
    distribution's own guard recognize the no-network condition and skip
    cleanly instead of attempting a doomed connection and failing with a DNS
    error, which used to make mutsu diverge from Rakudo whenever mutsu bundles
    an optional module (e.g. IO::Socket::SSL) that Rakudo's flat dependency
    closure lacks (#8844).
    """
    if cache_dir is not None:
        cache_stat = os.stat(cache_dir, follow_symlinks=False)
        if (not stat.S_ISDIR(cache_stat.st_mode)
                or cache_stat.st_uid != os.getuid()
                or cache_stat.st_mode & 0o077
                or os.path.dirname(os.path.realpath(cache_dir))
                   != os.path.realpath(os.path.dirname(sbx_home))):
            raise ValueError("sandbox cache must be a private sibling of sbx_home")
    binds = []
    for path in writable:
        binds += ["--bind", path, path]
    cache_bind = (["--dir", os.path.join(sbx_home, ".cache"),
                   "--bind", cache_dir, os.path.join(sbx_home, ".cache")]
                  if cache_dir is not None else [])
    return [
        "bwrap",
        "--unshare-all",              # user+net+pid+ipc+uts+cgroup+mount (net = offline)
        "--ro-bind", "/", "/",        # whole rootfs, read-only
        *_sandbox_secret_masks(),     # minus tokens in the env and credential files
        *binds,
        "--dev", "/dev",
        "--proc", "/proc",
        "--tmpfs", "/run",
        "--tmpfs", sbx_home,          # writable throwaway HOME (tmpfs over an existing dir)
        *cache_bind,
        "--setenv", "HOME", sbx_home,
        # Keep interpreter precompilation caches out of the read-only host
        # filesystem; the parent process may spawn children that also need it.
        "--setenv", "XDG_CACHE_HOME", os.path.join(sbx_home, ".cache"),
        "--setenv", "NO_NETWORK_TESTING", "1",
        "--chdir", root,
        "--die-with-parent",
        "--new-session",
        "bash", "-c", f"ulimit -v {mem_kb} -u {nproc} 2>/dev/null; exec \"$@\"", "_",
    ] + cmd


# --- TAP ---------------------------------------------------------------------

PLAN_RE = re.compile(r"^1\.\.(\d+)\s*$", re.M)
OK_RE = re.compile(r"^ok\b", re.M)
NOTOK_RE = re.compile(r"^not ok\b")
SKIP_RE = re.compile(r"^ok\b.*#\s*skip", re.I)

_HARNESS_NOISE = re.compile(
    r"test failures|you planned|you failed|looks like you|^#|^1\.\.|dubious|"
    r"^ok\b|^not ok\b", re.I)

# `at <path>:<line>` and the caret line under it: where a parse failure happened.
# Both interpreters print them under the reason, and the reason alone cannot be
# triaged -- 99 distributions in the first corpus sweep recorded a parse failure
# with no indication of which line of which module it was.
_LOCATION = re.compile(r"^at (?P<path>\S+):(?P<line>\d+)\s*$")
_CARET = re.compile(r"^(------>|\s*\^\s*$)")

# A backtrace frame (`in block <unit> at t/01.t line 4`) says where the failure
# surfaced but not what it was, so it must never be the recorded cause -- which
# it becomes for any message whose reason line matches none of the keywords.
_BACKTRACE = re.compile(r"^in (block|sub|method|routine|any|code)\b.*\bline \d+")

# Lines both interpreters print and then CARRY ON past. They are not why a file
# died, but they are printed before the thing that killed it, so taking the first
# candidate line makes them the recorded cause: ten distributions in the first
# corpus sweep recorded `Use of Nil in string context` -- a warning rakudo prints
# too -- as their blocker, which hid ten real causes.
_WARNING = re.compile(
    r"^Use of (Nil|uninitialized value)|^Potential difficulties|^Useless use of|"
    r"^Saw \d+ occurrence|will never be called|^Duplicate free|^WARNING:", re.I)


def parse_tap(out: str):
    """(planned, ok, real_not_ok, todo_not_ok, skipped) from raw TAP output.

    A `not ok N - desc # TODO reason` line is an *expected* failure: TAP says
    the file still passes and `prove` agrees, so it is counted apart from a
    real failure rather than against it.
    """
    m = PLAN_RE.search(out)
    plan = int(m.group(1)) if m else None
    ok = len(OK_RE.findall(out))
    real_notok = todo = skip = 0
    for line in out.splitlines():
        if NOTOK_RE.match(line):
            if "todo" in line.lower():
                todo += 1
            else:
                real_notok += 1
        elif SKIP_RE.match(line):
            skip += 1
    return plan, ok, real_notok, todo, skip


def tap_verdict(out: str, rc):
    """'pass' / 'fail' / 'die'.

    'die' = crashed before or mid-TAP (no plan, ran fewer than planned, or a
    non-zero exit with no failing assertion to blame). 'fail' = a real `not ok`.
    """
    plan, ok, notok, todo, _skip = parse_tap(out)
    if plan is None:
        return "die"
    if notok > 0:
        return "fail"
    if ok + notok + todo < plan:
        return "die"
    if rc not in (0, None):
        return "die"
    return "pass"


def _short_location(path: str, line: str) -> str:
    """`at /tmp/sweep-x9/lib/A/B.rakumod:50` -> `lib/A/B.rakumod:50`.

    The absolute part is a temp directory that differs between two runs of the
    same measurement, so keeping it would make an unchanged record churn in git;
    the tail is what identifies the construct.
    """
    return "/".join(path.split("/")[-3:]) + ":" + line


def first_error_line(out: str) -> str:
    """The first meaningful error line, skipping the generic TAP-harness noise
    ('Runtime error: Test failures', '# You planned N ...') that reports only
    that the run died, not why.

    A `===SORRY!=== Error while compiling <path>` header is noise of the same
    kind: it says a parse failed and then spends its width on a temp-directory
    path. The reason is the line after it, which is what a reader needs to tell
    one parse failure from another -- without this, every parse blocker in the
    ledger reads as the same undifferentiated `===SORRY!===`.

    Two things the reason line alone could not do, both measured on the first
    corpus sweep:

    * **A warning is not a cause.** `Use of Nil in string context` and friends
      are printed by rakudo too and execution continues past them, so a line
      matching `_WARNING` is only used when the run produced nothing else.
    * **A parse failure needs its location.** `at <path>:<line>` is appended as
      `... [at lib/A.rakumod:50]`, which is the difference between a triageable
      record and "the parser was unhappy somewhere in this distribution".
      Consumers that cluster by root cause strip the suffix.
    """
    candidates: list[str] = []
    location_after: dict[int, str] = {}
    for line in out.splitlines():
        s = line.strip()
        if not s or _HARNESS_NOISE.search(s) or s.startswith("===SORRY!==="):
            continue
        m = _LOCATION.match(s)
        if m:
            # Belongs to the candidate above it, not a candidate of its own.
            if candidates:
                location_after.setdefault(len(candidates) - 1,
                                          _short_location(m["path"], m["line"]))
            continue
        if _CARET.match(s) or _BACKTRACE.match(s):
            continue
        candidates.append(s)

    def pick(indices):
        for i in indices:
            s = candidates[i]
            low = s.lower()
            if ("sorry" in low or "panicked" in low or "unhandled" in low
                    or s.startswith("X::") or ("::" in s and "exception" in low)
                    or "no such" in low or "unknown method" in low
                    or "unknown function" in low or "cannot" in low
                    or low.startswith("runtime error")):
                return i
        return indices[0] if indices else None

    real = [i for i, s in enumerate(candidates) if not _WARNING.match(s)]
    i = pick(real)
    if i is None:                       # nothing but warnings: report one anyway
        i = pick(list(range(len(candidates))))
    if i is None:
        return ""
    s = candidates[i][:200]
    where = location_after.get(i)
    return f"{s} [at {where}]" if where else s


def first_failing_assertion(out: str) -> str:
    """The description of the first real (non-TODO) `not ok` line."""
    for line in out.splitlines():
        if NOTOK_RE.match(line) and "todo" not in line.lower():
            m = re.match(r"not ok\s+\d+\s*-?\s*(.*)", line.strip())
            desc = (m.group(1).strip() if m else line.strip())
            return desc[:200] if desc else line.strip()[:200]
    return first_error_line(out)


# --- misc --------------------------------------------------------------------

def rmtree(path: str) -> None:
    subprocess.run(["rm", "-rf", path], check=False)


def require_ledger(dists_dir: str) -> None:
    """Stop with a pointer when the ledger's records are not in this checkout.

    The records live on the `ecosystem-data` branch, not on `main` (ADR-0085,
    2026-10-03 amendment), so a fresh clone has an `ecosystem/` with no
    `dists/`. Reading that as "an empty ledger" would select every distribution
    as stale, roll up a summary of nothing, or draw from an empty pool.
    """
    if not os.path.isdir(dists_dir):
        raise SystemExit(
            f"{dists_dir}: no ledger records here. They live on the "
            "`ecosystem-data` branch; run `scripts/ecosystem-ledger.sh pull` first.")


# --- record filenames --------------------------------------------------------

# Characters `actions/upload-artifact` refuses in a path, because NTFS cannot
# hold them, plus the path separators and `%` (which the escape below uses, so
# escaping it keeps that part of the mapping injective).
#
# This list is load-bearing, not defensive tidiness: ONE rejected path fails the
# WHOLE artifact upload. `App:Racl` and `Slang:Date` -- two fez distributions
# whose names carry a single colon, which the `::` -> `--` rule does not touch --
# cost shards A and S every record they had measured, twenty minutes each, on the
# first corpus sweep.
_UNSAFE_IN_FILENAME = re.compile(r'[:"<>|*?%/\\\r\n]')

# How many hex digits of the name's digest go in the filename. It only has to
# separate names that would otherwise share a stem, and the corpus has exactly
# two such pairs, so 8 is far more than enough.
_DIGEST_LEN = 8


def record_filename(dist: str) -> str:
    """The `ecosystem/dists/<S>/` filename for a distribution.

    `String::Utils` becomes `String--Utils~<digest>.json`. Three properties, each
    of which the corpus actually needs:

    * **Readable.** `::` becomes `--`, so the stem is the distribution name.
    * **Legal everywhere.** Anything a filesystem or a GitHub artifact upload
      would reject becomes `%XX`, so `App:Racl` is `App%3ARacl~...json`. One
      rejected path fails an entire artifact upload.
    * **Injective, including case-insensitively.** This is why the digest is
      there, and it is not paranoia -- `::` -> `--` is NOT injective over the
      real index, and a case-insensitive filesystem collapses more still:

        | these distinct distributions | shared this filename |
        |---|---|
        | `Qwiratry::Location::HTTP`, `Qwiratry--Location--HTTP` | exactly |
        | `WWW::CloudHosting::Hetzner`, `WWW--CloudHosting--Hetzner` | exactly |
        | `CSV-AutoClass`, `CSV-Autoclass` | on a case-insensitive filesystem |
        | `Config::INI`, `Config::Ini` | on a case-insensitive filesystem |

      The first two silently overwrote each other *in the ledger*; the last two
      were dropped by the artifact upload, which is case-insensitive, and would
      break a macOS or Windows checkout. A digest over the exact name separates
      all four pairs and cannot rot as the index grows -- unlike a
      disambiguate-only-when-needed rule, which would rename an existing record
      the day a colliding distribution is published.
    """
    stem = _UNSAFE_IN_FILENAME.sub(lambda m: "%%%02X" % ord(m.group()),
                                   dist.replace("::", "--"))
    digest = hashlib.sha256(dist.encode("utf-8")).hexdigest()[:_DIGEST_LEN]
    return f"{stem}~{digest}.json"


def load_exclude(path: str) -> dict[str, tuple[str | None, str]]:
    """Distributions the ecosystem tools must never pick automatically.

    One entry per line: `<Dist::Name>  <freeform reason...>`, or
    `<Dist::Name>@<version>  <freeform reason...>` to exclude only that
    release: the entry stops applying once the index (or a record) shows any
    other version, so a new release is measured and queued again without
    anyone having to remember to delete the line. A line whose first
    non-blank character is `#`, and every blank line, is ignored -- so the
    file can carry a header comment and per-entry context the way
    `flaky-tests.txt` does. Missing file means no exclusions, so a fresh
    checkout needs nothing special.

    Returns `{dist: (version or None, reason)}`; test membership with
    [`is_excluded`], never with `in`, so a version-pinned entry is honoured.

    An entry belongs here only when the distribution was investigated and
    found permanently unfixable without a decision the project has already
    made and does not intend to revisit (a decision `AGENTS.md` reserves for
    the user, or a superseding ADR) -- never because it "looks hard", and
    never for `no_baseline` (rakudo failing it too already excludes it from
    the KPI on its own).

    Shared by `ecosystem-sweep.py` (a bulk `--all` / `--prefix` / `--status` /
    `--stale` selection skips these; an explicit `--only <name>` still
    measures them) and `ecosystem-tickets.py --queue` (the work order never
    offers one).
    """
    if not os.path.isfile(path):
        return {}
    out: dict[str, tuple[str | None, str]] = {}
    with open(path, encoding="utf-8") as fh:
        for lineno, raw in enumerate(fh, 1):
            line = raw.strip()
            if not line or line.startswith("#"):
                continue
            key, _, reason = line.partition(" ")
            name, at, version = key.strip().partition("@")
            if at and not version:
                raise SystemExit(f"{path}:{lineno}: {key} names no version after '@'")
            if name in out:
                raise SystemExit(f"{path}:{lineno}: {name} is listed twice")
            out[name] = (version or None, reason.strip())
    return out


class FileOverride:
    """How the sweep runs one listed test file: see [`load_file_overrides`]."""

    __slots__ = ("timeout", "alone", "reason")

    def __init__(self, timeout: int | None, alone: bool, reason: str):
        self.timeout = timeout
        self.alone = alone
        self.reason = reason

    def budget(self, default: int) -> int:
        """The per-file timeout for this file: the override when it is longer
        than `default`, which an override never shortens."""
        return max(default, self.timeout or 0)

    def as_record(self) -> dict:
        """The override as the record states it, so the ledger shows which
        measurements ran under one."""
        out: dict = {}
        if self.timeout:
            out["timeout"] = self.timeout
        if self.alone:
            out["alone"] = True
        return out


def load_file_overrides(path: str) -> dict[tuple[str, str], FileOverride]:
    """Per-file run conditions for known-slow test files
    (`ecosystem/file-overrides.txt`).

    One entry per line:

        <Dist::Name> <test/path> <option>[ <option>...] -- <reason, with an issue link>

    where an option is `timeout=<seconds>` (a longer per-file budget, both
    sides; the default is never shortened) or `alone` (the file runs while no
    other sweep job runs an interpreter, for a suite whose own timing assertion
    fails on a loaded runner). Only the listed file is affected. A line whose
    first non-blank character is `#`, and every blank line, is ignored; a
    missing file means no overrides.

    Returns `{(dist, path): FileOverride}`. An entry is a workaround with an
    end: once the issue it cites is tuned, its line is deleted.
    """
    if not os.path.isfile(path):
        return {}
    out: dict[tuple[str, str], FileOverride] = {}
    with open(path, encoding="utf-8") as fh:
        for lineno, raw in enumerate(fh, 1):
            line = raw.strip()
            if not line or line.startswith("#"):
                continue
            head, sep, reason = line.partition(" -- ")
            fields = head.split()
            if not sep or not reason.strip():
                raise SystemExit(f"{path}:{lineno}: an override needs ` -- <reason>`")
            if len(fields) < 3:
                raise SystemExit(f"{path}:{lineno}: expected <dist> <path> <option>...")
            dist, test_path, options = fields[0], fields[1], fields[2:]
            timeout, alone = None, False
            for option in options:
                if option == "alone":
                    alone = True
                elif option.startswith("timeout="):
                    value = option.partition("=")[2]
                    if not value.isdigit() or int(value) <= 0:
                        raise SystemExit(f"{path}:{lineno}: bad timeout {option!r}")
                    timeout = int(value)
                else:
                    raise SystemExit(f"{path}:{lineno}: unknown option {option!r}")
            if (dist, test_path) in out:
                raise SystemExit(f"{path}:{lineno}: {dist} {test_path} is listed twice")
            out[(dist, test_path)] = FileOverride(timeout, alone, reason.strip())
    return out


class RunGate:
    """Lets interpreter runs overlap, except a run that must be alone.

    Every interpreter run of the sweep takes the gate `shared()`, so `--jobs N`
    workers run side by side as before. A file listed `alone` in
    `file-overrides.txt` takes it `alone()`: it waits for the running ones to
    finish, holds back new ones while it waits (so a busy pool cannot starve
    it), and runs with the runner to itself. Never nest the two.
    """

    def __init__(self):
        import threading
        self._cond = threading.Condition()
        self._running = 0
        self._alone = False
        self._waiting = 0

    def shared(self):
        return _GateHold(self, alone=False)

    def alone(self):
        return _GateHold(self, alone=True)

    def _enter(self, alone: bool):
        with self._cond:
            if alone:
                self._waiting += 1
                while self._alone or self._running:
                    self._cond.wait()
                self._waiting -= 1
                self._alone = True
            else:
                while self._alone or self._waiting:
                    self._cond.wait()
                self._running += 1

    def _exit(self, alone: bool):
        with self._cond:
            if alone:
                self._alone = False
            else:
                self._running -= 1
            self._cond.notify_all()


class _GateHold:
    def __init__(self, gate: RunGate, alone: bool):
        self._gate, self._alone = gate, alone

    def __enter__(self):
        self._gate._enter(self._alone)
        return self

    def __exit__(self, *exc):
        self._gate._exit(self._alone)
        return False


def is_excluded(exclude: dict[str, tuple[str | None, str]], dist: str,
                version: str | None) -> bool:
    """Whether `dist` at `version` is excluded by a [`load_exclude`] table.

    A bare-name entry excludes every version; a `name@version` entry only that
    exact version string (an unknown version is not that version).
    """
    entry = exclude.get(dist)
    if entry is None:
        return False
    pinned, _reason = entry
    return pinned is None or pinned == version


# The keys of a `shape` in `ecosystem/accepted-divergences.toml`: the fields of
# a record's per-side `mutsu` result that pin down *how* the file fails.
_SHAPE_KEYS = ("verdict", "ok", "nok", "plan", "first_failure")


def load_accepted(path: str) -> dict[tuple[str, str], dict]:
    """Per-file divergences the project accepted, keyed by `(dist, file)`.

    A `[[divergence]]` entry names a distribution, one of its test files and
    the exact `shape` of mutsu's failure on it (a subset of `_SHAPE_KEYS`,
    with `verdict` and `first_failure` mandatory), plus the `issue` recording
    the decision and a `reason`. `ecosystem-sweep.py`'s `grade_file` turns a
    matching `partial` / `regression` file into `accepted`, which the KPI and every "what to fix
    next" tool skip -- see ADR-0130. A missing file means no entries.

    The shape is what keeps an entry honest: a file that starts failing in any
    other way (another assertion, a die) is graded normally again, so the
    entry can never hide a new bug behind an old decision.
    """
    if not os.path.isfile(path):
        return {}
    import tomllib
    with open(path, "rb") as fh:
        data = tomllib.load(fh)
    out: dict[tuple[str, str], dict] = {}
    for i, entry in enumerate(data.get("divergence", []), 1):
        where = f"{path}: divergence #{i}"
        missing = [k for k in ("dist", "file", "shape", "issue", "reason")
                   if k not in entry]
        if missing:
            raise SystemExit(f"{where}: missing {', '.join(missing)}")
        shape = entry["shape"]
        unknown = sorted(set(shape) - set(_SHAPE_KEYS))
        if unknown:
            raise SystemExit(f"{where}: unknown shape key(s) {', '.join(unknown)}")
        if "verdict" not in shape or "first_failure" not in shape:
            raise SystemExit(f"{where}: shape needs at least verdict and first_failure")
        alternatives = shape["first_failure"]
        if isinstance(alternatives, list):
            if not alternatives or not all(isinstance(a, str) for a in alternatives):
                raise SystemExit(f"{where}: first_failure must be a string or a "
                                 "non-empty list of strings")
            for alt in alternatives:
                if alt.startswith("re:"):
                    try:
                        re.compile(alt[3:])
                    except re.error as err:
                        raise SystemExit(f"{where}: bad first_failure pattern {alt!r}: {err}")
        key = (entry["dist"], entry["file"])
        if key in out:
            raise SystemExit(f"{where}: {key[0]} {key[1]} is listed twice")
        out[key] = entry
    return out


def accepted_entry(accepted: dict, dist: str, path: str, mutsu: dict | None):
    """The accepted-divergence entry `mutsu`'s result on `dist`/`path` matches
    exactly, or None."""
    entry = accepted.get((dist, path))
    if entry is None or mutsu is None:
        return None
    if all(_shape_value_matches(k, v, mutsu.get(k)) for k, v in entry["shape"].items()):
        return entry
    return None


def _shape_value_matches(key: str, want, got) -> bool:
    """One shape field against the record's value. Every field is compared
    exactly, except that `first_failure` may list alternatives: a failure that
    crashes non-deterministically (heap corruption in a native library) prints
    a different first line on each run. Each alternative is an exact string,
    or `re:<pattern>` matched against the whole line (ADR-0130 amendment
    2026-11-17). An empty `first_failure` matches a record that has none: a
    run that only stops short of its plan prints no error line, and
    `side_result` then leaves the key out."""
    if key == "first_failure" and want == "":
        return got is None or got == ""
    if key != "first_failure" or not isinstance(want, list):
        return got == want
    if not isinstance(got, str):
        return False
    return any(re.fullmatch(alt[3:], got) is not None if alt.startswith("re:")
               else got == alt for alt in want)


def load_records(dists_dir: str) -> list[dict]:
    """Every record in the ledger, keyed by nothing but its own `dist` field.

    Two files claiming the same distribution is a hard error rather than a
    silently double-counted denominator. That is not hypothetical: it is exactly
    what a change to `record_filename()` produces if the rename of the existing
    records is forgotten, and a rollup would then report a corpus larger than the
    corpus with one distribution's numbers counted twice.

    Shared by `--rollup` and by `ecosystem-tickets.py`, so a reader of the ledger
    cannot get a different corpus than the rollup that published the KPI.
    """
    out = []
    where = {}
    for dirpath, _dirs, names in os.walk(dists_dir):
        for n in sorted(names):
            if not n.endswith(".json"):
                continue
            path = os.path.join(dirpath, n)
            with open(path, encoding="utf-8") as fh:
                record = json.load(fh)
            dist = record.get("dist")
            if dist in where:
                raise SystemExit(
                    f"two records claim the distribution {dist!r}:\n"
                    f"  {where[dist]}\n  {path}\n"
                    "One of them is stale -- most likely the filename rule "
                    "changed and an old-named record was left behind. Delete it.")
            where[dist] = path
            out.append(record)
    return out


def _pct(num: int, den: int) -> float:
    return round(100.0 * num / den, 1) if den else 0.0


def kpi(records: list[dict], exclude: dict[str, tuple[str | None, str]]) -> dict:
    """The published parity numbers, computed once for every publisher.

    `ecosystem-sweep.py --rollup` (summary.md/.json, history.tsv and the chart)
    and `gen-ecosystem-manifest.py` (the site's ecosystem page) both call this,
    so the page and the ledger cannot disagree about what the KPI means. They
    did: the page left `exclude.txt` distributions out and the rollup counted
    them, so the same ledger published 99.2% (1324/1335) on the site and 98.7%
    (1327/1344) in summary.md.

    A distribution listed in `ecosystem/exclude.txt` is out of every KPI, like
    a `no_baseline` one: the project decided it will never be supported, and
    bulk sweeps skip it, so its record is a frozen old measurement that would
    otherwise keep steering a figure about the current interpreter. Its record
    still exists and its status is still counted in the status table.
    """
    counted = [r for r in records
               if not is_excluded(exclude, r.get("dist"), r.get("version"))]

    def total(r, key):
        return (r.get("totals") or {}).get(key, 0)

    graded = [r for r in counted if total(r, "baseline_files") > 0]
    green = [r for r in graded if r.get("status") == "green"]
    baseline = sum(total(r, "baseline_files") for r in counted)
    parity = sum(total(r, "parity_files") for r in counted)
    b_assert = sum(total(r, "baseline_assertions") for r in counted)
    m_assert = sum(total(r, "mutsu_assertions") for r in counted)
    return {
        "dist_parity": _pct(len(green), len(graded)),
        "file_parity": _pct(parity, baseline),
        "assertion_parity": _pct(m_assert, b_assert),
        "graded_distributions": len(graded),
        "green_distributions": len(green),
        "baseline_files": baseline, "parity_files": parity,
        "baseline_assertions": b_assert, "mutsu_assertions": m_assert,
        "excluded_dists": sorted(r.get("dist") for r in records
                                 if is_excluded(exclude, r.get("dist"), r.get("version"))),
    }


# --- regressions against the previous ledger ---------------------------------

# Worst last: a record whose rank went up got worse. `no_baseline` is outside the
# ranking: rakudo did not pass it, so it is no pass or fail of mutsu's.
STATUS_RANK = {"green": 0, "partial": 1, "red": 2, "blocked_load": 3, "blocked_dep": 3}
PASSING_FILE = ("parity", "accepted")


def regressions(previous: dict[str, dict], current: dict[str, dict]):
    """The distributions that got worse between two ledger snapshots.

    Both are `{dist: record}`. A distribution that was green and is not green
    in a new release counts as a regression of that release (version
    `"old → new"`, no file list: the files may differ); otherwise only a
    distribution measured at the same `version` on both sides counts, and
    only changes mutsu is charged for: a status that moved up the ranking
    (`green` -> `partial`/`red`/`blocked_load`, `partial` -> `red`, ...), or a
    baseline file that was `parity`/`accepted` and no longer is, unless the
    file is now `no_baseline` (rakudo failed it in the later sweep, which is
    not a mutsu change). Returns `[(dist, version, was, now, [files])]` sorted
    by name.
    """
    out = []
    for dist, new in sorted(current.items()):
        old = previous.get(dist)
        if not old:
            continue
        was, now = old.get("status"), new.get("status")
        if old.get("version") != new.get("version"):
            if was == "green" and now in STATUS_RANK and STATUS_RANK[now] > 0:
                out.append((dist, f"{old.get('version')} → {new.get('version')}", was, now, []))
            continue
        worse_status = (was in STATUS_RANK and now in STATUS_RANK
                        and STATUS_RANK[now] > STATUS_RANK[was])
        old_ok = {f["path"] for f in old.get("files") or [] if f.get("cmp") in PASSING_FILE}
        lost = sorted(f["path"] for f in new.get("files") or []
                      if f["path"] in old_ok and f.get("cmp") not in PASSING_FILE
                      and f.get("cmp") != "no_baseline")
        if worse_status or lost:
            out.append((dist, new.get("version"), was, now, lost))
    return out


def ledger_stamp(repo: str) -> str | None:
    """The `ecosystem-data` commit the ledger on disk was materialized from
    (`ecosystem/.ledger-ref`, written by `ecosystem-ledger.sh pull`/`worktree`),
    or None when there is no stamp."""
    try:
        with open(os.path.join(repo, "ecosystem", ".ledger-ref"), encoding="utf-8") as fh:
            return fh.read().strip() or None
    except OSError:
        return None


def ledger_records_at(repo: str, ref: str) -> dict[str, dict] | None:
    """`{dist: record}` of the ledger as committed at `ref`, or None when git
    does not have that commit (a shallow clone, a bad ref) or it holds no
    records. Read straight from git objects, so the working tree is untouched.
    """
    git = ["git", "-C", repo]
    listing = subprocess.run(
        git + ["ls-tree", "-r", "--name-only", ref, "--", "ecosystem/dists"],
        capture_output=True, text=True)
    if listing.returncode != 0:
        return None
    paths = [p for p in listing.stdout.splitlines() if p.endswith(".json")]
    if not paths:
        return None
    blobs = subprocess.run(git + ["cat-file", "--batch"], capture_output=True,
                           input="".join(f"{ref}:{p}\n" for p in paths).encode())
    if blobs.returncode != 0:
        return None
    data, out, pos = blobs.stdout, {}, 0
    while pos < len(data):
        eol = data.index(b"\n", pos)
        header = data[pos:eol].split()
        if len(header) != 3 or header[1] != b"blob":
            return None
        size = int(header[2])
        record = json.loads(data[eol + 1:eol + 1 + size])
        out[record["dist"]] = record
        pos = eol + 1 + size + 1
    return out


# --- self-test ---------------------------------------------------------------

def _self_test() -> int:
    """`python3 scripts/ecosystem_common.py --self-test`

    The failure-line extractor decides what every blocked distribution in the
    ledger *says*, so a regression there does not break a sweep -- it quietly
    makes thirty distinct blockers read as one, which is how the first sweep's
    parse failures were nearly triaged as a single cause.
    """
    cases = [
        # A ===SORRY!=== header spends its width on a temp path; the reason is
        # the line after it, and the location under it is what makes the reason
        # triageable. The caret line is dropped: it carries source text, which
        # would fragment a root-cause cluster by the offending line.
        ("===SORRY!=== Error while compiling /tmp/x/lib/A.rakumod\n"
         "expected statement: expected ')'\n"
         "at /tmp/sweep-x9/dist/lib/A.rakumod:50\n"
         "------>    my $x = (1,2;\n"
         "                   ^",
         "expected statement: expected ')' [at dist/lib/A.rakumod:50]"),
        # Generic TAP-harness death lines report that a run died, not why.
        ("1..3\nok 1 - a\nRuntime error: Test failures\n"
         "No such method 'frobnicate' for invocant of type 'Str'",
         "No such method 'frobnicate' for invocant of type 'Str'"),
        ("Unknown role: CustomUnmarshaller", "Unknown role: CustomUnmarshaller"),
        # A warning both interpreters print, followed by the real cause: the
        # warning must not be recorded as the blocker.
        ("Use of Nil in string context\n"
         "  in block <unit> at t/01.t line 4\n"
         "Runtime error: X::Syntax::Malformed: Malformed my",
         "Runtime error: X::Syntax::Malformed: Malformed my"),
        # ... but if a warning is all there is, it is better than nothing.
        ("Use of Nil in string context", "Use of Nil in string context"),
    ]
    failures = 0
    for out, want in cases:
        got = first_error_line(out)
        if got != want:
            print(f"first_error_line: want {want!r}, got {got!r}", file=sys.stderr)
            failures += 1

    # A hyphenated dist name (real ones exist, e.g. lizmat's "has-word") must
    # survive the adverb strip whole -- truncating at the hyphen turned
    # "has-word:ver<0.0.7+>:auth<zef:lizmat>" into the unresolvable "has" and
    # wrongly blocked every distribution depending on it (IRC::Log and friends).
    dep_meta = {"depends": {"runtime": {"requires": [
        "has-word:ver<0.0.7+>:auth<zef:lizmat>",
        "Array::Sorted::Util:ver<0.0.11+>:auth<zef:lizmat>",
    ]}}}
    got_deps = dep_names(dep_meta)
    want_deps = ["has-word", "Array::Sorted::Util"]
    if got_deps != want_deps:
        print(f"dep_names: want {want_deps!r}, got {got_deps!r}", file=sys.stderr)
        failures += 1

    # A raw git/http(s) URL in `depends` (App::RakuCron's own META6.json has
    # exactly this: `"https://github.com/FCO/Configuration.git"`) must be
    # dropped whole, not truncated to its scheme -- `_DEP_NAME` alone used to
    # match the leading "https" and report it as an unresolved dependency
    # named "https", which no distribution in the ecosystem actually has.
    # Real zef's `Zef::Identity` grammar fails to parse this string too
    # (`.name` comes back `Any`), and `depends-specs` drops it via
    # `.grep(*.name)` -- it never becomes a dependency zef tries to resolve.
    dep_meta = {"depends": [
        "https://github.com/FCO/Configuration.git",
        "Lumberjack",
    ]}
    got_deps = dep_names(dep_meta)
    want_deps = ["Lumberjack"]
    if got_deps != want_deps:
        print(f"dep_names (url): want {want_deps!r}, got {got_deps!r}", file=sys.stderr)
        failures += 1

    # A distribution can stop providing a module in a newer release, while an
    # older release remains the provider zef can select. The concrete example
    # is Digest::SHA: Digest 0.28 provides Digest::SHA1/2/3, but Digest 0.17.1
    # still provides Digest::SHA. The dependency pool keeps Digest's latest
    # entry, but the module map must inspect both versions or this becomes a
    # false blocked_dep result.
    index_entries = [
        {"name": "Digest", "version": "0.28.0", "path": "new.tar.gz",
         "provides": {"Digest::SHA1": "lib/SHA1.rakumod"}},
        {"name": "Digest", "version": "0.17.1", "path": "old.tar.gz",
         "provides": {"Digest::SHA": "lib/SHA.rakumod"}},
        {"name": "Consumer", "version": "1.0", "path": "consumer.tar.gz",
         "depends": ["Digest::SHA"]},
    ]
    index = Index(_latest_by_name(index_entries), _latest_by_name(index_entries),
                  _provides_by_module(index_entries), {})
    if index.provides.get("Digest::SHA") != "Digest":
        print("_provides_by_module: lost the older Digest::SHA provider", file=sys.stderr)
        failures += 1
    if index.closure("Consumer") != (["Digest"], []):
        print(f"Index.closure: got {index.closure('Consumer')}", file=sys.stderr)
        failures += 1

    # A `# TODO` failure is an expected one: TAP says the file still passes.
    tap = "1..3\nok 1 - a\nnot ok 2 - b # TODO flaky\nok 3 - c\n"
    if parse_tap(tap) != (3, 2, 0, 1, 0):
        print(f"parse_tap: got {parse_tap(tap)}", file=sys.stderr)
        failures += 1
    for out, rc, want in [
        (tap, 0, "pass"),
        ("1..2\nok 1\nnot ok 2 - boom\n", 1, "fail"),
        ("1..3\nok 1\n", 0, "die"),          # ran fewer than planned
        ("no plan at all\n", 0, "die"),
    ]:
        got = tap_verdict(out, rc)
        if got != want:
            print(f"tap_verdict: want {want}, got {got} for {out!r}", file=sys.stderr)
            failures += 1

    # The stem must stay readable, and every character an artifact upload
    # rejects must be gone. The digest is checked for its own property below.
    for dist, want_stem in [
        ("String::Utils", "String--Utils"),
        ("BTree", "BTree"),
        # The two real fez names whose single colon cost shards A and S their
        # measurements on the first corpus sweep.
        ("App:Racl", "App%3ARacl"),
        ("Slang:Date", "Slang%3ADate"),
        # Every other rejected character, and the escape's own.
        ('A"B', "A%22B"), ("A<B>C", "A%3CB%3EC"), ("A|B", "A%7CB"),
        ("A*B", "A%2AB"), ("A?B", "A%3FB"), ("A%B", "A%25B"),
        ("A/B", "A%2FB"), ("A\\B", "A%5CB"),
    ]:
        got = record_filename(dist)
        if not re.fullmatch(re.escape(want_stem) + r"~[0-9a-f]{8}\.json", got):
            print(f"record_filename({dist!r}): want {want_stem}~<8 hex>.json, "
                  f"got {got!r}", file=sys.stderr)
            failures += 1
        if re.search(r'[:"<>|*?\r\n]', got):
            print(f"record_filename({dist!r}) still artifact-hostile: {got!r}", file=sys.stderr)
            failures += 1

    # Injectivity is the property the ledger depends on, and these four pairs are
    # real: the first two collide under `::` -> `--` alone, the last two collide
    # on any case-insensitive filesystem (which is what an artifact upload is).
    for a, b in [
        ("Qwiratry::Location::HTTP", "Qwiratry--Location--HTTP"),
        ("WWW::CloudHosting::Hetzner", "WWW--CloudHosting--Hetzner"),
        ("CSV-AutoClass", "CSV-Autoclass"),
        ("Config::INI", "Config::Ini"),
    ]:
        fa, fb = record_filename(a), record_filename(b)
        if fa == fb:
            print(f"record_filename collides: {a!r} and {b!r} both -> {fa!r}",
                  file=sys.stderr)
            failures += 1
        if fa.lower() == fb.lower():
            print(f"record_filename collides case-insensitively: {a!r} and {b!r} "
                  f"-> {fa!r} / {fb!r}", file=sys.stderr)
            failures += 1
    # And it is stable: the same name always gets the same filename.
    if record_filename("String::Utils") != record_filename("String::Utils"):
        print("record_filename is not deterministic", file=sys.stderr)
        failures += 1

    # load_exclude: header/blank/comment lines are ignored, a bare name with no
    # reason is fine, and a duplicate name is a hard error rather than a
    # silently-shadowed entry (the same reasoning as load_records's duplicate
    # dist check).
    with tempfile.TemporaryDirectory() as tmp:
        excl = os.path.join(tmp, "exclude.txt")
        with open(excl, "w", encoding="utf-8") as fh:
            fh.write("# header comment\n\n"
                     "Rakudo::Version  #8945  gates on .name; ADR-0104\n"
                     "BareName\n"
                     "Pinned::Dist@1.2.3 #1 its suite depends on the pool state\n"
                     "  # indented comment\n")
        got = load_exclude(excl)
        want = {"Rakudo::Version": (None, "#8945  gates on .name; ADR-0104"),
                "BareName": (None, ""),
                "Pinned::Dist": ("1.2.3", "#1 its suite depends on the pool state")}
        if got != want:
            print(f"load_exclude: want {want!r}, got {got!r}", file=sys.stderr)
            failures += 1

        with open(excl, "w", encoding="utf-8") as fh:
            fh.write("Dup one\nDup two\n")
        try:
            load_exclude(excl)
            print("load_exclude: a duplicate name did not raise", file=sys.stderr)
            failures += 1
        except SystemExit:
            pass

        # A pinned entry excludes only its own release; a bare name excludes
        # every release; an unlisted name nothing.
        for dist, version, expect in (("Pinned::Dist", "1.2.3", True),
                                      ("Pinned::Dist", "1.2.4", False),
                                      ("Pinned::Dist", None, False),
                                      ("BareName", "9", True),
                                      ("Other", "1.2.3", False)):
            if is_excluded(got, dist, version) != expect:
                print(f"is_excluded({dist!r}, {version!r}) != {expect}", file=sys.stderr)
                failures += 1

        with open(excl, "w", encoding="utf-8") as fh:
            fh.write("Dup@1 one\nDup two\n")
        try:
            load_exclude(excl)
            print("load_exclude: a name listed twice (one pinned) did not raise",
                  file=sys.stderr)
            failures += 1
        except SystemExit:
            pass

        with open(excl, "w", encoding="utf-8") as fh:
            fh.write("NoVersion@ reason\n")
        try:
            load_exclude(excl)
            print("load_exclude: an empty pinned version did not raise", file=sys.stderr)
            failures += 1
        except SystemExit:
            pass

        if load_exclude(os.path.join(tmp, "does-not-exist.txt")) != {}:
            print("load_exclude: a missing file must mean no exclusions", file=sys.stderr)
            failures += 1

    # load_accepted / accepted_entry: a file matches only in exactly the
    # recorded shape, so an entry can never hide a different failure; a
    # malformed or duplicate entry is a hard error.
    with tempfile.TemporaryDirectory() as tmp:
        acc = os.path.join(tmp, "accepted.toml")
        entry_text = ('[[divergence]]\ndist = "A::B"\nfile = "t/x.t"\nissue = 1\n'
                      'reason = "r"\n'
                      'shape = { verdict = "fail", nok = 1, first_failure = "not ok 6 -" }\n')
        with open(acc, "w", encoding="utf-8") as fh:
            fh.write(entry_text)
        got = load_accepted(acc)
        same = {"verdict": "fail", "ok": 6, "nok": 1, "first_failure": "not ok 6 -"}
        cases = [
            ("the recorded shape matches", ("A::B", "t/x.t", same), True),
            ("another failing assertion does not match",
             ("A::B", "t/x.t", {**same, "first_failure": "not ok 5 -"}), False),
            ("an extra failure does not match", ("A::B", "t/x.t", {**same, "nok": 2}), False),
            ("a die does not match", ("A::B", "t/x.t", {**same, "verdict": "die"}), False),
            ("another file does not match", ("A::B", "t/y.t", same), False),
            ("another dist does not match", ("A::C", "t/x.t", same), False),
            ("no mutsu side does not match", ("A::B", "t/x.t", None), False),
        ]
        for name, args, want in cases:
            if (accepted_entry(got, *args) is not None) != want:
                print(f"accepted_entry: {name}: want {want}", file=sys.stderr)
                failures += 1

        # An empty first_failure: a run that stops short of its plan with no
        # error line, whose record has no first_failure key.
        with open(acc, "w", encoding="utf-8") as fh:
            fh.write(entry_text.replace(
                'verdict = "fail", nok = 1, first_failure = "not ok 6 -"',
                'verdict = "die", ok = 13, plan = 14, first_failure = ""'))
        got = load_accepted(acc)
        short = {"verdict": "die", "ok": 13, "nok": 0, "plan": 14}
        for name, side, want in (
                ("no first_failure matches an empty one", short, True),
                ("an error line does not match an empty one",
                 {**short, "first_failure": "Died"}, False),
                ("another count does not match", {**short, "ok": 12}, False)):
            if (accepted_entry(got, "A::B", "t/x.t", side) is not None) != want:
                print(f"accepted_entry: {name}: want {want}", file=sys.stderr)
                failures += 1

        # A list of alternatives: each an exact line or a whole-line `re:`.
        with open(acc, "w", encoding="utf-8") as fh:
            fh.write(entry_text.replace(
                'first_failure = "not ok 6 -"',
                'first_failure = ["free(): invalid pointer", "re:the len is \\\\d+"]'))
        got = load_accepted(acc)
        crash = {"verdict": "fail", "nok": 1}
        for name, line, want in (
                ("an exact alternative matches", "free(): invalid pointer", True),
                ("a pattern alternative matches", "the len is 7056", True),
                ("a pattern matches the whole line only", "the len is 7056 but", False),
                ("another line does not match", "free(): double free", False)):
            if (accepted_entry(got, "A::B", "t/x.t",
                               {**crash, "first_failure": line}) is not None) != want:
                print(f"accepted_entry: {name}: want {want}", file=sys.stderr)
                failures += 1

        for bad, why in ((entry_text + entry_text, "a duplicate entry"),
                         (entry_text.replace('issue = 1\n', ''), "a missing issue"),
                         (entry_text.replace('verdict = "fail", ', ''), "a shape without verdict"),
                         (entry_text.replace('nok = 1', 'nokk = 1'), "an unknown shape key"),
                         (entry_text.replace('"not ok 6 -"', '[]'), "an empty alternatives list"),
                         (entry_text.replace('"not ok 6 -"', '["re:("]'), "a bad pattern")):
            with open(acc, "w", encoding="utf-8") as fh:
                fh.write(bad)
            try:
                load_accepted(acc)
                print(f"load_accepted: {why} did not raise", file=sys.stderr)
                failures += 1
            except SystemExit:
                pass

        if load_accepted(os.path.join(tmp, "does-not-exist.toml")) != {}:
            print("load_accepted: a missing file must mean no entries", file=sys.stderr)
            failures += 1

    # sandbox_wrap must set NO_NETWORK_TESTING=1 for both interpreters so a
    # distribution's own `try require IO::Socket::SSL` / NO_NETWORK_TESTING
    # guard sees the no-network condition and skips, instead of mutsu (which
    # bundles the module Rakudo lacks) attempting and failing a doomed
    # connection -- the divergence in #8844.
    with tempfile.TemporaryDirectory() as tmp:
        wrapped = sandbox_wrap(["mutsu", "-e", "1"], tmp, os.path.join(tmp, "home"))
        if "NO_NETWORK_TESTING" not in wrapped:
            print("sandbox_wrap: missing --setenv NO_NETWORK_TESTING", file=sys.stderr)
            failures += 1
        else:
            idx = wrapped.index("NO_NETWORK_TESTING")
            if wrapped[idx - 1] != "--setenv" or wrapped[idx + 1] != "1":
                print(f"sandbox_wrap: malformed NO_NETWORK_TESTING setenv: {wrapped!r}",
                      file=sys.stderr)
                failures += 1
        cache_idx = wrapped.index("XDG_CACHE_HOME") if "XDG_CACHE_HOME" in wrapped else -1
        expected_cache = os.path.join(tmp, "home", ".cache")
        if (cache_idx < 1 or wrapped[cache_idx - 1] != "--setenv"
                or wrapped[cache_idx + 1] != expected_cache):
            print(f"sandbox_wrap: malformed XDG_CACHE_HOME setenv: {wrapped!r}",
                  file=sys.stderr)
            failures += 1

        # The bind must come after HOME's tmpfs mount. Two invocations for
        # one distribution see the same cache, but another distribution does
        # not. Exercise the actual mount when bwrap is available.
        if have_bwrap():
            home = os.path.join(tmp, "home")
            first_cache = os.path.join(tmp, "first-cache")
            second_cache = os.path.join(tmp, "second-cache")
            for path in (home, first_cache, second_cache):
                os.mkdir(path, 0o700)
            unsafe_cache = os.path.join(tmp, "unsafe-cache")
            os.symlink(first_cache, unsafe_cache)
            try:
                sandbox_wrap(["mutsu", "-e", "1"], tmp, home,
                             cache_dir=unsafe_cache)
                print("sandbox_wrap: accepted symlink cache directory", file=sys.stderr)
                failures += 1
            except ValueError:
                pass
            write = [sys.executable, "-c", "import os; from pathlib import Path; "
                     "Path(os.environ['XDG_CACHE_HOME'], 'probe').write_text('warm')"]
            read = [sys.executable, "-c", "import os; from pathlib import Path; "
                    "print(Path(os.environ['XDG_CACHE_HOME'], 'probe').read_text())"]
            missing = [sys.executable, "-c", "import os; from pathlib import Path; "
                       "print(Path(os.environ['XDG_CACHE_HOME'], 'probe').exists())"]
            first = subprocess.run(sandbox_wrap(write, tmp, home, cache_dir=first_cache),
                                   capture_output=True, text=True)
            second = subprocess.run(sandbox_wrap(read, tmp, home, cache_dir=first_cache),
                                    capture_output=True, text=True)
            isolated = subprocess.run(sandbox_wrap(missing, tmp, home,
                                                    cache_dir=second_cache),
                                      capture_output=True, text=True)
            if (first.returncode != 0 or second.returncode != 0
                    or second.stdout.strip() != "warm" or isolated.returncode != 0
                    or isolated.stdout.strip() != "False"):
                print("sandbox_wrap: per-dist cache did not persist in isolation: "
                      f"{first.stderr!r}, {second.stderr!r}, {isolated.stderr!r}",
                      file=sys.stderr)
                failures += 1

    # The sandbox must not hand a distribution the runner's tokens: secret-
    # looking variables are unset, ordinary ones (PATH, LANG) are kept.
    masks = _sandbox_secret_masks({
        "PATH": "/usr/bin", "LANG": "C.UTF-8", "GH_TOKEN": "x", "GITHUB_TOKEN": "x",
        "ACTIONS_RUNTIME_TOKEN": "x", "ACTIONS_RESULTS_URL": "x", "NPM_CONFIG_TOKEN": "x",
        "TAGPR_APP_PRIVATE_KEY": "x", "MUTSULIB": "/lib"})
    unset = {masks[i + 1] for i, a in enumerate(masks) if a == "--unsetenv"}
    for name in ("GH_TOKEN", "GITHUB_TOKEN", "ACTIONS_RUNTIME_TOKEN",
                 "ACTIONS_RESULTS_URL", "NPM_CONFIG_TOKEN", "TAGPR_APP_PRIVATE_KEY"):
        if name not in unset:
            print(f"sandbox_wrap: {name} is not unset", file=sys.stderr)
            failures += 1
    for name in ("PATH", "LANG", "MUTSULIB"):
        if name in unset:
            print(f"sandbox_wrap: {name} must stay set", file=sys.stderr)
            failures += 1

    # kpi(): an excluded distribution (bare-name or pinned to its version) is
    # out of every parity figure; a pin on another version is not.
    def rec(dist, version, status, base, par):
        return {"dist": dist, "version": version, "status": status,
                "totals": {"baseline_files": base, "parity_files": par,
                           "baseline_assertions": base * 10,
                           "mutsu_assertions": par * 10}}
    records = [rec("Good", "1", "green", 3, 3), rec("Bad", "1", "red", 2, 0),
               rec("Out", "1", "red", 5, 0), rec("Pinned", "2", "green", 4, 4),
               rec("NoBase", "1", "no_baseline", 0, 0)]
    k = kpi(records, {"Out": (None, "out of scope"), "Pinned": ("2", "this release")})
    want = {"dist_parity": 50.0, "file_parity": 60.0, "assertion_parity": 60.0,
            "graded_distributions": 2, "green_distributions": 1,
            "baseline_files": 5, "parity_files": 3,
            "excluded_dists": ["Out", "Pinned"]}
    for key, value in want.items():
        if k[key] != value:
            print(f"kpi: {key}: want {value!r}, got {k[key]!r}", file=sys.stderr)
            failures += 1
    k = kpi(records, {"Pinned": ("1", "an older release")})
    if (k["graded_distributions"], k["green_distributions"]) != (4, 2):
        print(f"kpi: a pin on another version must not exclude: {k}", file=sys.stderr)
        failures += 1

    # regressions(): a status moving down the ranking or a file losing
    # parity at the same version counts, and so does a new version that is
    # no longer green; a file now `no_baseline`, an improvement and a new or
    # vanished record do not.
    def snap(status, version="1", **files):
        return {"status": status, "version": version,
                "files": [{"path": p, "cmp": c} for p, c in files.items()]}
    prev = {"Grid": snap("green", t_a="parity"), "Same": snap("red", t_a="regression"),
            "Bumped": snap("green", "1", t_a="parity"), "Lost": snap("partial", t_a="parity"),
            "NoBase": snap("green", t_a="parity"), "Better": snap("red", t_a="regression"),
            "Acc": snap("green", t_a="accepted"), "Gone": snap("green")}
    cur = {"Grid": snap("red", t_a="regression"), "Same": snap("red", t_a="regression"),
           "Bumped": snap("red", "2", t_a="regression"),
           "Lost": snap("partial", t_a="regression", t_b="parity"),
           "NoBase": snap("green", t_a="no_baseline"), "Better": snap("green", t_a="parity"),
           "Acc": snap("green", t_a="parity"), "New": snap("red", t_a="regression")}
    got = regressions(prev, cur)
    want = [("Bumped", "1 → 2", "green", "red", []), ("Grid", "1", "green", "red", ["t_a"]),
            ("Lost", "1", "partial", "partial", ["t_a"])]
    if got != want:
        print(f"regressions: want {want!r}, got {got!r}", file=sys.stderr)
        failures += 1

    # ledger_records_at() / ledger_stamp(): read the records of a commit, not
    # of the working tree, and report a missing commit or stamp as None.
    if shutil.which("git"):
        with tempfile.TemporaryDirectory() as repo:
            def g(*a):
                subprocess.run(["git", "-C", repo, *a], check=True, capture_output=True)
            g("init", "-q")
            os.makedirs(os.path.join(repo, "ecosystem", "dists", "A"))
            rec_path = os.path.join(repo, "ecosystem", "dists", "A", "A-B.json")
            with open(rec_path, "w", encoding="utf-8") as fh:
                json.dump({"dist": "A::B", "status": "green"}, fh)
            g("add", "-A")
            g("-c", "user.name=t", "-c", "user.email=t@t", "commit", "-q", "-m", "x")
            with open(rec_path, "w", encoding="utf-8") as fh:
                json.dump({"dist": "A::B", "status": "red"}, fh)
            at = ledger_records_at(repo, "HEAD")
            if at != {"A::B": {"dist": "A::B", "status": "green"}}:
                print(f"ledger_records_at: read {at!r}", file=sys.stderr)
                failures += 1
            if ledger_records_at(repo, "no-such-ref") is not None:
                print("ledger_records_at: a missing ref must be None", file=sys.stderr)
                failures += 1
            if ledger_stamp(repo) is not None:
                print("ledger_stamp: no stamp must be None", file=sys.stderr)
                failures += 1
            with open(os.path.join(repo, "ecosystem", ".ledger-ref"), "w",
                      encoding="utf-8") as fh:
                fh.write("abc123\n")
            if ledger_stamp(repo) != "abc123":
                print(f"ledger_stamp: read {ledger_stamp(repo)!r}", file=sys.stderr)
                failures += 1

    # A download outlives two 503s, and does not repeat a 404.
    real_open = urllib.request.urlopen
    for codes, want in (([503, 503], b"ok"), ([404], 404), ([503] * 4, 503)):
        left = list(codes)

        def fake_open(url, timeout):
            if left:
                raise urllib.error.HTTPError(url, left.pop(0), "refused", {}, None)
            return io.BytesIO(b"ok")

        urllib.request.urlopen = fake_open
        try:
            got = _download("self-test", pauses=(0, 0, 0))
        except urllib.error.HTTPError as error:
            got = error.code
        finally:
            urllib.request.urlopen = real_open
        if got != want or left:
            print(f"_download: {codes} gave {got!r}, want {want!r}", file=sys.stderr)
            failures += 1

    print(f"ecosystem_common self-test: "
          f"{'all cases pass' if not failures else f'{failures} failure(s)'}")
    return 1 if failures else 0


if __name__ == "__main__":
    if "--self-test" in sys.argv:
        raise SystemExit(_self_test())
    sys.exit("this module is imported by the sweeps; --self-test runs its checks")
