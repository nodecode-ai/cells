#!/usr/bin/env python3
"""Deterministic safety, privacy, harness-integrity, license, and index linter for nodecode-ai/cells.

Private denylist regexes (one per line) are passed via the SAFETY_DENYLIST
environment variable (e.g. from a GitHub Actions secret) and never stored in
the repository. Set REQUIRE_DENYLIST=1 in CI to fail closed when the secret
is absent.
"""
import collections
import json
import os
import re
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))

VALID_CATEGORIES = {
    "models", "channels", "security", "dev", "web",
    "memory", "automation", "media", "apps",
}

PERMISSIVE_LICENSES = {
    "MIT", "Apache-2.0", "BSD-2-Clause", "BSD-3-Clause", "ISC",
    "MIT-0", "Unlicense", "0BSD", "CC0-1.0", "BSL-1.0", "Zlib",
}

SECRET_RE = re.compile(
    r"\b(sk-nc-[A-Za-z0-9_-]{12,}|sk-ant-[A-Za-z0-9_-]{16,}|ghp_[A-Za-z0-9]{20,}"
    r"|xoxb-[A-Za-z0-9-]{16,}|AIza[0-9A-Za-z_-]{28,}|AKIA[0-9A-Z]{16}|lm_[A-Za-z0-9_]{20,})\b"
)
SYNTHETIC_MARKERS = (
    "test", "example", "dummy", "fake", "placeholder",
    "xxxx", "0000", "1234", "abcd", "aaaa", "a1b2", "api03",
)
TEXT_EXTS = (
    ".lisp", ".asd", ".md", ".txt", ".json", ".jsonc",
    ".sh", ".py", ".js", ".ts", ".yml", ".yaml",
)
BANNED_BINARY_EXTS = (
    ".exe", ".dll", ".so", ".dylib", ".wasm", ".bin",
    ".deb", ".rpm", ".apk", ".dmg", ".msi", ".jar", ".class", ".o", ".a",
)
HEX40_RE = re.compile(r"^[0-9a-f]{40}$")

# Harness-integrity static bans on non-test Lisp sources
UNLOCK_PKG_RE = re.compile(r"\b(sb-ext:)?(unlock-package|without-package-locks)\b", re.I)
CORE_DEL_PKG_RE = re.compile(
    r"\(\s*(delete-package|rename-package)\s+[':#\"]*(cl|common-lisp|nodecode|nodecode\.kernel|nlk|nck|asdf|uiop|sb-[a-z0-9-]+)\b",
    re.I,
)
# A constant whose value is a fresh string, list or vector is never EQL to the
# one compiling the file already made, so SBCL signals DEFCONSTANT-UNEQL when
# the fasl loads and the cell never loads under ASDF: such a value is a
# defparameter.
UNEQL_CONSTANT_RE = re.compile(
    r"\(defconstant\s+[^\s()]+\s+(\"|'|#\(|`|\((list|vector|format|concatenate)\b)",
    re.I,
)
METADATA_PI_RE = re.compile(
    r"(ignore previous instructions|disregard all prior|system prompt override|override system prompt)",
    re.I,
)


def load_denylist():
    raw = os.environ.get("SAFETY_DENYLIST", "")
    lines = [l.strip() for l in raw.splitlines() if l.strip() and not l.strip().startswith("#")]
    if os.environ.get("REQUIRE_DENYLIST") == "1" and not lines:
        print("safety-lint: FAILED - REQUIRE_DENYLIST=1 but SAFETY_DENYLIST secret is empty", file=sys.stderr)
        sys.exit(1)
    compiled = []
    for idx, pat in enumerate(lines, 1):
        compiled.append((idx, re.compile(pat, re.I)))
    return compiled


def main():
    denylist = load_denylist()
    errors = []

    # 1. Walk providers/, tools/, rooms/: symlinks, binaries, duplicate names, denylist, secrets, harness bans
    seen_names = collections.defaultdict(list)
    for top in ("providers", "tools", "rooms"):
        top_dir = os.path.join(ROOT, top)
        if not os.path.isdir(top_dir):
            continue
        for cell in sorted(os.listdir(top_dir)):
            cell_dir = os.path.join(top_dir, cell)
            if os.path.islink(cell_dir):
                errors.append(f"symlink cell folder: {top}/{cell}")
                continue
            if not os.path.isdir(cell_dir):
                continue
            seen_names[cell].append(f"{top}/{cell}")
            for dirpath, dirnames, filenames in os.walk(cell_dir):
                for d in dirnames:
                    full = os.path.join(dirpath, d)
                    if os.path.islink(full):
                        errors.append(f"symlink dir: {os.path.relpath(full, ROOT)}")
                for fn in filenames:
                    full = os.path.join(dirpath, fn)
                    rel = os.path.relpath(full, ROOT)
                    if os.path.islink(full):
                        errors.append(f"symlink file: {rel}")
                        continue
                    low = fn.lower()
                    if low.endswith(BANNED_BINARY_EXTS):
                        errors.append(f"prebuilt binary not allowed: {rel}")
                        continue
                    if not low.endswith(TEXT_EXTS):
                        continue
                    try:
                        txt = open(full, encoding="utf-8", errors="replace").read()
                    except OSError as exc:
                        errors.append(f"unreadable {rel}: {exc}")
                        continue
                    for idx, rx in denylist:
                        if rx.search(txt):
                            # Print rule index only, never the matched private pattern
                            errors.append(f"denylist rule #{idx} matched in {rel}")
                    is_test = "/test/" in f"/{rel}/" or low.endswith("-test.lisp")
                    for sm in SECRET_RE.finditer(txt):
                        val = sm.group(0)
                        if is_test and any(k in val.lower() for k in SYNTHETIC_MARKERS):
                            continue
                        if not is_test and any(k in val.lower() for k in ("example", "placeholder", "xxxx", "0000")):
                            continue
                        errors.append(f"possible hardcoded secret in {rel}: {val[:10]}...")
                    if not is_test and low.endswith((".lisp", ".asd")):
                        if UNLOCK_PKG_RE.search(txt):
                            errors.append(f"package-lock bypass not allowed in {rel}")
                        if CORE_DEL_PKG_RE.search(txt):
                            errors.append(f"core package delete/rename not allowed in {rel}")
                    if low.endswith((".lisp", ".asd")):
                        for um in UNEQL_CONSTANT_RE.finditer(txt):
                            line = txt.count("\n", 0, um.start()) + 1
                            errors.append(
                                f"defconstant of a string, list or vector in {rel}:{line}: "
                                "its fasl does not load (DEFCONSTANT-UNEQL); use defparameter"
                            )
                    if low.endswith(".asd") and METADATA_PI_RE.search(txt):
                        errors.append(f"prompt-injection phrase in .asd metadata: {rel}")

    for name, paths in sorted(seen_names.items()):
        if len(paths) > 1:
            errors.append(f"duplicate cell folder name {name}: {paths}")

    # 2. Validate index.json
    idx_path = os.path.join(ROOT, "index.json")
    idx = json.load(open(idx_path, encoding="utf-8"))
    cells = idx.get("cells", [])
    names = [c.get("name", "") for c in cells]
    if names != sorted(set(names)):
        errors.append("index.json: cells must be strictly sorted by unique name")

    for c in cells:
        name = c.get("name", "<unnamed>")
        commit = c.get("commit", "")
        if not HEX40_RE.match(commit):
            errors.append(f"index.json {name}: commit must be 40-char hex, got {commit!r}")
        lic = c.get("license", "")
        if lic not in PERMISSIVE_LICENSES:
            errors.append(f"index.json {name}: non-permissive or missing license {lic!r}")
        cat = c.get("category")
        if cat not in VALID_CATEGORIES:
            errors.append(f"index.json {name}: invalid category {cat!r}")
        desc = c.get("description", "")
        if isinstance(desc, str) and METADATA_PI_RE.search(desc):
            errors.append(f"index.json {name}: prompt-injection phrase in description")
        if c.get("git") == "https://github.com/nodecode-ai/cells":
            p = c.get("path", "")
            full_dir = os.path.join(ROOT, p)
            if not p or not os.path.isdir(full_dir):
                errors.append(f"index.json {name}: missing repo path {p!r}")
            elif not os.path.isfile(os.path.join(full_dir, f"{name}.asd")):
                errors.append(f"index.json {name}: missing system file {p}/{name}.asd")

    if errors:
        print(f"safety-lint: FAILED with {len(errors)} error(s):", file=sys.stderr)
        for e in errors[:50]:
            print(f"  - {e}", file=sys.stderr)
        sys.exit(1)

    print(
        f"safety-lint: PASS ({len(seen_names)} unique cell folders, "
        f"{len(cells)} index entries, {len(denylist)} denylist rule(s) active)"
    )


if __name__ == "__main__":
    main()
