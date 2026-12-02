# wasm-e2e runs on pull requests that touch the site or the wasm build

`wasm-e2e` was post-merge only (ADR-11581), so it never ran on the PRs it could catch. On
2026-11-28 three bench-dashboard PRs were each green on their own branch, and together they left
`main` red for four days (#19402, fixed by #19899).

A pull request now runs `wasm-e2e` when its diff touches what the job builds or reads (ADR-19929):
`site/`, the wasm bridge, `Cargo.toml`/`Cargo.lock`, the npm package build, the bench dashboard
generator, or `ci.yml` itself. A new `scripts/ci-docs-only.sh --wasm-e2e` mode makes the call,
and an unreadable diff runs the job. Every other PR still leaves the job to the hourly run on
`main`.

The same investigation found that `scripts/bench-visualize.py` was classified as documentation, so
a PR that changed only the dashboard generator skipped every build job. `--check-inputs` now also
scans the two site tests `ci.yml` runs. That puts the generator under the guard that keeps build
inputs off the documentation allowlist.
