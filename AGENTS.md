# NEON Water Chemistry Analyte Viewer: agent instructions

This repository is worked by Claude Code and Codex. Before any work, read
`docs/neonize-playbook.md` (the pointer) and the canonical suite playbook it names,
`NEON-Driver-Cascade/docs/neonize-playbook.md`. Then read this repository's local
authority files: `docs/BUILD-TEST-HANDOFF.md`, `DEPLOY.md`, and `docs/EXPERT-REVIEW.md`.

Settled suite rules live in the canonical playbook, not in this file.

Before you push, run `bash ci/local.sh`. It runs the same steps as the `check` workflow, the one
check a pull request has to pass; `ci/README.md` explains each step and how to fix `manifest.json`
after changing a published file (`node ci/manifest.mjs fix`).

`ci/test.sh` drives the app in Chromium, so `ci/local.sh` needs Node and network access the
first time: it runs `npm ci` when `node_modules` lacks Playwright 1.55.1 and installs Playwright's
Chromium. Set `BOOT_PORT` to give the app a free port. On macOS it skips the refresh verifier
(its exact search-index comparison needs Linux); `check` runs it.
