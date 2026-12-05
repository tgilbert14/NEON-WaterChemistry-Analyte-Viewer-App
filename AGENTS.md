# NEON Water Chemistry Analyte Viewer: agent instructions

This repository is worked by Claude Code and Codex. Before any work, read
`docs/neonize-playbook.md` (the pointer) and the canonical suite playbook it names,
`NEON-Driver-Cascade/docs/neonize-playbook.md`. Then read this repository's local
authority files: `docs/BUILD-TEST-HANDOFF.md`, `DEPLOY.md`, and `docs/EXPERT-REVIEW.md`.

Settled suite rules live in the canonical playbook, not in this file.

Before you push, run `bash ci/local.sh`. It runs the same steps as the `check` workflow, the one
check a pull request has to pass; `ci/README.md` explains each step and how to fix `manifest.json`
after changing a published file (`node ci/manifest.mjs fix`).
