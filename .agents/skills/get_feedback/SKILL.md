---
name: get_feedback
description: Runs independent, blind peer reviews across Gemini and Claude Sonnet (via local agy CLI) for spec fidelity, correctness/privacy, maintainability, and R package quality before merging into main.
---

# Dual Blind Independent Review (`get_feedback`) Skill

This skill dispatches a diff, release patch, or full codebase dossier to **two independent models** (**Gemini** and **Claude Sonnet**) via the local `agy` CLI. Each model reviews the material in isolation without seeing the other's output, saving structured reports to `Feedback/`.

---

## 1. When to Run

- **Release Gate (`stage` → `main`)**: Before merging a release into `main`.
- **On-Demand**: Whenever you want an independent dual blind review of a diff, phase milestone, or PR.

---

## 2. Configuration

Model configuration lives in `.agents/skills/get_feedback/config.json` (or an optional local override at `Feedback/config.json`). Default reviewers:

- **Gemini**: `gemini-4-neon-high` (`local_agy`) → `Feedback/gemini.txt`
- **Claude Sonnet**: `claude-sonnet-5-5-high` (`local_agy`) → `Feedback/claude.txt`

---

## 3. Running a Review

```bash
python3 .agents/skills/get_feedback/scripts/fetch_feedback.py -f Feedback/review_dossier.txt
```

Or target a single reviewer:

```bash
python3 .agents/skills/get_feedback/scripts/fetch_feedback.py -m gemini -f <file>
python3 .agents/skills/get_feedback/scripts/fetch_feedback.py -m claude -f <file>
```

---

## 4. Review Criteria

Both reviewers evaluate the dossier across four pillars:

1. **Spec & Architecture Fidelity**: adherence to `spec/canonical-schema.md`, `spec/canonical-schema.json`, `spec/expr-dsl.md`, and clean-room MIT licensing.
2. **Correctness, Edge Cases & Security/Privacy**: bugs, parser/translator edge cases, ODK/tabular round-trip fidelity, `suggest_sanitisation()` / `apply_sanitisation()` privacy leakage risks and expression-note fidelity, and `suggest_restrictions()` / `apply_restrictions()` rule validation/heuristics, `gen_data()` topological ordering/constraints/RNG handling.
3. **Maintainability & Code Quality**: concise idiomatic R/S3 code, lean dependencies, `{dplyr}`/`{matchmaker}`/`{labelled}` interoperability.
4. **Documentation, Packaging & Test Coverage**: `DESCRIPTION`, `NAMESPACE`, `README.md`, and `tests/testthat/` gaps.

---

## 5. Output Storage

- **Latest Outputs**: `Feedback/gemini.txt` and `Feedback/claude.txt`
- **Timestamped Archive**: `Feedback/archive/<model>_YYYYMMDD_HHMMSS.txt`
- `Feedback/` is gitignored and excluded via `.Rbuildignore`.
