# Agent workflow

## Flow

Prefer the most downstream existing artifact: `ticket > spec > conversation`. Do not repeat
discovery that the ticket already settles. Use `to-spec` and `to-tickets` only when the work
has no adequate ticket.

For one ticket:

1. **Plan** with `planner` when the ticket leaves implementation choices open.
2. **Implement** with `implementer`; it runs the focused specs. Spawn `tester` when a failing
   check needs narrowing outside the implementer.
3. **Review** behavior-changing code with `reviewer`. For docs-only, config-only and
   mechanical diffs the coordinator reviews the diff itself.
4. **Correct** at most once (see Correction budget).
5. **Check** with `make ci`.
6. **Commit and open a PR** (see Commits and completion).

The main session is the coordinator: it owns integration, Git and PRs. It runs independent
tickets in parallel, with one implementer per ticket and separate file ownership.

## Roles and model profiles

| Role          | Does                                   | Business (default) | Economy       |
| ------------- | -------------------------------------- | ------------------ | ------------- |
| `planner`     | Turns a ticket into a brief            | Opus high          | Sonnet medium |
| `implementer` | Implements one brief, focused specs    | Sonnet high        | Sonnet low    |
| `reviewer`    | Reviews one diff independently         | Opus high          | Sonnet medium |
| `tester`      | Runs and narrows checks (optional)     | Sonnet medium      | Sonnet low    |

- **Business** is set in the frontmatter of `.claude/agents/<role>.md`. Spawn roles without
  model or effort overrides.
- **Economy** applies from the user's "Model Economy" until "Model Business" or the end of
  the session: on every spawn, pass the Economy column's values as the Agent tool's `model`
  and `effort` parameters. For security, data-write, migration, concurrency or architecture
  tickets, spawn `planner` and `reviewer` with the Business values instead.
- Name the active profile once in the final report.

## Skills

Invoke a matching skill through the Skill tool.

| Situation                                                    | Skill                                     |
| ------------------------------------------------------------ | ----------------------------------------- |
| Review of a ticket with behavior-changing code               | `code-review` (`reviewer`, before commit) |
| Implementing a ticket with behavior change                   | `tdd` (`implementer`)                     |
| Hard bug, flaky or unexplained failure                       | `diagnosing-bugs`                         |
| A term or durable decision is being settled (glossary, ADR)  | `domain-modeling`                         |
| Turning a settled conversation into a spec and tickets       | `to-spec`, then `to-tickets`              |
| Editing `AGENTS.md`, agent docs, agent roles or skills       | `writing-for-agents`                      |

`code-review` fixed point: the commit before the ticket's first commit, or `HEAD` plus the
working tree before committing. Spec source: the ticket. Standards source: `AGENTS.md`.

When a skill and this repository disagree, `AGENTS.md`, this workflow and the ticket win.

## Correction budget

The initial implementation, including its own red/green fixes, does not count. At most
**one** correction cycle follows the first review.

A finding is **substantial** when an acceptance criterion is missing or wrong, a repository
rule is violated, behavior is incorrect, or a test is missing for changed behavior. Naming
and style judgement calls are minor: report them, and fix them only inside a correction
that already happens.

1. The first review finds a substantial issue: the coordinator updates the brief (through
   `planner` when the ticket was planned) and `implementer` makes one focused correction.
2. The second review still finds a substantial issue: stop and ask the user.

Also stop and ask when a failure exposes a wrong architectural assumption, a material scope
change, a needed `orgfdb` CLI change (file an issue in `hubisan/org-files-db`) or dependency
change, or the same structural failure repeating. Final `make ci` compile, lint and indent
fixes are not a correction cycle; a failing test that needs a code change is.

## Testing and context budget

- The implementer runs the narrowest relevant specs while working; the coordinator runs
  `make ci` once at the end of the ticket.
- Focused Buttercup run, filtered by a regexp over `describe` and `it` descriptions (needs
  `make setup` once):

  ```sh
  eask emacs --batch -L lisp -L tests -l buttercup \
    -f buttercup-run-discover "$PWD/tests" --pattern "shared orgfdb process layer"
  ```

  Pass an absolute test directory (`"$PWD/tests"`); a relative one fails to load. Without
  Eask, replace `eask emacs` by `emacs -Q -L <path-to-buttercup>`. Byte-compile check:
  `eask recompile`. Full suite: `make test`.
- Keep command output compact; read detailed logs only when a step fails.
- Briefs name the exact files and sections, so the implementer loads only those.

## Tests

- Tests are Buttercup specs in `tests/` (currently `tests/org-files-db-test.el`), grouped in
  one top-level `describe` per area (for example `"shared orgfdb process layer"`) so
  `--pattern` can select them. Add new specs to the matching area.
- Edge cases live in the specs of the module that owns them (process, presentation
  decoding, faces, views, watcher and so on), not in end-to-end command specs. Command specs
  keep one or two smoke tests per feature plus error-path checks. A lower-layer test stays
  at its layer.
- Prefer table-driven specs (a list of cases looped into `it` forms) to several
  near-identical `it` forms.
- Stub `orgfdb` at the process seam (`org-files-db-process.el`) with `spy-on` or `cl-letf`,
  returning recorded presentation-json or error payloads. Unit tests never start a real
  `orgfdb` process. An integration test that needs the real binary is marked as such and
  skips cleanly when `orgfdb` is not installed; set `ORG_FILES_DB_TEST_ORGFDB` to run it.
- To check a change against the real `orgfdb` by hand, `scripts/e2e-index.sh [CORPUS]`
  indexes a copy of a directory and prints the `org-files-db-configs` setup. The directory
  rename fixtures come from `scripts/regen-dir-fixtures.sh`; regenerate them instead of
  editing ids or byte offsets by hand.
- File and buffer actions use temporary files and buffers and clean them up; tests work
  only on their own fixtures, never on the user's Org files or configuration.
- Test-only helpers use the `org-files-db-test--` prefix. Reuse existing helpers in
  `tests/` instead of defining local copies.

## Commits and completion

- One commit per completed ticket after review and `make ci` (branch and commit rules:
  `AGENTS.md`). The PR body says `Closes #<issue>`.
- Before declaring a ticket complete: review the diff against the ticket, run `make ci`
  (or `make check-offline`, see `AGENTS.md`), update docs and `CHANGELOG.org` as `AGENTS.md`
  requires, and report what was implemented, what was tested and what remains untested.
