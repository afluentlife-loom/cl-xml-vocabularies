# Changesets between sessions — typed references as the message

<!-- audience: contributor -->

Every session's worktree shares one git object store, so a commit-pinned
revision URI — `rev:<repo>@<sha>/<path>#function(p::f)` — resolves in any of
them. A **changeset** is the set of definitions that changed between two
commits, written as an XLink linkbase of such references
(`changeset:changeset`, `changeset:render`): one extended link per change —
`changed`, `added` (with the definition it follows), `removed`, or a
non-Lisp `file` — its locators the base and theirs versions. Measured: main
→ play/pointer-holes on `tools/rev-uri.lisp` is 7 changes, 4.7 KB.

The receiver does not take a description on trust: it resolves the
references and plans **three ways, per definition** (`changeset:merge-plan`),
comparing tokens (comments and whitespace do not count):

| ours vs base / theirs | action |
|---|---|
| ours = base | `:take` — replace / insert after its anchor / delete, by identity |
| ours = theirs | `:already` |
| both differ | `:conflict` — one named definition, not a hunk |

`changeset:apply-plan` carries out the takes, re-scanning after each and
verifying the pointer now names theirs' tokens; otherwise the file is left
alone. An anonymous form (`form(n)`) is a position, not an identity — reported,
not merged. A literate-managed file is refused (its source is the `.xhtml`).

**Base.** The plan is right against the RECEIVER's merge base with theirs:
re-derive the changeset from `git merge-base ours theirs` — a receiver behind
the sender's base would otherwise read an intervening change as "both
changed it". The message's own base is advisory.

**Uncommitted work** is shared by `changeset:snapshot` (`git stash create`):
a commit object no ref points at, resolvable by every session (prunable by
`git gc` after its expiry — fine for an exchange, not for a record).

**Not changed by it:** a definition-level merge is still a merge — gate the
result; the lease still guards the primary tree; a peer's message is data.

Depends on each typed identity naming exactly one definition (rev-uri,
2026-10-03: eql values and APPLIES-TO kept; a tree guard in the rev-uri suite).
Prototype: test/changeset/tests.lisp (every claim falsified). Gated since
2026-10-03: suite `changeset` in tools/verify-everything.lisp, 21/0 at
969e18b8.

See also `docs/design-review-layer.md`: the Swift/Studio edit-review layer
wants this three-way, its merge-base rule and its digests.
