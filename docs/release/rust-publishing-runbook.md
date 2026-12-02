# Publishing the Rust port's crates — a runbook for David

A tool for David (decision 1110b; internal record plan-0655). No worker runs any step of it:
the account, the token and every publish are David's (decision 1090), and
nothing below has been done. It names no token and holds no credential.

The crates are the Rust port's (rust-xml-vocabularies) as internal record plan-0655 left them:
ten publishable crates named under the one prefix `weft` (decision 1108;
`[workspace.metadata.crate-names]` in the port's `Cargo.toml`), each carrying
`LICENSE` and `NOTICE` (and `LICENSE-UNICODE` where it ships Unicode data),
every path dependency versioned, `cargo package` green for all ten. A name is
reserved only by publishing it: on 2026-11-29 every name below was free on
crates.io, and `weft` and `weft-cli` were taken (decision 1109 names the
command's crate `weft-xml`, its binary `weft`).

## 0. Before anything: the public repository (decisions 1107, 1111)

The crates are published from a public repository that starts from a FRESH
SNAPSHOT, never from the port's own repository and its history.

1. Make the snapshot: in the port, `tools/fresh-snapshot.sh COMMIT DEST`. It
   exports the tree at COMMIT into DEST as a new repository with one commit
   and no remote, scans it with internal record plan-0648's hygiene rows and REFUSES on any
   finding. Its commit's author and committer are a name with no address
   (`FRESH_SNAPSHOT_AUTHOR`, default `snapshot`), and no commit identity of
   the port's history reaches it. Findings are cleared row by row in three
   lists in the port's `tools/` (internal record plan-0662, decision 1126), never by a
   pattern's being loosened: `fresh-snapshot.exclude` (paths that do not
   ship — the development records under `internal record docs/investigations/` — each with
   its reason, and the few files under them a test reads kept by name),
   `fresh-snapshot.fixtures` (one test-data file, one row, one pattern of
   that file's own third-party addresses and why) and
   `fresh-snapshot.allow` (third-party repositories that are the source). A
   row that clears nothing refuses the snapshot. On 2026-11-30 the Rust
   port's snapshot refuses on one row alone: three frozen CL exports of the
   QT3 / QT4 suites carry, in one case's reason, the build host a count was
   measured on; the text is CL's (`tools/emit-qt3-cases.lisp`), so it is
   reworded there and reaches the port at its next export re-pin, not
   patched in the port (internal record plan-0662's record, F2). Re-run until it prints
   `clean`.
2. Create the empty public repository under the GitHub account that
   cl-xml-vocabularies.asd's `:homepage` names (the account the project's
   home is declared under), and push the snapshot to it. This is yours; no
   worker creates a repository or adds a remote.
3. In the PUBLIC repository, set the crates' links in their one place:
   `repository = "<the public repository's URL>"` and
   `homepage = "<the same, or the project's page>"` in `[workspace.package]`,
   and `repository.workspace = true` and `homepage.workspace = true` in each
   of the ten publishable crates' `[package]`. Until this step no manifest
   carries either field (decision 1111): no published crate may link to a
   private repository or one that does not exist.
4. `[workspace.package] authors` is a name with no address since internal record plan-0662
   (crates.io does not show it, but it is in every `.crate`'s `Cargo.toml`);
   an address there is yours to add, and the snapshot refuses one of the
   port's commit addresses (its author-email row).

## 1. The account and the owners

- The owner is your crates.io account, signed in with the GitHub identity
  that is a member of the account in step 0.2 (crates.io accounts are GitHub
  logins).
- Publishing needs an API token from crates.io (Account Settings ▸ API Tokens),
  scoped to `publish-new` and `publish-update`, with an expiry. `cargo login`
  reads it from standard input and stores it in `CARGO_HOME/credentials.toml`;
  never put it in a file in a repository, a script or an environment file that
  is committed.
- After the first publish of each crate: `cargo owner --list weft-xdm` (and so
  on) shows its owners; `cargo owner --add github:ORG:TEAM CRATE` adds a team
  of that GitHub organisation as an owner, `cargo owner --remove LOGIN CRATE`
  removes one.

## 2. Pre-flight, in the public repository's checkout

```sh
python3 -I tools/crate-names.py check        # every name is weft-…
python3 -I tools/readme-numbers.py check     # the README's numbers are the floors'
tools/green.sh                               # every member, every feature set
tools/fresh-snapshot.sh HEAD "$(mktemp -d)/snap"   # still clean
cargo package --no-verify -p weft-xdm-generated -p weft-xdm -p weft-xquery-parser \
  -p weft-xpath-ir -p weft-xpath-parse -p weft-svg-syntax -p weft-xslt-runner \
  -p weft-xpath-ffi -p weft-xforms -p weft-xml
```

The last writes ten `.crate` files under `target/package/` without publishing
anything; internal record plan-0655 measured them at the port's a1dcc4d (decision 1110a;
internal record plan-0655's s2-package.txt, and s2-package-verify.txt with each `.crate`
built from its own contents):

| crate | .crate (compressed) | unpacked | of crates.io's 10 MB |
|---|---:|---:|---:|
| weft-xdm-generated | 118 KB | 850 KB | 1.2% |
| weft-xdm | 409 KB | 2,315 KB | 4.0% |
| weft-xquery-parser | 227 KB | 1,124 KB | 2.2% |
| weft-xpath-ir | 501 KB | 1,935 KB | 4.9% |
| weft-xpath-parse | 69 KB | 377 KB | 0.7% |
| weft-svg-syntax | 48 KB | 200 KB | 0.5% |
| weft-xslt-runner | 10 KB | 27 KB | 0.1% |
| weft-xpath-ffi | 70 KB | 236 KB | 0.7% |
| weft-xforms | 105 KB | 397 KB | 1.0% |
| weft-xml | 12 KB | 33 KB | 0.1% |

None is near the limit, so no raise is asked for. The largest tables are
weft-xdm's (CLDR's number formats, 906 KB of source, and the root collation,
137 KB), not weft-xdm-generated's; if a crate ever nears the limit, the
remedies in order of cost are: generate the table at build time from a
smaller encoding (a `build.rs` over a compact data file), move the table into
a crate of its own that only the functions needing it depend on (a
`weft-xdm-cldr`), or store it compressed and expand it on first use. The W3C
test data (25 MB) is excluded from weft-xpath-ir's package (`exclude`).

## 3. Publish, one crate at a time, in dependency order

Each crate's dry run resolves its dependencies from crates.io, so it can only
succeed once the crates before it are published: run each dry run directly
before its publish. `cargo publish` waits until the new version is in the
index before it returns.

| order | crate | depends on (in the workspace) |
|---:|---|---|
| 1 | weft-xdm-generated | — |
| 2 | weft-xdm | weft-xdm-generated |
| 3 | weft-xquery-parser | weft-xdm |
| 4 | weft-xpath-ir | weft-xdm, weft-xdm-generated, weft-xquery-parser |
| 5 | weft-xpath-parse | weft-xquery-parser (tests: weft-xpath-ir) |
| 6 | weft-svg-syntax | — |
| 7 | weft-xslt-runner | weft-xdm |
| 8 | weft-xpath-ffi | weft-xdm, weft-xpath-ir, weft-xpath-parse |
| 9 | weft-xforms | weft-xdm, weft-xpath-ir, weft-xpath-parse |
| 10 | weft-xml | weft-xdm, weft-xpath-ir, weft-xpath-parse |

For each CRATE, in that order:

```sh
cargo publish --dry-run -p CRATE     # packages, builds the .crate, uploads nothing
cargo publish -p CRATE               # IRREVERSIBLE: this version exists for ever
```

and after each publish check:

- the crate's page, `https://crates.io/crates/CRATE`: the version, the
  description, the licence `MIT`, the README rendered, the repository link of
  step 0.3;
- its documentation build, `https://docs.rs/crate/CRATE/0.1.0`: the build
  status (docs.rs builds with the default features; weft-xpath-ir's `xslt`
  needs `[package.metadata.docs.rs] features = ["xslt"]` to be documented);
- `cargo owner --list CRATE`.

A recent cargo can also publish the whole workspace in dependency order in one
command (`cargo publish --workspace`); this runbook goes crate by crate so that
each step is checked before the next is irreversible.

## 4. At the end: install from crates.io on a clean account

```sh
export CARGO_HOME="$(mktemp -d)"      # no cache, no credentials, no config
cargo install weft-xml
"$CARGO_HOME/bin/weft" --version                    # weft 0.1.0 (weft-xml)
"$CARGO_HOME/bin/weft" xpath '(1 to 3) ! (. * 2)'   # 2 4 6
```

## What cannot be undone

- A published version is immutable: the same version number can never be
  published again with other contents, and its `.crate` stays downloadable.
- A version can only be YANKED (`cargo yank --version 0.1.0 CRATE`; undone with
  `cargo yank --undo --version 0.1.0 CRATE`): new dependents can no longer
  select it, existing lock files still fetch it. crates.io deletes a crate
  only under its narrow policy (recently published, nothing depending on
  it); treat every publish as permanent.
- The name is yours once published, under the owners of step 1.

## The alternative: trusted publishing from GitHub Actions

Instead of a token on a machine, crates.io's Trusted Publishing lets a GitHub
Actions workflow in the public repository publish: on each crate's crates.io
settings page (Trusted Publishing) add the repository's owner and name, the
workflow's file name and, optionally, a GitHub environment; the workflow
exchanges its OIDC identity for a short-lived publish token
(`rust-lang/crates-io-auth-action`) and runs `cargo publish`. A crate must
already exist before it can be configured, so the first version of each crate
is published with a token (section 3) and later versions from the workflow.
Protect the environment with required reviewers so a publish still waits for
you; no long-lived token is then stored anywhere.
