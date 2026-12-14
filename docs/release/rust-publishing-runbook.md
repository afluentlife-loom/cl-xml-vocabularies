# Publishing the Rust port's crates — a runbook for David

A tool for David (decisions of 2026-11-29 and 2026-12-03; internal record of 2026-11-29, internal record of 2026-12-03). No worker
runs any publishing step of it: the crates.io account, `cargo login`, its
token and every publish are David's (decisions of 2026-11-29, 2026-12-03). It names no token
and holds no credential.

**Done for 0.2.1 (2026-12-03, decision of 2026-12-03):** all eleven crates were
published from the Apple M5 Max machine with David's stored login, by his word, in the order
below; crates.io's new-crate limit let five through at once and then one about
every ten minutes, waited out by its retry-after. `cargo install --locked
weft-xml` in a cargo home with no credentials installs `weft 0.2.1`. A later
version follows the same steps; only a NEW crate's first publish meets that
limit.

The crates are the Rust port's (rust-xml-vocabularies) at version 0.2.1 as
internal record of 2026-12-03 left them: eleven publishable crates named under the one prefix
`weft` (decision of 2026-11-29; `[workspace.metadata.crate-names]` in the port's
`Cargo.toml`), each with `repository` inherited from the one setting in
`[workspace.package]` (the port's public repository, beside the engine's
under the same home), a description
for a stranger, keywords, honest categories, `LICENSE` and `NOTICE` (and
`LICENSE-UNICODE` where it ships Unicode data), an include list that ships
`src/` and the licence files only (weft-xml also its examples), and every
path dependency versioned. uniffi-bindgen and the 66 generated stylesheet
crates are `publish = false`; no published crate depends on them.

On 2026-12-03 (internal record of 2026-12-03, read-only) every name below was free on crates.io
and `weft` was taken by someone else; the command's crate is `weft-xml`, its
binary `weft` (decision of 2026-11-29), so that does not matter.

## 0. Pre-flight, in a clean checkout of the port's main

```sh
python3 -I tools/crate-names.py check        # every name is weft-…
python3 -I tools/readme-numbers.py check     # the README's numbers are the floors'
tools/green.sh                               # every member, every feature set
tools/fresh-snapshot.sh HEAD "$(mktemp -d)/snap"   # clean
tools/package-check.sh                       # package, scan, build each .crate alone
```

`tools/package-check.sh` ends `package-check: clean — 11 .crate files
packaged, scanned and built alone; nothing published`. It refuses any
`warning:` from `cargo package` but one kind, counted on its first line:
`warning: ignoring test X as tests/X.rs is not included in the published
package` (some 200: the tests, their data and the tooling stay in the
repository, by the include lists).

Then check the names again, read-only, just before publishing — a name taken
since is cheapest to meet before anything is published:

```sh
for n in weft-xdm-generated weft-svg-syntax weft-xdm weft-xquery-parser \
         weft-xslt-runner weft-xpath-ir weft-xpath-parse weft-xforms weft-xml \
         weft-xpath-ffi weft-xpointer; do
  printf '%-20s %s\n' $n "$(curl -s -o /dev/null -w '%{http_code}' \
    -A 'weft name check' https://crates.io/api/v1/crates/$n)"
done                                         # 404 = free; 200 = taken
```

## 1. The account

- The owner is your crates.io account (crates.io accounts are GitHub logins).
- A token from crates.io (Account Settings ▸ API Tokens), scoped to
  `publish-new` and `publish-update`, with an expiry; `cargo login` reads it
  from standard input and stores it in `CARGO_HOME/credentials.toml`. Never
  put it in a repository, a script or an environment file that is committed.

## 2. Publish — the checklist

Crates.io must already hold every crate a crate depends on (its
dev-dependencies included: weft-xpath-parse's tests use weft-xpath-ir), so
the order matters. This is the order cargo itself takes in the dry run
internal record of 2026-12-03 ran (`internal record of 2026-12-03`):

| order | crate | depends on (in the workspace) |
|---:|---|---|
| 1 | weft-svg-syntax | — |
| 2 | weft-xdm-generated | — |
| 3 | weft-xdm | weft-xdm-generated |
| 4 | weft-xquery-parser | weft-xdm |
| 5 | weft-xslt-runner | weft-xdm |
| 6 | weft-xpath-ir | weft-xdm, weft-xdm-generated, weft-xquery-parser |
| 7 | weft-xpath-parse | weft-xquery-parser (tests: weft-xpath-ir) |
| 8 | weft-xforms | weft-xdm, weft-xpath-ir, weft-xpath-parse |
| 9 | weft-xml | weft-xdm, weft-xpath-ir, weft-xpath-parse |
| 10 | weft-xpath-ffi | weft-xdm, weft-xpath-ir, weft-xpath-parse |
| 11 | weft-xpointer | weft-xdm, weft-xpath-ir, weft-xpath-parse |

### 2a. The dry run, all eleven in one command (uploads nothing)

```sh
P="-p weft-svg-syntax -p weft-xdm-generated -p weft-xdm -p weft-xquery-parser \
   -p weft-xslt-runner -p weft-xpath-ir -p weft-xpath-parse -p weft-xforms \
   -p weft-xml -p weft-xpath-ffi -p weft-xpointer"
cargo publish --dry-run $P
```

When it works it prints, for each crate in the order above, `Packaging`,
then `Verifying` (each built against a local registry of the others), then
`Uploading weft-… v0.2.1` followed by `warning: aborting upload due to dry
run`, and exits 0. A dry run of ONE crate alone (`cargo publish --dry-run -p
weft-xdm`) is refused with `no matching package named weft-xdm-generated
found` until the crates before it are on crates.io: only weft-svg-syntax and
weft-xdm-generated pass alone today.

### 2b. Publish (IRREVERSIBLE: each version exists for ever)

Either the same command without `--dry-run`, which publishes the eleven in
that order and waits for each to reach the index before the next:

```sh
cargo publish $P
```

or one crate at a time, in the order above, checking each before the next:

```sh
cargo publish -p weft-svg-syntax
cargo publish -p weft-xdm-generated
cargo publish -p weft-xdm
# … to weft-xpointer
```

Each publish that works prints:

```
   Packaging weft-xdm v0.2.1 (…/crates/xdm)
   Verifying weft-xdm v0.2.1 (…/crates/xdm)
   Uploading weft-xdm v0.2.1 (…/crates/xdm)
    Uploaded weft-xdm v0.2.1 to registry `crates-io`
note: waiting for `weft-xdm v0.2.1` to be available at registry `crates-io`.
You may press ctrl-c to skip waiting; the crate should be available shortly.
   Published weft-xdm v0.2.1 at registry `crates-io`
```

After each, check `https://crates.io/crates/CRATE` (version 0.2.1, the
description, licence MIT, the README, the repository link) and, a few
minutes later, `https://docs.rs/crate/CRATE/0.2.1` (the five crates with
`xslt` document it: `[package.metadata.docs.rs]`).

### If one fails

- **A name is taken** (crates.io refuses the upload: the name is in use, or
  you are not an owner of an existing crate of that name). Stop; nothing after it is
  published. The names are one setting, so the choices are: a different
  prefix for all eleven (`prefix` in `[workspace.metadata.crate-names]`,
  then `python3 -I tools/crate-names.py apply` and the checks of section 0 —
  only if nothing is published yet, since a published crate cannot be
  renamed); renaming that one crate (its `name`, and the `package =` of its
  row in `[workspace.dependencies]`; the Rust that uses it does not change);
  or asking the name's owner. A worker can prepare either rename; choosing
  is yours.
- **Some were published, then one failed** (network, a timeout, a refusal).
  The published ones stay. Publish the rest with the same command less the
  crates already up (`cargo publish -p …` for the remaining ones, in order);
  cargo refuses a version that already exists, so a repeat does no harm.
- **The dry run fails.** Nothing was uploaded. Run `tools/package-check.sh`;
  what it refuses is a change for the port's main, not for this runbook.
- **A mistake in a published version.** It cannot be replaced: publish
  0.2.1 with the repair. `cargo yank --version 0.2.1 CRATE` stops new
  dependents selecting it (existing lock files still fetch it); `cargo yank
  --undo` reverses that.

## 3. After publishing

- Apply README's crates.io lines, held until now (internal record of 2026-12-03): in the port,
  `git apply internal record of 2026-12-03`,
  `tools/green.sh` (the README's shape test), commit.
- Install from crates.io on a clean cargo home:

```sh
export CARGO_HOME="$(mktemp -d)"      # no cache, no credentials, no config
cargo install --locked weft-xml
"$CARGO_HOME/bin/weft" --version                    # weft 0.2.1 (weft-xml)
"$CARGO_HOME/bin/weft" xpath '(1 to 3) ! (. * 2)'   # 2 4 6
```

- `cargo owner --list CRATE` shows each crate's owners; `cargo owner --add
  github:ORG:TEAM CRATE` adds a team.

## The next release

`python3 -I tools/api-diff.py v0.2.1-COMMIT HEAD` lists the public items
added, removed or changed since (rustdoc's JSON on the stable toolchain;
README's Stability section says what 0.x promises). Under 0.x a minor version
(0.3.0) may break anything; the list is what its notes say it broke. Bump
`[workspace.package] version` and every `version` in
`[workspace.dependencies]` together, then sections 0 to 3 again.

## What cannot be undone

- A published version is immutable: the same version number can never be
  published again with other contents, and its `.crate` stays downloadable.
- A version can only be YANKED, never deleted (crates.io deletes a crate only
  under its narrow policy); treat every publish as permanent.
- The name is yours once published.

## The alternative: trusted publishing from GitHub Actions

Instead of a token on a machine, crates.io's Trusted Publishing lets a GitHub
Actions workflow in the public repository publish: on each crate's crates.io
settings page (Trusted Publishing) add the repository's owner and name, the
workflow's file name and, optionally, a GitHub environment; the workflow
exchanges its OIDC identity for a short-lived publish token
(`rust-lang/crates-io-auth-action`) and runs `cargo publish`. A crate must
already exist before it can be configured, so the first version of each crate
is published with a token (section 2) and later versions from the workflow.
Protect the environment with required reviewers so a publish still waits for
you; no long-lived token is then stored anywhere.
