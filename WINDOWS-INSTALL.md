# Installing cl-xml-vocabularies on Windows

<!-- made: ai-drafted -->

On Windows, cl-xml-vocabularies 0.3.0 is installed **from source**, as a git
clone, and run on **SBCL for Windows**: 2.6.9 on x86-64 PCs, 2.6.11 on ARM64
PCs (see the table in step 1). A prebuilt SBCL core or executable for
Windows is not offered yet.

What has been measured on Windows: the engine with the W3C test corpora
(QT3, QT4, XSLT 3.0, XSLT 4.0) and the engine's own test suites, run from
Lisp. On the same commit, no corpus case gives a different result on
Windows than on Linux. The differences that come from the platform are
listed [below](#what-differs-on-windows) and kept in
[`data/windows-platform-differences.sexp`](data/windows-platform-differences.sexp).

ARM64 PCs (Windows on Arm, for example Snapdragon laptops) were measured the
same way, once, on SBCL 2.6.11, at a commit shortly before this release:
every system loads, and no corpus case gives a different result than on
x86-64 Windows or on Linux. One engine test suite cannot finish there,
because of the SBCL difference listed under
[What differs on Windows](#what-differs-on-windows).

## You need

- **Windows 11** (the measurements used it; Windows 10 was not measured),
  on an x86-64 or an ARM64 PC. To see which you have,
  run `$env:PROCESSOR_ARCHITECTURE` in PowerShell: it prints `AMD64` or
  `ARM64`.
- **SBCL for Windows**, the version for your PC in step 1's table. 2.6.9 is
  the version the x86-64 measurements used, and the project's development
  version; 2.6.11 is the version the ARM64 measurement used. On x86-64,
  SBCL 2.5.11 to 2.6.11 all load the engine (see the README's
  [Dependencies](README.md#dependencies)).
- **Git for Windows**, to clone the repository and its six sibling
  libraries.
- **The time-zone pack**, `tz-pack-2026e.zip`, from the 0.3.0 release page.
  Windows has no system time-zone database. The release page gives the
  archive's SHA-256.
- **Optional: OpenSSL 3.** You need it only for the systems that load
  `cl+ssl` (step 7). The engine itself does not need it.

Nothing here needs administrator rights except the SBCL and Git installers:
SBCL's installer installs for all users, into `C:\Program Files\Steel Bank
Common Lisp\`, and Windows asks for an administrator's approval.

The commands below are for **PowerShell**. `%USERPROFILE%` is your home
folder, for example `C:\Users\you`.

## 1. Install SBCL

| Your PC | SBCL | Installer (`.msi`) |
|---|---|---|
| x86-64 (`AMD64`) | 2.6.9 | `sbcl-2.6.9-x86-64-windows-binary.msi` |
| ARM64 | 2.6.11 | `sbcl-2.6.11-arm64-windows-binary.msi` |

1. Take the installer for your PC. SBCL's download page
   (<https://www.sbcl.org/platform-table.html>) links only the newest
   release for each (2.6.11 when this page was written): on ARM64 that is
   the one to take. On x86-64, take 2.6.9 from SBCL's file list on
   SourceForge (<https://sourceforge.net/projects/sbcl/files/sbcl/2.6.9/>).
2. Run it and accept its defaults. The installer puts `sbcl` on `PATH`.
3. Open a **new** PowerShell window, so the new `PATH` applies, and check:

   ```powershell
   sbcl --version
   ```

   It should print the version from the table: `SBCL 2.6.9` or
   `SBCL 2.6.11`.

## 2. Install Git for Windows

Install Git for Windows from <https://git-scm.com/download/win>: the
**64-bit** setup on an x86-64 PC, the **ARM64** setup on an ARM64 PC. Its
defaults are fine; they put `git` on `PATH` (open a new PowerShell window
afterwards).

Clone this project and its siblings **without line-ending conversion**.
Some data files and test fixtures are compared byte for byte. Every
`git clone` below passes `-c core.autocrlf=false` for this reason.

## 3. Quicklisp, at the pinned dist

The engine is tested against Quicklisp's **2026-01-01** dist. A plain
install takes the newest dist instead, so name the pinned one:

```powershell
cd $env:USERPROFILE
curl.exe -O https://beta.quicklisp.org/quicklisp.lisp
sbcl --load quicklisp.lisp
```

At the SBCL prompt, type:

```lisp
(quicklisp-quickstart:install :dist-url "http://beta.quicklisp.org/dist/quicklisp/2026-01-01/distinfo.txt")
(ql:add-to-init-file)
```

`ql:add-to-init-file` asks you to press Enter. Then type `(exit)`.

Quicklisp is now in `%USERPROFILE%\quicklisp\`. If the `HOME` variable is
set (some shells set it), SBCL uses `HOME` as your home folder instead, and
Quicklisp goes there. Use that folder wherever this page says
`%USERPROFILE%`.

Do not run `(ql:update-dist "quicklisp")` or `(ql:update-all-dists)`: they
move Quicklisp off the pinned dist.

## 4. This repository and the six sibling libraries

All seven go in Quicklisp's `local-projects` folder. The first line asks
for this repository's address: paste the URL of the page you are reading.

```powershell
$repo = Read-Host "This repository's URL"
cd $env:USERPROFILE\quicklisp\local-projects
git clone -c core.autocrlf=false $repo cl-xml-vocabularies
```

The six siblings are `heddle`, `cl-xml-xmlns`, `cl-xmlns-svg`,
`cl-xmlns-mathml`, `cl-xmlns-xhtml5` and `cl-xmlns-xlink`. Their published
commits are listed in
[`data/published-siblings.txt`](data/published-siblings.txt). The address
they are cloned from is the `:homepage` in
[`cl-xml-vocabularies.asd`](cl-xml-vocabularies.asd). This loop clones each
one at its listed commit:

```powershell
$asd  = "cl-xml-vocabularies\cl-xml-vocabularies.asd"
$base = (Select-String -Path $asd -Pattern ':homepage "(.*)/cl-xml-vocabularies"').Matches[0].Groups[1].Value
Get-Content cl-xml-vocabularies\data\published-siblings.txt |
  Where-Object { $_ -and -not $_.StartsWith('#') } |
  ForEach-Object {
    $name, $commit = $_ -split ' '
    git clone -q -c core.autocrlf=false "$base/$name" $name
    git -C $name -c advice.detachedHead=false checkout -q $commit
    if ((git -C $name rev-parse HEAD) -ne $commit) { Write-Warning "$name is NOT at $commit" }
  }
```

The loop goes on past a failure: a `fatal:` line, or a warning that a
library is not at its commit, means that one needs attention before step 6.
If any of the six is already in `local-projects`, `git clone` refuses that
one and leaves it as it is. Move the old copy aside and run the loop again.

## 5. The time-zone pack

The pack is the pinned IANA tzdata release **2026e**, compiled to TZif
files: 600 files (the zones, `+VERSION` and the `PACK` manifest), about
0.7 MB. The archive `tz-pack-2026e.zip` holds one
folder, `tzdata-2026e\`.

**Default location (no setting needed).** Extract it so this folder exists:

```
%LOCALAPPDATA%\cl-xml-vocabularies\tz\tzdata-2026e\
```

That folder holds the files `+VERSION` and `PACK`, and zone files such as
`Europe\London`.

```powershell
$tz = "$env:LOCALAPPDATA\cl-xml-vocabularies\tz"
New-Item -ItemType Directory -Force $tz | Out-Null
Expand-Archive tz-pack-2026e.zip -DestinationPath $tz
Get-Content "$tz\tzdata-2026e\+VERSION"     # prints 2026e
```

The pack is the same on x86-64 and ARM64. To replace a pack you installed
before, delete `$tz\tzdata-2026e` first: `Expand-Archive` refuses to
overwrite its files, with one error per file.

**Another location.** Set `CL_XML_VOCABULARIES_TZ_PACKS` to the folder that
*contains* `tzdata-2026e\`, before SBCL starts. The engine reads this
variable when it loads.

```powershell
[Environment]::SetEnvironmentVariable("CL_XML_VOCABULARIES_TZ_PACKS", "D:\data\tz", "User")
```

The engine reads only `tzdata-2026e\`, the release it pins. An older pack
left beside it is ignored. Without a pack, named (IANA) time zones have no
database to read on Windows.

The pack is plain files. To build it yourself you need `zic`, so build it on
another host with [`tools/tz-pack.lisp`](tools/tz-pack.lisp)
(`tz-pack:build`) and copy it across. Only the `zic` named in
[`data/tz-pack.sexp`](data/tz-pack.sexp) (`:compiler`) writes the pinned
bytes: a pack built by another `zic` (macOS's, for one) is found by the
engine, but the digest check in step 6 answers `NIL` for it.

## 6. Load the engine

```powershell
sbcl --non-interactive --eval "(ql:quickload :cl-xml-vocabularies/impl)"
```

Quicklisp fetches the third-party libraries pinned in
[`data/quicklisp-pin.sexp`](data/quicklisp-pin.sexp). The first load
compiles the engine, and later loads read the compiled files. Measured
once, on an ARM64 virtual machine: the first load took about 2½ minutes,
downloads included.

Each load prints, twice, `WARNING: Lisp implementation doesn't use UTF-16,
but accepts surrogate code points.` and then `yes, using code points.` This
is the XML library `closure-common` checking SBCL, and is expected.

Try it at an SBCL prompt (`sbcl`):

```lisp
(ql:quickload :cl-xml-vocabularies/impl)

(cl-xml-vocabularies/xslt:transform-string
  "<xsl:stylesheet xmlns:xsl='http://www.w3.org/1999/XSL/Transform' version='3.0'>
     <xsl:template match='/'><out><xsl:value-of select='count(//i)'/></out></xsl:template>
   </xsl:stylesheet>"
  "<d><i/><i/></d>")
;; => "<?xml version=\"1.0\" encoding=\"UTF-8\"?><out>2</out>"
```

Check that the time-zone pack is found. This is an internal function (note
the two colons), kept for diagnosis:

```lisp
(cl-xml-vocabularies/eval::timezone-sources)
```

The list should include an entry with `:NAME :PACK`, `:FORM :TZIF` and
`:VERSION "2026e"`. (Its `:SYSTEM` entry names `/usr/share/zoneinfo/`, with
`:FORM NIL`: there is none on Windows, and it is not read.)

Without a pack, a function that reads the time-zone database stops with an
error that begins `[FODT0004] no time-zone database is available`. The
advice that message gives (`CL_XML_VOCABULARIES_TZDIR`,
`tools/corpus.sh fill`) is for a development checkout; on Windows, install
the pack as in step 5.

**Optional: verify the pack against its pinned digest.** Run this from the
repository folder (it loads two of the project's tool systems):

```lisp
(load "tools/tz-pack.lisp")
(tz-pack:verify (merge-pathnames "cl-xml-vocabularies/tz/tzdata-2026e/" (uiop:xdg-data-home)))
;; => T, NIL when the release, file count and tree digest match data/tz-pack.sexp
```

## 7. OpenSSL: only if you need it

The library `cl+ssl` opens OpenSSL's DLLs when it loads. These load it:

- `cl-xml-vocabularies-contrib/web`, when it starts its server (through
  clack's default Hunchentoot handler);
- in the test suites: the XForms tests, the `live-includes` suite's
  server, the QT4 extension pins that reach `cl+ssl`, and four dependent
  projects of the dependents smoke test.

On x86-64 Windows, `cl+ssl` looks for **`libcrypto-3-x64.dll`** and
**`libssl-3-x64.dll`** (OpenSSL 3) on `PATH`. This project does not ship
OpenSSL: take it from a distribution you trust, and keep it updated
yourself. Without it these systems do not load. The engine
(`cl-xml-vocabularies/impl`) is not affected.

**On ARM64 Windows**, `cl+ssl` does not know the ARM64 DLLs' names: without
help it looks only for `libeay32.dll`, and fails with `Unable to load any of
the alternatives: ("libeay32.dll")`. Name your ARM64 OpenSSL 3 DLLs before
anything loads `cl+ssl`, for example in `%USERPROFILE%\.sbclrc` after the
Quicklisp lines:

```
(ql:quickload :cl+ssl/config)
(cl+ssl/config:define-libcrypto-path "C:/path/to/libcrypto-3-arm64.dll")
(cl+ssl/config:define-libssl-path "C:/path/to/libssl-3-arm64.dll")
```

This has not been tried with an OpenSSL build on ARM64; only the failure
without one has been seen.

## What differs on Windows

Each of these comes from the platform: Windows lacks a facility, or answers
a question differently by design. Any other difference from Linux is a
defect, and we would like to hear about it.

- **Named time zones come from the pack** (step 5). Tests that plant a
  time-zone tree from the host's zoneinfo skip on Windows by name.
- **OpenSSL is yours to supply** (and on ARM64, to name: step 7).
- **No symbolic links.** SBCL for Windows has no `SB-POSIX:SYMLINK`, so
  `HOST:SYMLINK` signals a named refusal; tests that need a link skip by
  name.
- **Environment variables are matched by their exact name.**
  `fn:environment-variable` compares names exactly, and Windows lists the
  search path as `Path`, so `environment-variable('PATH')` is the empty
  sequence there. Windows also keeps no variable whose value is empty.
- **`*` cannot appear in a file name**, so a result or fixture written
  under such a name is never created.
- **A network path is refused.** A path naming a network location
  (`\\host\share`, `\\?\`, `\\.\`) is refused however it was written,
  unless the host's `*trust-local-files*` directory admits it.
- **POSIX facilities SBCL for Windows lacks** (file locking, `fsync`,
  `truncate`, `utimes`, symbolic links, local sockets, resource usage,
  `SIGCHLD`): the engine reads them only off Windows or by name, and the
  few harness tests that need them are named on the list.
- **One allocation ceiling**, measured on Linux, reads 0.1 MB over on
  Windows.
- **One test suite's intermittent failure is undetermined.** In the
  `streaming-memory` suite, the test child's read of a 20 MB fixture failed
  intermittently on Windows, with error code 4; run in-process, the suite
  passes at Linux's count. Its cause has not been found.
- **On ARM64 only**, after SBCL runs out of stack once (the engine reports
  `err:XPDY0130`, for example for a document nested tens of thousands of
  levels deep), SBCL 2.6.11 can stop responding later in the same process,
  without an error. After an `XPDY0130` on ARM64, restart SBCL.

The 0.3.0 release notes list these with the rest of what is known.

Paths and `file:` URIs follow one rule on every system. A drive path is
written as `file:///C:/…`, and `file:///C:/…`, `file://localhost/C:/…` and
the older `file:///C|/…` all read as `C:/…`.

## Not covered on Windows in this release

- A prebuilt core or executable (not offered yet).
- `tools/build-cli.sh` (the `cl-xslt` command-line binary),
  `tools/bootstrap.sh` and the other shell-script tools. They are POSIX
  shell scripts and were not part of the Windows measurement.
- The full release gate: its landing-time stage is driven by shell scripts.
- Clozure CL on Windows (not measured).

## Removing it

Delete `%USERPROFILE%\quicklisp\local-projects\cl-xml-vocabularies` and the
six sibling folders, and `%LOCALAPPDATA%\cl-xml-vocabularies\`. Delete
`CL_XML_VOCABULARIES_TZ_PACKS` if you set it. SBCL's compiled files are
under `%LOCALAPPDATA%\cache\common-lisp\`, one folder per SBCL version and
architecture (for example `sbcl-2.6.11-win-arm64`). Quicklisp is
`%USERPROFILE%\quicklisp\` and the lines step 3 added to
`%USERPROFILE%\.sbclrc`. Uninstall SBCL from Windows Settings.
