# Deploying the manual (manual.cswine.cloud)

The manual is a static site built from this repo by `scripts/build-manual.sol`:
README and `docs/*.md` (pandoc), `man coscad` (mandoc), and the build-plan
companion site with renders under `/builds` (`coscad site`).

Build it locally with `sol scripts/build-manual.sol OUTDIR` from the checkout,
with a current `coscad` first on PATH (the builder stages the site beside OUTDIR
and swaps it in with two renames).

Build pages are cached in `OUTDIR-cache` (`MANUAL_CACHE` overrides it), one
entry per build keyed by a hash of its input files and the compiler. By default
the compiler is the `coscad` binary on PATH, byte for byte. The updater, which
has just installed it from its own checkout, sets `MANUAL_COMPILER=checkout`:
then it is the source a build page is made from (every module `Coscad.Site`
imports, the geometry kernel and the build settings), so a change to the stress
or gear commands keeps every plan. `sol scripts/build-manual.sol --key` prints
it. Delete the folder to force a full replan; `--force` on the updater rebuilds
the site but still reuses cached pages.

Builds that need planning run four at once (`MANUAL_JOBS` changes it), the one
that took longest last time first (`OUTDIR-cache/.seconds`).

**Serving machine** (mac mini, on the tailnet): a checkout at `~/srv/coscad`,
the compiler installed to `~/srv/bin`, the site at `~/srv/manual-www`, nginx
serving it on port 6210 (`manual-nginx-mini.conf`), and a launchd job
(`cloud.cswine.manual-update.plist`, kept in this folder) running
`sol scripts/manual-update.sol` in the checkout every 5 minutes: it fetches
`origin/main`, and when it moved, resets the checkout, rebuilds the compiler
(`cabal install`), and rebuilds the site. `sol scripts/manual-update.sol --force`
(run from `~/srv/coscad`, with the plist's PATH) rebuilds regardless.
Logs: `~/srv/logs/manual-update.log`.

**Host prerequisites** (Homebrew on the mini): `git-lfs` (print photos are LFS
objects; without it the checkout fails and the job never updates), pandoc,
GHC 9.8 with cabal from ghcup, and the FP-RISC 0.24.0 toolchain at
`~/.fpr/0.24.0` for `sol`. The geometry kernel is vendored and compiled by
`cabal build`, so it needs no CMake or pkg-config. The toolchain is
self-contained, so a copy of another Mac's `~/.fpr/0.24.0` works. Run `git lfs install` once. After changing
`cloud.cswine.manual-update.plist`, copy it to `~/Library/LaunchAgents/` and
reload it (`launchctl unload` then `launchctl load` on that path).

When the pinned FP-RISC release changes, the job, its checkout and `main` must
change together: each release refuses the other's scripts, `manual-update.sol`
included, so a job left on the wrong side cannot fetch its own fix.

1. Install the new release on the host, beside the old one.
2. Unload the job, then push the change to `main`.
3. On the host, in `~/srv/coscad`: `git fetch origin main` and
   `git reset --hard origin/main`. Copy the new plist to `~/Library/LaunchAgents/`.
4. Run `sol scripts/manual-update.sol --force` once with the new plist's PATH and
   SOL: the checkout already matches `main`, so the job alone would not rebuild.
5. Load the job.

**Public host** (Linode): nginx terminates TLS for manual.cswine.cloud and
proxies to the mini over Tailscale (`proxy_pass http://<the mini's tailnet address>:6210`).

Pushing to `main` updates https://manual.cswine.cloud within about five minutes plus
build time. With the build cache, a push that leaves the compiler and plan inputs
alone needs no replanning, and neither does a compiler change outside the planner
and geometry. A change to those replans everything: the 40 builds took 35 minutes
one at a time on a 10-core Mac, 12.7 four at once (1.6 GB) and 10.4 six at once
(2.4 GB), and 12 seconds with nothing to plan (2026-12-14). The two-tier shelf
alone takes ten, so more than six gains nothing. One at a time took the mini 43.
Build time (a minute or two for the compiler build and the native plan renders;
since 2026-10-29 the site needs no OpenSCAD or BOSL2, only pandoc and mandoc).
