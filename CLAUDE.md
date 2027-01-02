# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

Kitchen-Sink is a static-site generator *and* a dev/serve HTTP daemon (plus API gateway / reverse proxy). Docs live at https://kitchensink-tech.github.io/. The `website-src/` directory is both the project's real website and the main end-to-end example of the input format.

```
hs/           Haskell sources (the whole tool: library + 2 executables)
purs/         PureScript frontend widgets (graphexplorer, search-box, kitchen-sink-compat)
scaffolding/  Templates + shell scripts to bootstrap a new site
website-src/  Kitchen-Sink sources for the project website (doubles as a fixture)
deploy/       Deployment recipes (podman/: kitchen-sink + oauth2-proxy image)
scripts/      Dev helpers (smoke test, scaffold checks, JS bundling), run from a terminal
```

## Build & run

All Haskell work happens in `hs/`. GHC 9.10.3 / cabal 3.12 (pinned via `with-compiler` in `cabal.project`); all dependencies (prodapi-*, purescript-bridge, prometheus-client, tramaj-hs) now come from Hackage, with PVP bounds in `kitchen-sink.cabal`. The library targets aeson 2.3, crypton 2.x (`Data.ByteArray` from `ram`, not `memory`), tls 2.4+ and tramaj-hs 0.5; with GHC 9.10.3 the build solves without any `allow-newer`.

GHC 9.14.2 works too: `cabal build -w ghc-9.14.2 --builddir=dist-newstyle/ghc-9.14` (with cabal 3.18; older ones compile the modules of a package one by one). `cabal.project` has `allow-newer: feed:base` for it, until a feed release or revision admits it (an index older than 2027-01-02 lacks the prodapi-web and tramaj-hs revisions it needs: run `cabal update`).

```bash
cd hs
cabal build              # library + kitchen-sink + kitchen-sink-purescript-bridge
cabal install            # puts `kitchen-sink` on PATH
cabal build lib:kitchen-sink   # library only (fastest feedback loop)
```

The library is compiled with `-Wall`, and `cabal.project` enables the `werror` flag (`-Werror`) for development: any warning is a build failure there. The flag is off by default so the Hackage release does not break on newer GHCs.

Running the tool (subcommands `init`, `produce`, `serve`, `newarticle`, `multisite`, `hashpassword`, all in `KitchenSink.Engine`; the main ones):

```bash
# one-shot build to a directory
kitchen-sink produce --srcDir website-src --outDir www

# dev server: filesystem watch, on-the-fly target production, /dev/* API
kitchen-sink serve --srcDir website-src --outDir www --servMode DEV --httpPort 7655

# production-ish serving of a single site
kitchen-sink serve --srcDir website-src --servMode SERVE --httpPort 7655

# many sites behind one daemon, configured in JSON (SNI + per-domain proxying)
kitchen-sink multisite --configFile sites.json --httpPort 80
```

Flags are derived by `optparse-generic` from the `Action` record fields in `KitchenSink/Engine.hs` — that file is the authority when a flag name in the website docs looks stale.

`--var name=value` injects variables available to tramaj sections.

`serve` also takes ACME flags (`--acmeDomain`, `--acmeContact`, `--acmeDirectory`, `--acmeStateDir`, `--acmeChallenge tls-alpn-01|http-01`; TLS-ALPN-01 by default, HTTP-01 answered by the HTTP server on port 80, `Engine.Acme`) and forward-auth flags (`--forwardAuthUrl`, `--forwardAuthHeader`, `--forwardAuthExempt <prefix>`; `Engine.ForwardAuth`), and a refresh hook (`--refreshCommand` with `--refreshTokenFile` and/or `--refreshGithubSecretFile`, plus `--refreshPath`, `--refreshGitRef`, `--refreshDebounce`; `Engine.RefreshHook`): a `POST` on `/_kitchen-sink/refresh`, answered before forward-auth, runs the command in the background. `multisite` takes the ACME account flags (including `--acmeChallenge`) and per-stanza `AcmeCertificate` / `forwardAuth` fields (with an optional `exemptPrefixes` list) instead.

Rebuilding the site the project serves as its own docs, from the repo root:

```bash
bash scaffolding/outputdir.sh www          # create the expected output tree
bash scaffolding/sourcedir.sh site-source  # scaffold a fresh source tree
bash scripts/test-scaffold.sh              # scaffold + serve (manual check in a browser)
bash scripts/smoke-test.sh                 # produce a fresh scaffold + website-src, check outputs
bash scripts/daemon-test.sh                # serve SERVE/DEV + multisite (TLS/SNI, /api proxy) on local ports, HTTP checks
bash scripts/podman-smoke-test.sh          # build the deploy/podman image, run it on a local site repo (with/without oauth2-proxy, periodic pull)
bash scripts/build-js-components.sh        # rebuild purs widgets into website-src/*.js
bash scripts/import-scaffold.sh            # copy website-src css/js back into scaffolding/
```

There is **no cabal test suite**. Verification is `cabal build` (warnings are errors), then `bash scripts/smoke-test.sh`, which runs `produce` on a freshly `init`-ed site and on `website-src/` in a temp dir and checks the main outputs (the LLM and dev-server generators in `website-src/` are stubbed; `KITCHEN_SINK=<binary>` skips the cabal build, `KEEP_SMOKE_OUTPUT=1` keeps the outputs). Changes to the serving path (`Serve`, `MultiSite`, `OnTheFly`, `Api`/`Handlers`) also run `bash scripts/daemon-test.sh`, which starts `serve` (SERVE and DEV) and `multisite` (two hosts with their own certificates, SNI, an `/api` proxy, the fallback), then both with stored ACME certificates and behind a stub forward-auth service, and `serve`'s refresh hook, and runs `scripts/daemon-check.sh` against each; `daemon-check.sh` only needs an address, so it also checks a remote deployment (e.g. one salmon provisioned). For HTML/CSS changes, also run `serve --servMode DEV` against `website-src/`.

## The source format

A page is a `.cmark`/`.md` file split into *sections*, each introduced by a header line `=<namespace>:<key>.<format>`:

```
=base:build-info.json      → chooses the layout, e.g. {"layout":"article","publicationStatus":"Public"}
=base:preamble.json        → author/title/date
=base:topic.json           → topics + keywords
=base:summary.cmark
=base:main-content.cmark
=base:main-css.css
=base:dataset.json my-name → named data cell, referenceable by later sections
=base:main-content.tramaj-json → tramaj expression → {format, contents}
=base:main-content.tramaj-doc  → tramaj document tree → HTML
=base:<name>.tramaj-lib        → tramaj library, only reachable through imports
=generator:cmd.json        → runs an external command, its stdout becomes an extra target
=ext:<key>.<fmt>           → layout-declared extension sections
```

Parsing lives in `Core/Section/Parser.hs` (megaparsec); the payload record types (`BuildInfoData`, `PreambleData`, `TopicData`, …) are in `Core/Section/Payloads.hs`. `Format` covers `cmark | json | css | csv | mustache | tramaj-json | tramaj-doc | tramaj-lib`; the tramaj formats are *evaluated at load time* (`Engine/SiteLoader.hs`) and rewritten into a concrete format, which is where `--var` and previously-declared datasets are threaded in.

tramaj is the section pre-processor; see `website-src/sections-templating.cmark`. The former Dhall format was removed: a `.dhall` section is rejected at load time with a located error (the `Dhall` `Format` constructor survives only to produce that error). A `tramaj-json` section answers with a `{format, contents}` value that says which concrete format (`json`/`cmark`/`html`) the section becomes; `SiteLoader.rewriteSection` is the shared tail that applies it, including registering a `=base:dataset.<fmt> name` cell generated that way. `tramaj-json`/`tramaj-doc` are backed by tramaj-hs (`Engine/Templating.hs`, from Hackage), respectively its expression mode (JSON out) and its document mode (a `Node` tree folded to HTML via lucid). `*.cmark-tramaj` files hold library-only `tramaj-lib` sections that seed a library table every article can import.

Everything else in a source directory is picked up by extension (`SiteLoader.loadSite`): `.jpg/.png`, `.css`, `.js`, `.html`, `.dot` (rendered via graphviz `dot`), `.webm/.mp4`, audio, `.pdf`, and raw `.txt/.csv/.json/.dhall`. `kitchen-sink.json` at the source root is the site config and is excluded from raw files.

## Architecture

The pipeline is `Site → [Target] → bytes`, and both `produce` and `serve` reuse it — the difference is only *when* a target is realized.

- **`Core/`** — format-agnostic machinery, parameterized over an extension type `ext`.
  - `Core.Section` — the section format above.
  - `Core.Access` — the `auth` key of build-info: the only place it is interpreted. `Layout.Blog.Targets.siteTargets` drops every article that requires a sign-in before building any target, `SiteLoader` refuses values it does not know, `Engine.Dynamic` asks for the sign-in.
  - `Core.Build.Site` — `Site ext`, a record of `Sourced` articles, images, css, js, …
  - `Core.Build.Target` — `Target ext a = { destination, productionRule, summary }`. A `ProductionRule` is one of `ProduceAssembler` (pure, in-memory rendering), `ProduceGenerator` (IO/subprocess, e.g. `execCmd` for graphviz), or `ProduceFileCopy`.
  - `Core.Assembler` — `Assembler ext a = Either (AssemblerError ext) a`, a pure monad for turning sections into HTML/text. `Core.Generator` is its impure counterpart.
- **`Layout/`** — decides *which* targets a site produces. `Layout.Base.Layout` is the interface (`siteTargets` + `extraSectiontypes`); `Layout.Blog` is the only implementation, pinning `ext ~ ()` (see `Layout/Blog/Extensions.hs`, which exists purely to hide the `ext` parameter). `Layout/Blog/Targets.hs` enumerates every output (articles, index, topic and hashtag listings, atom feed, sitemap, JSON metadata, images, generated dot images, plain-text renders). `Layout/Blog/Analyses/` computes derived data (word counts, site graph, glossary grouping, skyline, topic stats) that both the HTML and the JSON/API outputs consume. Article layout is selected by the `layout` string in `=base:build-info.json` — see `Layout/Blog/ArticleTypes.hs`.
- **`Engine/`** — the drivers.
  - `Engine.Runtime.Engine` is the four-function seam shared by every mode: `execLoadSite`, `execLoadMetaExtradata`, `evalTargets`, `execProduceTarget`. `Produce.run` just folds all targets through it; `Serve.run` builds the same `Engine` and hands it to a web app.
  - `Engine.Runtime.Runtime` adds dev-server concerns: fsnotify watch with debounce, a `BackgroundVal (Site ext)` that gets swapped on reload, a fan-out watch queue backing long-poll auto-reload, prometheus counters, and an optional proxy runtime.
  - `Engine.OnTheFly` serves a request by evaluating targets *for that request* and matching on `destinationUrl` — nothing is written to disk in serve mode. Rendered pages also match their URL without `.html` (`/foo` → `/foo.html`, the exact URL winning); raw copied `.html` files are not aliased.
  - `Engine.Api` / `Engine.Handlers` — servant API. `DevApi` adds `/dev/watch` and `/dev/targets` on top of the `/api` proxy and the raw on-the-fly handler. The former `commands` array (script buttons, `/dev/commands` + `/dev/command`) and `publishScript` key (`/dev/publish`) of `kitchen-sink.json` were removed, along with the `/dev/produce` and `/dev/reload` routes and the `add-dev-route.js` buttons; a config that still carries either key loads and the key is ignored.
  - `Engine.MultiSite` + `MultiSiteConfig` — JSON-configured multi-tenant serving with per-domain TLS/SNI and proxy directives. The stanzas are the Generic-derived aeson encodings of the `MultiSiteConfig` types: sum types are `{"tag": ..., "contents": ...}` objects (see the multisite check in `scripts/smoke-test.sh` for a minimal file). A `.dhall` config is rejected with a message.

The DEV vs SERVE distinction is a metadata swap, not a separate code path: `Serve.run` builds `prodengine`, then `devengine = prodengine { execLoadMetaExtradata = loadDevModeExtraData … }`, which injects `autoreload.js` / echarts into every page's headers.

## Haskell conventions

- `default-extensions: OverloadedStrings, TypeApplications, NoImplicitPrelude`, language `GHC2021`. Per-module extensions (notably `OverloadedRecordDot`, which is used heavily for config/record access) are declared with pragmas at the top of the file.
- `KitchenSink.Prelude` is a hand-curated re-export list replacing the standard Prelude. If you need a function it does not export (`error`, `Read`, `succ`, …) you must import it explicitly from its home module — that is why modules have imports like `import Prelude (Read, error)` or `import GHC.Err (error)`. Prefer adding the explicit import over widening `Prelude.hs`.
- Formatting is fourmolu-style: 4-space indent, leading commas, explicit export lists on `Core.*` modules.
- New library modules must be added to `exposed-modules` in `hs/kitchen-sink.cabal`.

## Note on the working tree

`hs/agents/`, `hs/tools/`, `hs/resources/*.db`, and `agents-exe.cfg.json` are untracked scratch config for an external agent runner (`agents-exe`) that is *not* part of this cabal project — ignore them when reasoning about the build. `.gitignore` already excludes `agent.json`, `agents-logfile`, and `website-www/` (a local checkout of the published output; publishing it is done by hand, outside this repo's scripts).
