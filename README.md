Kitchen-Sink
============

<img src="website-src/logo.png" alt="The Kitchen-Sink mascot" width="320" align="right">

Kitchen-Sink is @lucasdicioccio's static-site generator.

**Live demo: [kitchensink-tech.github.io](https://kitchensink-tech.github.io/)** —
this whole site is built with Kitchen-Sink and doubles as the main example of
the input format. Also worth a look:
[the in-browser templating playground](https://lucasdicioccio.github.io/tramaj/playground.html)
(try the `tramaj` templating language without installing anything) and
[how Kitchen-Sink compares to other static-site generators](https://kitchensink-tech.github.io/comparison.html).

The main documentation is to be found on the [GitHub pages](https://kitchensink-tech.github.io/).

For a list of features: refer to [the feature list](https://kitchensink-tech.github.io/features.html).

For some historical context and overview: refer to a [series of article](https://dicioccio.fr/topics/web.html).

## directory organization

```
hs/           -- haskell source files
purs/         -- purescript source files
scaffolding/  -- helper scripts and data to scaffold a project
website-src/  -- the Kitchen-Sink source for the main website, which doubles as a real-world example
deploy/       -- deployment recipes (podman/: a container image with oauth2-proxy)
scripts/      -- test and development scripts
```

# usage

## requirements

- some Haskell installation with cabal (tested with GHC 9.10.3, the version pinned in `hs/cabal.project`, and GHC 9.14.2)
- (optional) graphviz for generating images from dot-sources

## build and install

```
cd hs
cabal build
cabal install
```

The [released versions](https://hackage.haskell.org/package/kitchen-sink) are on
Hackage: `cabal update && cabal install kitchen-sink`.

## minimal site setup

```
kitchen-sink init --dir myblog
cd myblog
kitchen-sink serve --srcDir src --outDir www --servMode DEV --httpPort 7655
```

`init` bootstraps `myblog/src` (site source) and `myblog/www` (output
skeleton) from built-in scaffolding, plus a `README.md` with pointers to
the [feature list](https://kitchensink-tech.github.io/features.html) and
the [section format](https://kitchensink-tech.github.io/sections.html).
Pass `--force` to overwrite an existing non-empty directory.

The underlying `scaffolding/outputdir.sh` and `scaffolding/sourcedir.sh`
scripts are still available for repo-checkout workflows (they only work
from the repo root, unlike `kitchen-sink init`).

## running the official site

We need not scaffold anything here, thus we can directly serve the site that is along the source code.

```
kitchen-sink serve --srcDir website-src/  --servMode DEV --httpPort 7655
```

Then navigate to http://localhost:7655/ you'll notice there are a few things to tune.
