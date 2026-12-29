#!/bin/bash
#
# Smoke test: runs `produce` on a freshly `init`-ed site and on website-src/,
# then checks that the main outputs exist and look sane.
#
# Usage (from the repo root):
#   bash scripts/smoke-test.sh
#
# The kitchen-sink binary is taken from $KITCHEN_SINK if set, otherwise built
# with cabal from hs/. Outputs go to a temporary directory, removed on exit
# unless $KEEP_SMOKE_OUTPUT is set.
#
# website-src/ has generator sections that call an LLM (agents-exe) and a
# running dev server (curl .../metrics); both commands are stubbed on PATH
# so the test needs no network. The other generators (jq, tree, git) and
# graphviz (dot) must be installed.

set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "${repo_root}"

for tool in jq tree git dot; do
  if ! command -v "${tool}" > /dev/null; then
    echo "smoke-test: missing required tool: ${tool}" >&2
    exit 1
  fi
done

if [ -z "${KITCHEN_SINK:-}" ]; then
  (cd hs && cabal build -v0 exe:kitchen-sink)
  KITCHEN_SINK="$(cd hs && cabal list-bin exe:kitchen-sink)"
fi

workdir="$(mktemp -d -t kitchen-sink-smoke.XXXXXX)"
if [ -z "${KEEP_SMOKE_OUTPUT:-}" ]; then
  trap 'rm -rf "${workdir}"' EXIT
else
  echo "smoke-test: keeping outputs in ${workdir}"
fi

stubs="${workdir}/stubs"
mkdir -p "${stubs}"
for cmd in agents-exe curl; do
  printf '#!/bin/sh\necho "%s stub (smoke test)"\n' "${cmd}" > "${stubs}/${cmd}"
  chmod +x "${stubs}/${cmd}"
done

failures=0

check_file() {
  if [ -s "$1" ]; then
    echo "  ok   ${1#"${workdir}/"}"
  else
    echo "  FAIL ${1#"${workdir}/"} is missing or empty"
    failures=$((failures + 1))
  fi
}

check_grep() {
  local pattern=$1 file=$2
  if grep -q -- "${pattern}" "${file}" 2> /dev/null; then
    echo "  ok   ${file#"${workdir}/"} contains ${pattern}"
  else
    echo "  FAIL ${file#"${workdir}/"} does not contain ${pattern}"
    failures=$((failures + 1))
  fi
}

check_no_grep() {
  local pattern=$1 file=$2
  if grep -q -- "${pattern}" "${file}" 2> /dev/null; then
    echo "  FAIL ${file#"${workdir}/"} contains ${pattern}:"
    grep -- "${pattern}" "${file}" | head -n 5 | sed 's/^/    /'
    failures=$((failures + 1))
  else
    echo "  ok   ${file#"${workdir}/"} has no ${pattern}"
  fi
}

check_json() {
  if jq -e "$1" "$2" > /dev/null 2>&1; then
    echo "  ok   ${2#"${workdir}/"} satisfies $1"
  else
    echo "  FAIL ${2#"${workdir}/"} does not satisfy $1"
    failures=$((failures + 1))
  fi
}

# check_graph <outDir>: every page, topic and hashtag of the site graph is a
# file of the output (sites without a basePath only).
check_graph() {
  local out=$1 graph=$1/json/topicsgraph.json urls url absent=""
  urls=$(jq -r '.nodes[][1] | select(.tag | IN("ArticleNode", "TopicNode", "HashTagNode")) | .contents[0]' "${graph}") || urls=""
  while IFS= read -r url; do
    [ -f "${out}${url}" ] || absent="${absent} ${url}"
  done <<< "${urls}"
  if [ -n "${urls}" ] && [ -z "${absent}" ]; then
    echo "  ok   ${graph#"${workdir}/"} only names pages that exist"
  else
    echo "  FAIL ${graph#"${workdir}/"} is empty or names pages that do not exist:${absent}"
    failures=$((failures + 1))
  fi
}

# produce <name> <srcDir> <outDir>: fails the whole test if produce fails.
produce() {
  local name=$1 src=$2 out=$3
  echo "== ${name}: produce"
  if ! PATH="${stubs}:${PATH}" "${KITCHEN_SINK}" produce --srcDir "${src}" --outDir "${out}" \
    > "${workdir}/${name}.log" 2>&1; then
    echo "  FAIL produce exited non-zero, last lines of ${name}.log:"
    tail -n 20 "${workdir}/${name}.log" | sed 's/^/    /'
    exit 1
  fi
}

# 0. `init` embeds hs/scaffolding/, a copy of scaffolding/ without its scripts
# (see scripts/import-scaffold.sh): the two must not drift apart.
echo "== scaffolding: hs/scaffolding is in sync"
if diff -rq -x '*.sh' scaffolding hs/scaffolding > "${workdir}/scaffolding.diff"; then
  echo "  ok   hs/scaffolding matches scaffolding/"
else
  echo "  FAIL hs/scaffolding differs from scaffolding/:"
  sed 's/^/    /' "${workdir}/scaffolding.diff"
  failures=$((failures + 1))
fi

# 1. A freshly bootstrapped site (the embedded scaffolding).
scaffold="${workdir}/scaffold"
"${KITCHEN_SINK}" init --dir "${scaffold}" > /dev/null
printf '<svg xmlns="http://www.w3.org/2000/svg"/>\n' > "${scaffold}/src/mark.svg"
produce scaffold "${scaffold}/src" "${scaffold}/www"
www="${scaffold}/www"
check_file "${www}/index.html"
check_file "${www}/first-article.html"
check_grep "<title>" "${www}/first-article.html"
check_grep "<entry" "${www}/atom.xml"
check_file "${www}/sitemap.txt"
check_json '.paths | length > 0' "${www}/json/paths.json"
check_file "${www}/topics/some-topic.html"
check_graph "${www}"
check_json '[.nodes[] | .[1].tag] | contains(["TopicNode", "HashTagNode"])' "${www}/json/topicsgraph.json"
# vector images are images too
check_file "${www}/images/mark.svg"
# the not-found layout: /404.html, noindex, kept out of the sitemap and of the listings
check_grep 'content="noindex, follow"' "${www}/404.html"
check_no_grep "404" "${www}/sitemap.txt"
check_no_grep "Page not found" "${www}/index.html"
# page metadata follows the layout: an article is an article, the home page a page of the site
check_grep 'property="og:type" content="article"' "${www}/first-article.html"
check_grep '"@type":"BlogPosting"' "${www}/first-article.html"
check_grep 'property="og:type" content="website"' "${www}/index.html"
check_no_grep 'BlogPosting' "${www}/index.html"
# no documentation page, hence no documentation search index
if [ -e "${www}/json/doc-search.json" ]; then
  echo "  FAIL scaffold has a json/doc-search.json without documentation pages"
  failures=$((failures + 1))
else
  echo "  ok   scaffold has no json/doc-search.json"
fi
# a freshly scaffolded site builds without warnings (unknown layouts, unreadable sections)
check_no_grep ": warning: " "${workdir}/scaffold.log"
# a site without a `homeLink` config renders the default "Home" link
check_grep 'class="home-link">Home</a>' "${www}/index.html"
# ... and no menu or footer
if grep -q 'site-menu\|site-footer' "${www}/index.html"; then
  echo "  FAIL scaffold index.html renders a menu or footer without configuration"
  failures=$((failures + 1))
else
  echo "  ok   scaffold index.html has no menu or footer"
fi

# 1b. The same scaffold with a `menu` in its kitchen-sink.json: the entries and
# their children show up in the header.
menusite="${workdir}/scaffold-menu"
cp -r "${scaffold}/src" "${menusite}"
jq '. + {menu: [{label: "Features", url: "/features.html"}, {label: "Sections", url: "/sections.html", children: [{label: "Templating", url: "/sections-templating.html"}]}]}' \
  "${scaffold}/src/kitchen-sink.json" > "${menusite}/kitchen-sink.json"
bash scaffolding/outputdir.sh "${workdir}/scaffold-menu-www" > /dev/null
produce scaffold-menu "${menusite}" "${workdir}/scaffold-menu-www"
check_grep '<ul class="site-menu"><li><a href="/features.html">Features</a>' "${workdir}/scaffold-menu-www/index.html"
check_grep '<ul class="site-submenu"><li><a href="/sections-templating.html">Templating</a>' "${workdir}/scaffold-menu-www/index.html"

# without `canonicalRoot`, `websiteNode` or `publisher`, the index keeps its
# /index.html URL and its single-node JSON-LD with a name-only publisher
check_grep 'rel="canonical" href="https://kitchensink.github.io/index.html"' "${www}/index.html"
check_grep '^https://kitchensink.github.io/index.html$' "${www}/sitemap.txt"
check_grep '"publisher":{"@type":"Organization","name":"Kitchen Sink Default Page"}' "${www}/index.html"
check_no_grep '@graph' "${www}/index.html"

# 1c. The same scaffold with the structured-data settings: canonical root,
# full publisher on every page, WebSite and Organization nodes on the index.
seosite="${workdir}/scaffold-seo"
cp -r "${scaffold}/src" "${seosite}"
jq '. + {canonicalRoot: true, websiteNode: true, publisher: {logo: "/images/mark.svg", legalName: "Example Inc.", email: "hello@example.com", sameAs: ["https://github.com/example"]}}' \
  "${scaffold}/src/kitchen-sink.json" > "${seosite}/kitchen-sink.json"
bash scaffolding/outputdir.sh "${workdir}/scaffold-seo-www" > /dev/null
produce scaffold-seo "${seosite}" "${workdir}/scaffold-seo-www"
seo="${workdir}/scaffold-seo-www"
check_grep 'rel="canonical" href="https://kitchensink.github.io/"' "${seo}/index.html"
check_grep 'property="og:url" content="https://kitchensink.github.io/"' "${seo}/index.html"
check_grep '^https://kitchensink.github.io/$' "${seo}/sitemap.txt"
check_no_grep '^https://kitchensink.github.io/index.html$' "${seo}/sitemap.txt"
check_grep 'rel="canonical" href="https://kitchensink.github.io/first-article.html"' "${seo}/first-article.html"
check_grep '"publisher":{"@id":"https://kitchensink.github.io/#organization","@type":"Organization","email":"hello@example.com","legalName":"Example Inc.","logo":"https://kitchensink.github.io/images/mark.svg","name":"Kitchen Sink Default Page","url":"https://kitchensink.github.io/"}' "${seo}/first-article.html"
check_no_grep 'sameAs' "${seo}/first-article.html"
check_no_grep '@graph' "${seo}/first-article.html"
check_grep '"@graph":\[' "${seo}/index.html"
check_grep '{"@id":"https://kitchensink.github.io/#website","@type":"WebSite","name":"Kitchen Sink Default Page","publisher":{"@id":"https://kitchensink.github.io/#organization"},"url":"https://kitchensink.github.io/"}' "${seo}/index.html"
check_grep '"sameAs":\["https://github.com/example"\]' "${seo}/index.html"
check_grep '"@type":"WebPage"' "${seo}/index.html"
check_no_grep '"url":"https://kitchensink.github.io/index.html"' "${seo}/index.html"

# 1a. The topics listing is the article whose layout is "topics", whatever its
# file is named.
renamed="${workdir}/renamed-topics"
"${KITCHEN_SINK}" init --dir "${renamed}" > /dev/null
mv "${renamed}/src/topics.cmark" "${renamed}/src/my-tags.cmark"
produce renamed-topics "${renamed}/src" "${renamed}/www"
check_file "${renamed}/www/topics/some-topic.html"

# The hashtag feeds follow the hashtags page: they do not need a topics page. A
# site with only a topics page has them too.
for missing in topics hashtags; do
  without="${workdir}/without-${missing}"
  "${KITCHEN_SINK}" init --dir "${without}" > /dev/null
  rm "${without}/src/${missing}.cmark"
  produce "without-${missing}" "${without}/src" "${without}/www"
  check_grep "<entry" "${without}/www/hashtags/super-hashtag.atom"
  check_graph "${without}/www"
done
check_file "${workdir}/without-topics/www/hashtags/super-hashtag.html"

# 1b. Problems in the sources are reported with their file: an unknown layout
# warns (and falls back to the default layout), a malformed generator section
# fails the command.
broken="${workdir}/broken"
cp -r "${scaffold}" "${broken}"
sed 's/"layout":"article"/"layout":"no-such-layout"/' "${broken}/src/first-article.cmark" > "${broken}/src/unknown-layout.cmark"
echo "== broken: unknown layout"
if PATH="${stubs}:${PATH}" "${KITCHEN_SINK}" produce --srcDir "${broken}/src" --outDir "${broken}/www" > "${workdir}/broken-layout.log" 2>&1; then
  check_grep "unknown-layout.cmark: warning: unknown layout" "${workdir}/broken-layout.log"
  check_file "${broken}/www/unknown-layout.html"
else
  echo "  FAIL an unknown layout must not fail produce, last lines:"
  tail -n 5 "${workdir}/broken-layout.log" | sed 's/^/    /'
  failures=$((failures + 1))
fi
rm "${broken}/src/unknown-layout.cmark"
printf '=base:build-info.json\n{"layout":"article"}\n\n=generator:cmd.json\n{"nope": true}\n' > "${broken}/src/broken-generator.cmark"
echo "== broken: malformed generator section"
if PATH="${stubs}:${PATH}" "${KITCHEN_SINK}" produce --srcDir "${broken}/src" --outDir "${broken}/www" > "${workdir}/broken-generator.log" 2>&1; then
  echo "  FAIL a malformed generator section must fail produce"
  failures=$((failures + 1))
else
  check_grep "broken-generator.cmark" "${workdir}/broken-generator.log"
fi

# A generator that runs and fails: by default it is reported, everything else
# is still produced and the command exits non-zero; --abortOnError stops at it.
rm "${broken}/src/broken-generator.cmark"
{ cat "${broken}/src/first-article.cmark"; printf '\n=generator:cmd.json\n{"cmd":"false","args":[],"target":"failing.txt"}\n'; } > "${broken}/src/failing-generator.cmark"
find "${broken}/www" -name '*.html' -delete
echo "== broken: generator that fails"
if PATH="${stubs}:${PATH}" "${KITCHEN_SINK}" produce --srcDir "${broken}/src" --outDir "${broken}/www" > "${workdir}/failing-generator.log" 2>&1; then
  echo "  FAIL a failing generator must make produce exit non-zero"
  failures=$((failures + 1))
else
  check_grep "1 target(s) failed to produce" "${workdir}/failing-generator.log"
  check_grep "failing.txt: error:" "${workdir}/failing-generator.log"
  check_file "${broken}/www/first-article.html"
fi
echo "== broken: generator that fails, --abortOnError"
if PATH="${stubs}:${PATH}" "${KITCHEN_SINK}" produce --abortOnError --srcDir "${broken}/src" --outDir "${broken}/www" > "${workdir}/failing-generator-abort.log" 2>&1; then
  echo "  FAIL --abortOnError with a failing generator must exit non-zero"
  failures=$((failures + 1))
else
  check_no_grep "target(s) failed to produce" "${workdir}/failing-generator-abort.log"
fi

# 1c. The dhall section format is gone: a .dhall section is a located error that
# points at tramaj sections.
dhallcase="${workdir}/dhall-section"
cp -r "${scaffold}" "${dhallcase}"
{ cat "${dhallcase}/src/first-article.cmark"; printf '\n=base:main-content.dhall\n"hello"\n'; } > "${dhallcase}/src/dhall-section.cmark"
echo "== dhall section is rejected"
if PATH="${stubs}:${PATH}" "${KITCHEN_SINK}" produce --srcDir "${dhallcase}/src" --outDir "${dhallcase}/www" > "${workdir}/dhall-section.log" 2>&1; then
  echo "  FAIL a .dhall section must fail produce"
  failures=$((failures + 1))
else
  check_grep "dhall-section.cmark: the dhall section format was removed" "${workdir}/dhall-section.log"
fi

# 1d. A dynamic page (route in build-info + a .sql dataset) is skipped
# entirely by `produce`: no static page, no leaked raw SQL, no warning. It has
# no static address either, so nothing may link to one, whatever would list an
# ordinary page: its topics, hashtags and glossary terms.
dyncase="${workdir}/dynamic-page"
cp -r "${scaffold}" "${dyncase}"
cat > "${dyncase}/src/user-profile.cmark" <<'CMARK'
=base:build-info.json
{"layout":"dynamic","route":"/users/:id"}

=base:preamble.json
{"author":"Smoke Test","title":"User profile"}

=base:topic.json
{"topics":["people","only-dynamic"],"keywords":[]}

=base:glossary.json
{"glossary":[{"term":"KS-DYNAMIC-TERM","definition":"defined by a dynamic page"}]}

=base:dataset.sql user
SELECT id, name FROM users WHERE id = :id

=base:dataset.json roles
{"note":"public json"}

=base:main-content.tramaj-doc
.div(.h1("User ", $ctx.request.params.id))

=base:main-content.cmark
#onlydynamictag
CMARK
# an ordinary page of the same topic, whose tramaj-doc is evaluated at load
# time: it stays listed, and in the feeds
cat > "${dyncase}/src/team.cmark" <<'CMARK'
=base:build-info.json
{"layout":"article"}

=base:preamble.json
{"author":"Smoke Test","title":"The team"}

=base:topic.json
{"topics":["people"],"keywords":[]}

=base:social.json
{}

=base:main-css.css
@import "/css/article.css";

=base:main-content.tramaj-doc
.div(.p("KS-STATIC ", "tramaj-doc"))
CMARK
# a page with "auth":"required" (KitchenSink.Engine.Auth) must be just as
# inert under `produce` as any other dynamic page -- auth is a serve-time
# concern, so `produce` must accept the field, skip the page, and never try
# to enforce or even parse credentials. Nothing else of that file may be
# written either (datasets, generated files, JSON and text renderings,
# listings), nor a configuration file that holds sign-in secrets.
cat > "${dyncase}/src/admin-profile.cmark" <<'CMARK'
=base:build-info.json
{"layout":"dynamic","route":"/admin/:id","auth":"required"}

=base:preamble.json
{"author":"Smoke Test","title":"Admin profile KS-PRIVATE"}

=base:topic.json
{"topics":["private-topic"],"keywords":[]}

=base:dataset.json ledger
{"note":"KS-PRIVATE json"}

=base:dataset.tramaj-json computed
{ format: "json", contents: {note: "KS-PRIVATE tramaj"} }

=generator:cmd.json
{"cmd":"echo","args":["KS-PRIVATE generated"],"target":"private.txt"}

=base:dataset.sql user
SELECT id, name FROM users WHERE id = :id AND :user_id IS NOT NULL

=base:main-content.tramaj-doc
.div(.h1("Admin ", $ctx.request.params.id), .p("user: ", $ctx.request.user))
CMARK
for config in production staging; do
  jq '. + {auth: {provider: {users: []}, cookieSecret: "KS-PRIVATE throwaway example"}}' \
    "${scaffold}/src/kitchen-sink.json" > "${dyncase}/src/${config}.json"
done
printf '{"fruit":"apple"}\n' > "${dyncase}/src/fruits.json"
rm -rf "${dyncase}/www"
bash scaffolding/outputdir.sh "${dyncase}/www" > /dev/null
echo "== dynamic page: produce skips it"
if PATH="${stubs}:${PATH}" "${KITCHEN_SINK}" produce --srcDir "${dyncase}/src" --ksFile "${dyncase}/src/production.json" --outDir "${dyncase}/www" > "${workdir}/dynamic-page.log" 2>&1; then
  if [ -e "${dyncase}/www/user-profile.html" ]; then
    echo "  FAIL produce must not render a dynamic page statically"
    failures=$((failures + 1))
  else
    echo "  ok   produce did not render user-profile.html"
  fi
  if [ -e "${dyncase}/www/admin-profile.html" ]; then
    echo "  FAIL produce must not render an auth-required dynamic page statically either"
    failures=$((failures + 1))
  else
    echo "  ok   produce did not render admin-profile.html (auth:required)"
  fi
  if find "${dyncase}/www" -name '*user-profile*sql*' | grep -q .; then
    echo "  FAIL produce must not publish a .sql dataset's raw source"
    failures=$((failures + 1))
  else
    echo "  ok   produce did not publish the .sql dataset as a raw file"
  fi
  linked=$(grep -rlE 'user-profile\.html|only-dynamic|onlydynamictag|KS-DYNAMIC-TERM' "${dyncase}/www" --exclude='user-profile.cmark.*' || true; \
    find "${dyncase}/www" -name '*only-dynamic*' -o -name '*onlydynamictag*')
  if [ -n "${linked}" ]; then
    echo "  FAIL produce lists a dynamic page, or links to a static page that does not exist, in:"
    sed 's/^/    /' <<< "${linked}"
    failures=$((failures + 1))
  else
    echo "  ok   produce lists the dynamic page nowhere"
  fi
  # ... while the ordinary page of the same topic is listed as before
  check_file "${dyncase}/www/raw/data/user-profile.cmark__roles2.json"
  check_grep 'KS-STATIC tramaj-doc' "${dyncase}/www/team.html"
  check_grep '<a href="/team.html">The team</a>' "${dyncase}/www/topics/people.html"
  check_grep '<a href="/team.html">The team</a>' "${dyncase}/www/index.html"
  check_grep 'KS-STATIC tramaj-doc' "${dyncase}/www/topics/people.atom"
  check_json '[.nodes[] | select(.[0] == "topic:people" or .[0] == "article:/team.html")] | length == 2' "${dyncase}/www/json/topicsgraph.json"
  leaked=$(grep -rlE 'KS-PRIVATE|admin-profile' "${dyncase}/www" || true; find "${dyncase}/www" -name '*admin-profile*')
  if [ -n "${leaked}" ]; then
    echo "  FAIL produce wrote something of the auth:required page or of a configuration file:"
    sed 's/^/    /' <<< "${leaked}"
    failures=$((failures + 1))
  else
    echo "  ok   produce wrote nothing of the auth:required page nor of the configuration files"
  fi
  check_file "${dyncase}/www/raw/fruits.json"
  # the only warning is about the configuration file that is not the one in use
  check_grep "staging.json: warning: not published" "${workdir}/dynamic-page.log"
  grep -v "staging.json: warning: " "${workdir}/dynamic-page.log" > "${workdir}/dynamic-page-rest.log"
  check_no_grep ": warning: " "${workdir}/dynamic-page-rest.log"
else
  echo "  FAIL produce must succeed with a dynamic page present, errors and last lines:"
  { grep ": error: " "${workdir}/dynamic-page.log" || true; tail -n 5 "${workdir}/dynamic-page.log"; } | sed 's/^/    /'
  failures=$((failures + 1))
fi

sed -i 's/"auth":"required"/"auth":"requierd"/' "${dyncase}/src/admin-profile.cmark"
echo "== dynamic page: an unknown auth value is rejected"
if PATH="${stubs}:${PATH}" "${KITCHEN_SINK}" produce --srcDir "${dyncase}/src" --outDir "${dyncase}/www" > "${workdir}/dynamic-auth-typo.log" 2>&1; then
  echo "  FAIL produce must reject an unknown auth value"
  failures=$((failures + 1))
else
  check_grep 'admin-profile.cmark: unknown "auth" value' "${workdir}/dynamic-auth-typo.log"
fi

# A route on a page with another layout or status is not an error. When the
# layout needs a tramaj section, left for request time, the page has no static
# address: it is left out like a dynamic one, with a warning, and with
# "auth":"required" nothing of it is written. Without such a section it is an
# ordinary page.
rm "${dyncase}/src/admin-profile.cmark" "${dyncase}/src/staging.json" "${dyncase}/src/production.json"
{
  sed '2s#.*#{"layout":"article","route":"/plain"}#; /tramaj-doc/,$d; s#The team#Plain page#' "${dyncase}/src/team.cmark"
  printf '=base:dataset.tramaj-json unused\n{ format: "json", contents: {} }\n\n'
  printf '=generator:cmd.tramaj-json\n{ format: "json", contents: {} }\n\n'
  printf '=generator:cmd.json\n{"cmd":"echo","args":["KS-PLAIN generated"],"target":"plain.txt"}\n\n'
  printf '=base:main-content.cmark\nKS-PLAIN #plaintag\n'
} > "${dyncase}/src/plain-route.cmark"
sed '2s#.*#{"layout":"article","route":"/people/:id","auth":"required"}#; s#=base:glossary.json#=base:dataset.json ledger\n{"note":"KS-PRIVATE"}\n\n=generator:cmd.json\n{"cmd":"echo","args":["KS-PRIVATE"],"target":"private.txt"}\n\n&#; s#User profile#KS-PRIVATE title#; s#only-dynamic#private-topic#' \
  "${dyncase}/src/user-profile.cmark" > "${dyncase}/src/private-route.cmark"
n=0
for buildinfo in '{"layout":"article","route":"/people/:id"}' '{"layout":"listing","route":"/people/:id"}' '{"layout":"dynamic","publicationStatus":"Archived","route":"/people/:id"}'; do
  n=$((n + 1))
  out="${workdir}/route-${n}"
  sed "2s#.*#${buildinfo}#; s#User profile#Routed#; s#only-dynamic#only-routed#; s#onlydynamictag#onlyroutedtag#; s#KS-DYNAMIC-TERM#KS-ROUTED-TERM#" \
    "${dyncase}/src/user-profile.cmark" > "${dyncase}/src/routed.cmark"
  bash scaffolding/outputdir.sh "${out}" > /dev/null
  produce "route-${n}" "${dyncase}/src" "${out}"
  check_grep 'routed.cmark: warning: this page has a "route"' "${workdir}/route-${n}.log"
  check_grep 'private-route.cmark: warning: this page has a "route"' "${workdir}/route-${n}.log"
  check_no_grep 'plain-route.cmark: warning: this page has a "route"' "${workdir}/route-${n}.log"
  listed=$(grep -rlE '/routed\.html|only-routed|onlyroutedtag|KS-ROUTED-TERM' "${out}" --exclude='routed.cmark.*' || true; \
    find "${out}" -name 'routed.html' -o -name '*only-routed*' -o -name '*onlyroutedtag*')
  leaked=$(grep -rlE 'KS-PRIVATE|private-route|private-topic' "${out}" || true; find "${out}" -name '*private*')
  if [ -n "${listed}${leaked}" ]; then
    echo "  FAIL a page left for request time is listed, or a protected one written, in:"
    printf '%s\n' "${listed}" "${leaked}" | sed 's/^/    /'
    failures=$((failures + 1))
  else
    echo "  ok   the routed page is listed nowhere, and nothing of the protected one is written"
  fi
  check_graph "${out}"
  check_grep 'KS-PLAIN' "${out}/plain-route.html"
  check_grep 'KS-PLAIN' "${out}/topics/people.atom"
  check_grep '/plain-route.html' "${out}/index.html"
  check_grep '/plain-route.html' "${out}/sitemap.txt"
  check_grep 'KS-PLAIN generated' "${out}/gen/out/plain-route.cmark__plain.txt"
done

# 2. The project website, which exercises most section types.
web="${workdir}/website"
bash scaffolding/outputdir.sh "${web}" > /dev/null
produce website website-src "${web}"
check_file "${web}/index.html"
check_grep "<title>The Kitchen Sink Blog Generator - Home</title>" "${web}/index.html"
# website-src configures `homeLink` with a label and an icon
check_grep 'class="home-link"><img src="/images/logo.png" alt>Home</a>' "${web}/index.html"
# website-src configures a `menu` (the sponsors page) and a `footer`
check_grep '<ul class="site-menu"><li><a href="/sponsors.html">Sponsors</a>' "${web}/index.html"
check_grep '<footer class="site-footer"><div class="footer-columns"><div class="footer-column"><h2>Docs</h2>' "${web}/index.html"
check_grep '<p class="footer-legal">Kitchen-Sink is open source.</p>' "${web}/features.html"
check_file "${web}/features.html"
check_file "${web}/sections-templating.html"
# callout bodies and faq answers are rendered as markdown
check_grep '<div class="callout-body"><p>.*<strong>markdown</strong>' "${web}/wishlist.html"
check_grep '<div class="faq-answer"><p>Yes, <em>answers</em>' "${web}/wishlist.html"
# externalLinks.noreferrer in build-info: external cmark links get rel=noreferrer,
# relative ones do not, and pages without the field are unchanged
check_grep '<a rel="noreferrer" href="https://www.w3.org/2005/10/howto-favicon">' "${web}/sections.html"
check_grep '<a href="/documentation-layout.html">' "${web}/sections.html"
check_no_grep 'rel="noreferrer" href="/' "${web}/sections.html"
check_no_grep 'rel="noreferrer"' "${web}/features.html"
# a corporate landing page is a page of the site, not a blog post
check_grep 'property="og:type" content="website"' "${web}/corporate-layout.html"
check_grep '"@type":"WebPage"' "${web}/corporate-layout.html"
# a chromeless-article page: an article's metadata, none of the site chrome
check_file "${web}/chromeless-article-layout.html"
check_grep 'property="og:type" content="article"' "${web}/chromeless-article-layout.html"
check_grep '"@type":"BlogPosting"' "${web}/chromeless-article-layout.html"
check_grep '"headline":"The chromeless-article layout"' "${web}/chromeless-article-layout.html"
check_grep '"datePublished":"2026-12-05T00:00:00Z"' "${web}/chromeless-article-layout.html"
check_grep '"author":{"@type":"Person","name":"Lucas DiCioccio"}' "${web}/chromeless-article-layout.html"
check_grep '<div id="listing" class="chromeless-article">' "${web}/chromeless-article-layout.html"
check_no_grep 'id="search-box"' "${web}/chromeless-article-layout.html"
check_no_grep '/js/search-box.js' "${web}/chromeless-article-layout.html"
check_no_grep 'paths.json' "${web}/chromeless-article-layout.html"
check_no_grep 'id="site-navigation"' "${web}/chromeless-article-layout.html"
check_no_grep 'class="site-footer"' "${web}/chromeless-article-layout.html"
check_file "${web}/404.html"
check_grep "<entry" "${web}/atom.xml"
check_grep "/index.html" "${web}/sitemap.txt"
check_json '.paths | length > 0' "${web}/json/paths.json"
check_json 'type == "object"' "${web}/json/topicsgraph.json"
check_graph "${web}"
# the documentation layout: a table of contents, and previous/next links between its pages
check_grep 'class="doc-toc"' "${web}/documentation-layout.html"
check_grep 'href="#using-the-layout"' "${web}/documentation-layout.html"
check_grep 'class="doc-next"' "${web}/documentation-layout.html"
check_grep 'class="doc-prev"' "${web}/documentation-ordering.html"
# ... the list of the documentation pages, by group, with the current one marked
check_grep '<p class="doc-nav-group">The documentation layout</p>' "${web}/documentation-layout.html"
check_grep '<p class="doc-nav-group">Writing pages</p>' "${web}/documentation-layout.html"
check_grep '<a href="/documentation-ordering.html" class="doc-nav-current" aria-current="page">' "${web}/documentation-ordering.html"
check_no_grep 'class="doc-nav"' "${web}/features.html"
# ... and a search box, with an index entry per heading of the documentation pages
check_grep 'id="doc-search" data-index="/json/doc-search.json"' "${web}/documentation-layout.html"
check_file "${web}/js/doc-search.js"
check_json 'map(select(.url == "/documentation-layout.html#using-the-layout" and .heading == "Using the layout" and (.text | contains("build-info")))) | length == 1' "${web}/json/doc-search.json"
check_json 'map(select(.heading == null)) | map(.url) == ["/getting-started.html", "/sections.html", "/sections-templating.html", "/other-formats.html", "/kitchen-sink-dot-json.html", "/layouts.html", "/corporate-components.html", "/documentation-layout.html", "/documentation-ordering.html", "/documentation-navigation.html", "/forward-auth.html", "/podman-image.html", "/dynamic-pages.html", "/engine.html", "/development.html", "/sponsors.html"]' "${web}/json/doc-search.json"
check_file "${web}/gen/out/index.cmark__gen-git-head-sha.txt"
# the output-directory listing does not need a website-www/ checkout (a fresh
# worktree has none): a missing directory is reported, not a failed target
check_json 'type == "array"' "${web}/gen/out/features.cmark__tree-site-output-cmark.json"
# the corporate layout: wide sections (hero, feature grid, pricing, CTA,
# testimonials), the site menu and footer, but no byline/date/topics/glossary.
# Every one of those sections is now rendered by the corporate.cmark-tramaj
# component library (see corporate-layout.cmark), not hand-written HTML.
check_file "${web}/corporate-layout.html"
check_grep 'class="hero"' "${web}/corporate-layout.html"
check_grep 'class="hero-actions"' "${web}/corporate-layout.html"
check_grep '<a class="button secondary" href="#contact">Talk to sales</a>' "${web}/corporate-layout.html"
check_grep 'class="feature-grid"' "${web}/corporate-layout.html"
check_grep 'class="feature-card"' "${web}/corporate-layout.html"
check_grep '<table class="pricing-table">' "${web}/corporate-layout.html"
check_grep '<div class="pricing-plan-name">Team</div>' "${web}/corporate-layout.html"
check_grep 'class="testimonial-strip"' "${web}/corporate-layout.html"
check_grep 'class="cta-banner" id="contact"' "${web}/corporate-layout.html"
check_grep '<footer class="site-footer">' "${web}/corporate-layout.html"
check_no_grep 'class="heading"' "${web}/corporate-layout.html"
check_no_grep 'class="topiclist"' "${web}/corporate-layout.html"

# the corporate components documentation page: a live example of each of the
# six library entries (hero, feature-grid, pricing-table, cta-banner,
# testimonial-strip, footer-columns), each imported from corporate.cmark-tramaj
check_file "${web}/corporate-components.html"
check_grep 'class="hero"' "${web}/corporate-components.html"
check_grep 'class="feature-card"' "${web}/corporate-components.html"
check_grep '<table class="pricing-table">' "${web}/corporate-components.html"
check_grep 'class="cta-banner"' "${web}/corporate-components.html"
check_grep 'class="testimonial-strip"' "${web}/corporate-components.html"
check_grep 'class="corp-footer-columns"' "${web}/corporate-components.html"
check_grep 'class="corp-footer-column"' "${web}/corporate-components.html"

# 3. The roast-me generator falls back to its committed saved result when agents-exe
# fails (rate limit, no network); its stub above succeeds, so use a failing one.
fb=website-scripts/with-fallback.sh
saved=website-scripts/fallbacks/philosophy.roast-me.txt
echo "== with-fallback.sh"
check_file "${saved}"
fbdir="${workdir}/fallback"
mkdir -p "${fbdir}"
if cmp -s <(bash "${fb}" "${saved}" false 2>/dev/null) "${saved}" && cmp -s <(bash "${fb}" "${saved}" true 2>/dev/null) "${saved}"; then
  echo "  ok   a failing or silent command prints the saved result"
else
  echo "  FAIL a failing or silent command must print the saved result"
  failures=$((failures + 1))
fi
if bash "${fb}" "${fbdir}/missing.txt" false > /dev/null 2>&1; then
  echo "  FAIL a failing command with no saved result must fail"
  failures=$((failures + 1))
else
  echo "  ok   a failing command with no saved result fails"
fi
printf 'old\n' > "${fbdir}/saved.txt"
if [ "$(bash "${fb}" "${fbdir}/saved.txt" echo fresh)" = fresh ] && [ "$(cat "${fbdir}/saved.txt")" = old ] \
  && [ "$(KS_SAVE_FALLBACK=1 bash "${fb}" "${fbdir}/saved.txt" echo fresh)" = fresh ] && [ "$(cat "${fbdir}/saved.txt")" = fresh ]; then
  echo "  ok   a working command wins; KS_SAVE_FALLBACK=1 refreshes the saved result"
else
  echo "  FAIL a working command must win and only KS_SAVE_FALLBACK=1 refreshes the saved result"
  failures=$((failures + 1))
fi
failing="${workdir}/stubs-failing"
mkdir -p "${failing}"
printf '#!/bin/sh\necho "agents-exe: HTTP 429" >&2\nexit 1\n' > "${failing}/agents-exe"
chmod +x "${failing}/agents-exe"
webfb="${workdir}/website-fallback"
bash scaffolding/outputdir.sh "${webfb}" > /dev/null
echo "== website: produce with a failing agents-exe"
if PATH="${failing}:${stubs}:${PATH}" "${KITCHEN_SINK}" produce --srcDir website-src --outDir "${webfb}" \
  > "${workdir}/website-fallback.log" 2>&1; then
  if cmp -s "${webfb}/gen/out/philosophy.cmark__roast-me" "${saved}"; then
    echo "  ok   gen/out/philosophy.cmark__roast-me is the saved result"
  else
    echo "  FAIL gen/out/philosophy.cmark__roast-me differs from the saved result"
    failures=$((failures + 1))
  fi
else
  echo "  FAIL produce must succeed with a failing agents-exe, last lines:"
  tail -n 10 "${workdir}/website-fallback.log" | sed 's/^/    /'
  failures=$((failures + 1))
fi

# 4. multisite reads its configuration as JSON (the Dhall format is gone).
echo "== multisite: JSON config"
ms="${workdir}/multisite"
mkdir -p "${ms}"
port=$(python3 -c 'import socket; s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])')
cat > "${ms}/sites.json" <<JSON
{ "services":
  [ { "domain": "localhost", "extraDomains": [], "tls": []
    , "site": { "tag": "KitchenSinkDirectorySource"
              , "contents": { "path": "${scaffold}/src"
                            , "metadata": { "title": "Multisite", "publishURL": "http://localhost" }
                            , "dhallRoot": null, "execRoot": null } }
    , "api": { "tag": "NoProxying" } } ]
, "fallback": { "tag": "FallbackWithOminousError" } }
JSON
"${KITCHEN_SINK}" multisite --configFile "${ms}/sites.json" --httpPort "${port}" > "${ms}/multisite.log" 2>&1 &
ms_pid=$!
served=no
for _ in $(seq 1 30); do
  if curl -sf -H "Host: localhost" "http://127.0.0.1:${port}/index.html" > "${ms}/index.html" 2>/dev/null; then served=yes; break; fi
  sleep 0.5
done
kill "${ms_pid}" 2> /dev/null || true
wait "${ms_pid}" 2> /dev/null || true
if [ "${served}" = yes ] && grep -q "<title>Multisite" "${ms}/index.html"; then
  echo "  ok   multisite serves a site from a JSON config"
else
  echo "  FAIL multisite did not serve the site from a JSON config, last lines:"
  tail -n 10 "${ms}/multisite.log" | sed 's/^/    /'
  failures=$((failures + 1))
fi
touch "${ms}/sites.dhall"
if "${KITCHEN_SINK}" multisite --configFile "${ms}/sites.dhall" --httpPort "${port}" > "${ms}/dhall.log" 2>&1; then
  echo "  FAIL a .dhall multisite config must be rejected"
  failures=$((failures + 1))
else
  check_grep "Dhall configuration files are no longer supported" "${ms}/dhall.log"
fi

if [ "${failures}" -ne 0 ]; then
  echo "smoke-test: ${failures} check(s) failed"
  exit 1
fi
echo "smoke-test: all checks passed"
