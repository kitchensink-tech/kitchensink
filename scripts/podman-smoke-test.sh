#!/bin/bash
#
# Local smoke test of the kitchen-sink + oauth2-proxy image (deploy/podman):
# builds it, scaffolds a site into a local git repository, and runs the
# container twice against that repository on 127.0.0.1:
#   1. KS_AUTH=none, KS_TLS=none: the site is cloned and served, and the
#      refresh hook (ks-site-sync) serves a new commit without a restart;
#   2. KS_AUTH=oauth2-proxy (a made-up Google client), KS_TLS=none: pages
#      redirect to the sign-in, /api/oauth2/ reaches oauth2-proxy without the
#      check, and a forged X-Auth-Request-Email does not get through;
#   3. KS_AUTH=none with KS_GIT_PULL_INTERVAL: a new commit is pulled and
#      served by itself (also one that only deletes a page), a failed or
#      hanging fetch keeps serving the old checkout, and the container stops
#      at once.
# Nothing talks to Google or to an ACME server: the sign-in itself and the
# ACME path are not exercised here.
#
# Usage (from the repo root):
#   bash scripts/podman-smoke-test.sh
#
# $KS_IMAGE skips the build and tests that image instead. Outputs go to a
# temporary directory, removed on exit unless $KEEP_PODMAN_SMOKE_OUTPUT is set.
# Needs podman, git, curl and python3 (to pick free ports).

set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "${repo_root}"

for tool in podman git curl python3; do
  if ! command -v "${tool}" > /dev/null; then
    echo "podman-smoke-test: missing required tool: ${tool}" >&2
    exit 1
  fi
done

image="${KS_IMAGE:-localhost/kitchen-sink-oauth2:smoke}"
if [ -z "${KS_IMAGE:-}" ]; then
  echo "== build ${image}"
  podman build -t "${image}" -f deploy/podman/Containerfile .
fi

workdir="$(mktemp -d -t kitchen-sink-podman.XXXXXX)"
containers=()
cleanup() {
  for c in "${containers[@]+"${containers[@]}"}"; do
    podman rm -f "${c}" > /dev/null 2>&1 || true
  done
  if [ -z "${KEEP_PODMAN_SMOKE_OUTPUT:-}" ]; then
    # files written by the container's root belong to the user's subuids
    podman unshare rm -rf "${workdir}" 2> /dev/null || rm -rf "${workdir}"
  else
    echo "podman-smoke-test: keeping outputs in ${workdir}"
  fi
}
trap cleanup EXIT

failures=0
ok() { echo "  ok   $*"; }
fail() {
  echo "  FAIL $*"
  failures=$((failures + 1))
}

free_port() {
  python3 -c 'import socket; s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])'
}

# wait_up <container> <url>: waits until the container answers at all
wait_up() {
  local name=$1 url=$2
  for _ in $(seq 1 60); do
    if curl -s -o /dev/null --max-time 2 "${url}"; then return 0; fi
    if [ "$(podman inspect -f '{{.State.Running}}' "${name}" 2> /dev/null)" != true ]; then break; fi
    sleep 0.5
  done
  fail "${name} did not start, last lines of its log:"
  podman logs "${name}" 2>&1 | tail -n 20 | sed 's/^/    /'
  return 1
}

# The site: a fresh scaffold (kitchen-sink init from the image), committed to
# a local repository that the container clones over file://.
echo "== site repository"
mkdir -p "${workdir}/scaffold"
podman run --rm --user 0 --entrypoint kitchen-sink -v "${workdir}/scaffold:/w:Z" "${image}" \
  init --dir /w/site > /dev/null
site_repo="${workdir}/site.git"
mkdir -p "${site_repo}"
cp -r "${workdir}/scaffold/site/." "${site_repo}/"
git -C "${site_repo}" init --quiet --initial-branch main
git -C "${site_repo}" -c user.name=smoke -c user.email=smoke@example.invalid add -A
git -C "${site_repo}" -c user.name=smoke -c user.email=smoke@example.invalid commit --quiet -m "scaffold"
title="$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["title"])' "${site_repo}/src/kitchen-sink.json")"
ok "scaffolded and committed (title: ${title})"

# Common container settings: the repository mounted read-only, the site in
# src/. Its owner is not the container's user, so git needs a safe.directory
# exception, which it only takes from a global (or system) configuration.
printf '[safe]\n\tdirectory = *\n' > "${workdir}/gitconfig"
common=(--detach
  -v "${site_repo}:/repo:ro,Z"
  -v "${workdir}/gitconfig:/etc/smoke-gitconfig:ro,Z"
  -e GIT_CONFIG_GLOBAL=/etc/smoke-gitconfig
  -e KS_GIT_REPO=file:///repo -e KS_GIT_REF=main -e KS_SITE_SUBDIR=src
  -e KS_TLS=none)

# 1. no authentication
echo "== KS_AUTH=none"
port=$(free_port)
name="ks-smoke-open-$$"
containers+=("${name}")
podman run --name "${name}" "${common[@]}" -e KS_AUTH=none -p "127.0.0.1:${port}:8080" "${image}" > /dev/null
if wait_up "${name}" "http://127.0.0.1:${port}/"; then
  body="$(curl -s --max-time 10 "http://127.0.0.1:${port}/")"
  code="$(curl -s -o /dev/null -w '%{http_code}' --max-time 10 "http://127.0.0.1:${port}/")"
  if [ "${code}" = 200 ] && grep -qF "${title}" <<< "${body}"; then
    ok "GET / -> 200 with the site title"
  else
    fail "GET / -> ${code}, title found: $(grep -cF "${title}" <<< "${body}" || true)"
  fi

  # the refresh hook: a new commit, ks-site-sync in the running container, and
  # serve picks the change up by itself
  marker="refreshed-by-podman-smoke-$$"
  printf '\n%s\n' "${marker}" >> "${site_repo}/src/index.cmark"
  git -C "${site_repo}" -c user.name=smoke -c user.email=smoke@example.invalid commit --quiet -am "refresh"
  want="$(git -C "${site_repo}" rev-parse --short HEAD)"
  if podman exec "${name}" ks-site-sync > /dev/null 2>&1 \
     && [ "$(podman exec "${name}" git -C /srv/site rev-parse --short HEAD)" = "${want}" ]; then
    ok "ks-site-sync moved the checkout to ${want}"
  else
    fail "ks-site-sync did not move the checkout to ${want}"
  fi
  served=no
  for _ in $(seq 1 20); do
    if curl -s --max-time 10 "http://127.0.0.1:${port}/" | grep -qF "${marker}"; then served=yes; break; fi
    sleep 0.5
  done
  if [ "${served}" = yes ]; then
    ok "the new commit is served without a restart"
  else
    fail "the new commit is not served after ks-site-sync"
  fi
fi

# 2. oauth2-proxy with a made-up Google client
echo "== KS_AUTH=oauth2-proxy"
secrets="${workdir}/secrets"
mkdir -p "${secrets}"
printf 'not-a-real-secret' > "${secrets}/client-secret"
printf '%s' "0123456789abcdef0123456789abcdef" > "${secrets}/cookie-secret"
printf 'smoke-webhook-secret\n' > "${secrets}/github-webhook-secret"
chmod 644 "${secrets}"/*
port=$(free_port)
base="http://127.0.0.1:${port}"
name="ks-smoke-auth-$$"
containers+=("${name}")
podman run --name "${name}" "${common[@]}" -p "127.0.0.1:${port}:8080" \
  -e KS_AUTH=oauth2-proxy \
  -e KS_OAUTH2_CLIENT_ID=smoke.apps.googleusercontent.com \
  -e KS_OAUTH2_EMAIL_DOMAINS=example.com \
  -e KS_OAUTH2_REDIRECT_URL="${base}/api/oauth2/callback" \
  -v "${secrets}/client-secret:/run/secrets/ks-oauth2-client-secret:ro,Z" \
  -v "${secrets}/cookie-secret:/run/secrets/ks-oauth2-cookie-secret:ro,Z" \
  -v "${secrets}/github-webhook-secret:/run/secrets/ks-github-webhook-secret:ro,Z" \
  -e KS_REFRESH_DEBOUNCE=0 \
  "${image}" > /dev/null
if wait_up "${name}" "${base}/"; then
  # oauth2-proxy may come up a moment after kitchen-sink (503 until then)
  for _ in $(seq 1 20); do
    code="$(curl -s -o /dev/null -w '%{http_code}' --max-time 10 "${base}/")"
    [ "${code}" = 503 ] || break
    sleep 0.5
  done
  location="$(curl -s -o /dev/null -w '%{redirect_url}' --max-time 10 "${base}/")"
  if [ "${code}" = 302 ] && grep -q 'accounts.google.com' <<< "${location}"; then
    ok "GET / -> 302 to the Google sign-in"
  else
    fail "GET / -> ${code} (Location: ${location})"
  fi
  code="$(curl -s -o /dev/null -w '%{http_code}' --max-time 10 -H 'X-Auth-Request-Email: someone@example.com' "${base}/")"
  if [ "${code}" = 302 ]; then
    ok "a forged X-Auth-Request-Email does not get through"
  else
    fail "GET / with a forged X-Auth-Request-Email -> ${code}"
  fi
  headers="$(curl -s -D - -o /dev/null --max-time 10 "${base}/api/oauth2/start?rd=/")"
  if grep -qi '^location: https://accounts.google.com' <<< "${headers}" && grep -qi '^set-cookie: _oauth2_proxy_csrf' <<< "${headers}"; then
    ok "/api/oauth2/start reaches oauth2-proxy without the check"
  else
    fail "/api/oauth2/start did not reach oauth2-proxy:"
    sed 's/^/    /' <<< "${headers}"
  fi
  code="$(curl -s -o /dev/null -w '%{http_code}' --max-time 10 "${base}/api/oauth2evil")"
  if [ "${code}" = 302 ]; then
    ok "/api/oauth2evil is checked"
  else
    fail "/api/oauth2evil -> ${code}"
  fi

  # the refresh hook, as GitHub calls it: a signed push to main, past the
  # sign-in, reruns ks-site-sync; an unsigned one is refused
  hook="${base}/_kitchen-sink/refresh"
  printf '\nwebhook-%s\n' "$$" >> "${site_repo}/src/index.cmark"
  git -C "${site_repo}" -c user.name=smoke -c user.email=smoke@example.invalid commit --quiet -am "webhook"
  want="$(git -C "${site_repo}" rev-parse --short HEAD)"
  payload='{"ref":"refs/heads/main","deleted":false,"repository":{"default_branch":"main"}}'
  sig="$(python3 -c 'import hmac,hashlib,sys; print(hmac.new(sys.argv[1].encode(), sys.argv[2].encode(), hashlib.sha256).hexdigest())' smoke-webhook-secret "${payload}")"
  code="$(curl -s -o /dev/null -w '%{http_code}' --max-time 10 -X POST -H 'X-GitHub-Event: push' \
    -H 'Content-Type: application/json' --data-binary "${payload}" "${hook}")"
  if [ "${code}" = 401 ]; then
    ok "an unsigned push to the refresh hook is refused"
  else
    fail "an unsigned push to the refresh hook -> ${code}"
  fi
  code="$(curl -s -o /dev/null -w '%{http_code}' --max-time 10 -X POST -H 'X-GitHub-Event: push' \
    -H "X-Hub-Signature-256: sha256=${sig}" -H 'Content-Type: application/json' --data-binary "${payload}" "${hook}")"
  moved=no
  for _ in $(seq 1 30); do
    if [ "$(podman exec "${name}" git -C /srv/site rev-parse --short HEAD)" = "${want}" ]; then moved=yes; break; fi
    sleep 0.5
  done
  if [ "${code}" = 202 ] && [ "${moved}" = yes ]; then
    ok "a signed GitHub push -> 202, the checkout moved to ${want}"
  else
    fail "a signed GitHub push -> ${code}, checkout moved: ${moved}"
  fi
fi

# 3. the periodic pull
echo "== KS_GIT_PULL_INTERVAL"
for bad in 0 -5 1.5m 5x "5 m"; do
  code=0
  timeout 60 podman run --rm "${common[@]:1}" -e KS_AUTH=none -e KS_GIT_PULL_INTERVAL="${bad}" "${image}" > /dev/null 2>&1 || code=$?
  if [ "${code}" = 64 ]; then
    ok "KS_GIT_PULL_INTERVAL='${bad}' is refused at start"
  else
    fail "KS_GIT_PULL_INTERVAL='${bad}' -> exit ${code}, want 64"
  fi
done

# commit_site <message>: commits everything in the site's repository
commit_site() {
  git -C "${site_repo}" add -A
  git -C "${site_repo}" -c user.name=smoke -c user.email=smoke@example.invalid commit --quiet -m "$1"
}
# wait_for <tries> <command...>: retries every half second
wait_for() {
  local tries=$1
  shift
  for _ in $(seq 1 "${tries}"); do
    if "$@"; then return 0; fi
    sleep 0.5
  done
  return 1
}
in_logs() { grep -qF -- "$2" <<< "$(podman logs "$1" 2>&1)"; }
answers() { [ "$(curl -s -o /dev/null -w '%{http_code}' --max-time 10 "$1")" = "$2" ]; }

port=$(free_port)
name="ks-smoke-pull-$$"
containers+=("${name}")
podman run --name "${name}" "${common[@]}" -e KS_AUTH=none -e KS_GIT_PULL_INTERVAL=1 -e KS_GIT_FETCH_TIMEOUT=3 \
  -p "127.0.0.1:${port}:8080" "${image}" > /dev/null
if wait_up "${name}" "http://127.0.0.1:${port}/"; then
  marker="pulled-by-podman-smoke-$$"
  printf '\n%s\n' "${marker}" >> "${site_repo}/src/index.cmark"
  git -C "${site_repo}" -c user.name=smoke -c user.email=smoke@example.invalid commit --quiet -am "periodic"
  want="$(git -C "${site_repo}" rev-parse --short HEAD)"
  served=no
  logged=no
  for _ in $(seq 1 40); do
    [ "${served}" = yes ] || ! curl -s --max-time 10 "http://127.0.0.1:${port}/" | grep -qF "${marker}" || served=yes
    [ "${logged}" = yes ] || ! grep -qF -- "-> ${want}: periodic" <<< "$(podman logs "${name}" 2>&1)" || logged=yes
    if [ "${served}" = yes ] && [ "${logged}" = yes ]; then break; fi
    sleep 0.5
  done
  if [ "${served}" = yes ] && [ "${logged}" = yes ]; then
    ok "the new commit ${want} is pulled, logged and served by itself"
  else
    fail "the new commit ${want}: served ${served}, logged ${logged}, log lines:"
    podman logs "${name}" 2>&1 | grep ks-site-sync | tail -n 5 | sed 's/^/    /'
  fi

  # the repository goes away: the fetch fails, the old checkout is still served
  mv "${site_repo}/.git" "${site_repo}/.git.away"
  failed=no
  for _ in $(seq 1 20); do
    if grep -qF "failed, still at ${want}" <<< "$(podman logs "${name}" 2>&1)"; then failed=yes; break; fi
    sleep 0.5
  done
  sleep 1
  running="$(podman inspect -f '{{.State.Running}}' "${name}" 2> /dev/null || true)"
  if [ "${failed}" = yes ] && [ "${running}" = true ] \
     && curl -s --max-time 10 "http://127.0.0.1:${port}/" | grep -qF "${marker}"; then
    ok "a failed fetch is logged and ${want} is still served"
  else
    fail "a failed fetch: logged ${failed}, running ${running}"
  fi
  mv "${site_repo}/.git.away" "${site_repo}/.git"

  # pulls without a new commit leave the files alone (a generator's output)
  podman exec "${name}" touch /srv/site/src/generated.txt
  sleep 3
  if podman exec "${name}" test -e /srv/site/src/generated.txt; then
    ok "a pull without a new commit leaves the files alone"
  else
    fail "a pull without a new commit removed an untracked file"
  fi

  # a git lock left by a killed run does not block the next update, and a
  # commit that only deletes a page is served too
  podman exec "${name}" touch /srv/site/.git/index.lock
  page="http://127.0.0.1:${port}/raw/smoke-raw.txt"
  echo smoke > "${site_repo}/src/smoke-raw.txt"
  commit_site "add a file"
  if wait_for 40 answers "${page}" 200; then
    ok "a leftover git lock does not block the pull"
  else
    fail "the pull after a leftover git lock is not served"
  fi
  rm "${site_repo}/src/smoke-raw.txt"
  commit_site "delete a file"
  if wait_for 40 answers "${page}" 404; then
    ok "a commit that only deletes a file is served"
  else
    fail "a deleted file is still served"
  fi

  # a fetch that hangs is given up, and later pulls work again
  podman exec "${name}" git -C /srv/site config remote.origin.uploadpack 'sleep 300; git-upload-pack'
  if wait_for 40 in_logs "${name}" "not done after 3"; then
    ok "a hanging fetch is given up"
  else
    fail "a hanging fetch is not given up"
  fi
  podman exec "${name}" git -C /srv/site config --unset remote.origin.uploadpack
  printf '\nafter-the-hang\n' >> "${site_repo}/src/index.cmark"
  commit_site "after the hang"
  if wait_for 40 in_logs "${name}" ": after the hang"; then
    ok "pulls go on after a hanging fetch"
  else
    fail "no pull after a hanging fetch"
  fi

  # stopping during a (hanging) pull: at once, with status 0
  podman exec "${name}" git -C /srv/site config remote.origin.uploadpack 'sleep 300; git-upload-pack'
  sleep 2
  before="$(date +%s)"
  podman stop --time 20 "${name}" > /dev/null
  took=$(($(date +%s) - before))
  code="$(podman inspect -f '{{.State.ExitCode}}' "${name}")"
  if [ "${code}" = 0 ] && [ "${took}" -lt 10 ]; then
    ok "the container stops at once (${took}s, status 0)"
  else
    fail "stopping the container took ${took}s, status ${code}"
  fi
fi

if [ "${failures}" -ne 0 ]; then
  echo "podman-smoke-test: ${failures} failure(s)"
  exit 1
fi
echo "podman-smoke-test: all checks passed"
