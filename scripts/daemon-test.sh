#!/bin/bash
#
# Integration test of the daemon path: starts `serve --servMode SERVE`,
# `serve --servMode DEV` and `multisite` (two virtual hosts with their own TLS
# certificates, SNI, a fallback, and an /api reverse proxy), then serve and
# multisite with ACME certificates (stored, no ACME server), then serve and
# multisite behind a stub forward-auth service, then serve's refresh hook
# (bearer token and signed GitHub deliveries), then the sign-in of dynamic
# pages (serve --dynamic) and what of them stays private, on local ports,
# and runs scripts/daemon-check.sh against each of them. Where
# scripts/smoke-test.sh looks at the files `produce` writes, this looks at what
# the daemons answer over HTTP and HTTPS.
#
# Usage (from the repo root):
#   bash scripts/daemon-test.sh
#
# The kitchen-sink binary is taken from $KITCHEN_SINK if set, otherwise built
# with cabal from hs/. Everything (sites, certificates, logs) goes to a
# temporary directory, removed on exit unless $KEEP_DAEMON_OUTPUT is set.
# Needs openssl, curl, jq and python3 (for the proxied backend); nothing
# leaves 127.0.0.1.
#
# The same checks run against a remote deployment, e.g. a VM provisioned by a
# salmon graph:
#   bash scripts/daemon-check.sh --host example.com --title "My site" https://<vm-ip>

set -euo pipefail

repo_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "${repo_root}"

for tool in openssl curl jq python3; do
  if ! command -v "${tool}" > /dev/null; then
    echo "daemon-test: missing required tool: ${tool}" >&2
    exit 1
  fi
done

if [ -z "${KITCHEN_SINK:-}" ]; then
  (cd hs && cabal build -v0 exe:kitchen-sink)
  KITCHEN_SINK="$(cd hs && cabal list-bin exe:kitchen-sink)"
fi

workdir="$(mktemp -d -t kitchen-sink-daemon.XXXXXX)"
pids=()
cleanup() {
  for pid in "${pids[@]+"${pids[@]}"}"; do
    kill "${pid}" 2> /dev/null || true
    wait "${pid}" 2> /dev/null || true
  done
  if [ -z "${KEEP_DAEMON_OUTPUT:-}" ]; then
    rm -rf "${workdir}"
  else
    echo "daemon-test: keeping outputs in ${workdir}"
  fi
}
trap cleanup EXIT

check="${repo_root}/scripts/daemon-check.sh"
failures=0

free_port() {
  python3 -c 'import socket; s = socket.socket(); s.bind(("127.0.0.1", 0)); print(s.getsockname()[1])'
}

# start <name> <cmd...>: runs a daemon in the background, logging to <name>.log
start() {
  local name=$1
  shift
  "$@" > "${workdir}/${name}.log" 2>&1 &
  pids+=($!)
}

# wait_http <name> <url> [curl args...]: waits until the daemon answers at all
wait_http() {
  local name=$1 url=$2
  shift 2
  for _ in $(seq 1 60); do
    if curl -s -o /dev/null --max-time 2 "$@" "${url}" 2> /dev/null; then return 0; fi
    sleep 0.5
  done
  echo "  FAIL ${name} did not start, last lines of ${name}.log:"
  tail -n 20 "${workdir}/${name}.log" | sed 's/^/    /'
  failures=$((failures + 1))
  return 1
}

run_check() {
  if ! bash "${check}" "$@"; then
    failures=$((failures + 1))
  fi
}

# Two sites with different titles, so that a request routed to the wrong host
# shows.
echo "== sites"
for name in alpha beta; do
  "${KITCHEN_SINK}" init --dir "${workdir}/${name}" > /dev/null
  jq --arg t "Site ${name}" '.title = $t' "${workdir}/${name}/src/kitchen-sink.json" > "${workdir}/${name}/ks.json"
  mv "${workdir}/${name}/ks.json" "${workdir}/${name}/src/kitchen-sink.json"
done
echo "  ok   scaffolded alpha and beta"

# A private CA, a certificate per virtual host, and a default certificate for
# handshakes without a known SNI name.
echo "== certificates"
tls="${workdir}/tls"
mkdir -p "${tls}"
openssl req -x509 -newkey rsa:2048 -nodes -days 2 -subj "/CN=daemon-test CA" \
  -keyout "${tls}/ca.key" -out "${tls}/ca.pem" > /dev/null 2>&1
for name in alpha.test beta.test default.test; do
  openssl req -newkey rsa:2048 -nodes -subj "/CN=${name}" \
    -keyout "${tls}/${name}.key" -out "${tls}/${name}.csr" > /dev/null 2>&1
  printf 'subjectAltName=DNS:%s\n' "${name}" > "${tls}/${name}.ext"
  openssl x509 -req -in "${tls}/${name}.csr" -CA "${tls}/ca.pem" -CAkey "${tls}/ca.key" -CAcreateserial \
    -days 2 -extfile "${tls}/${name}.ext" -out "${tls}/${name}.pem" > /dev/null 2>&1
done
echo "  ok   CA, alpha.test, beta.test, default.test"

# 1. serve, SERVE mode, over HTTP and HTTPS.
echo "== serve --servMode SERVE"
http=$(free_port)
https=$(free_port)
start serve "${KITCHEN_SINK}" serve --srcDir "${workdir}/alpha/src" --servMode SERVE \
  --httpPort "${http}" --httpsPort "${https}" \
  --tlsCertFile "${tls}/alpha.test.pem" --tlsKeyFile "${tls}/alpha.test.key"
if wait_http serve "http://127.0.0.1:${http}/index.html"; then
  run_check --title "Site alpha" "http://127.0.0.1:${http}"
  run_check --title "Site alpha" --host alpha.test --cacert "${tls}/ca.pem" "https://127.0.0.1:${https}"
fi

# 2. serve, DEV mode: the /dev API and the auto-reload script.
echo "== serve --servMode DEV"
dev=$(free_port)
start dev "${KITCHEN_SINK}" serve --srcDir "${workdir}/beta/src" --outDir "${workdir}/beta/www" \
  --servMode DEV --httpPort "${dev}"
if wait_http dev "http://127.0.0.1:${dev}/index.html"; then
  run_check --mode dev --title "Site beta" "http://127.0.0.1:${dev}"
fi

# 3. multisite: two virtual hosts, each with its own certificate, alpha
# proxying /api/backend/ to a plain HTTP backend, and the default fallback for
# unknown hosts.
echo "== multisite"
backend=$(free_port)
mkdir -p "${workdir}/backend"
printf 'hello from the backend\n' > "${workdir}/backend/hello.txt"
start backend python3 -m http.server --bind 127.0.0.1 --directory "${workdir}/backend" "${backend}"
wait_http backend "http://127.0.0.1:${backend}/hello.txt" || true

site_stanza() {
  local name=$1 api=$2
  jq -n --arg d "${name}.test" --arg p "${workdir}/${name}/src" --arg t "Site ${name}" \
    --arg pem "${tls}/${name}.test.pem" --arg key "${tls}/${name}.test.key" --argjson api "${api}" \
    '{ domain: $d, extraDomains: []
     , tls: [{ sniDomains: null, certificate: { tag: "CertificateFileSource", contents: { pem: $pem, key: $key } } }]
     , site: { tag: "KitchenSinkDirectorySource"
             , contents: { path: $p, metadata: { title: $t, publishURL: ("https://" + $d) }, execRoot: null } }
     , api: $api }'
}
alpha_api=$(jq -n --argjson port "${backend}" \
  '{ tag: "SlashApiProxyList"
   , contents: [{ security: "UsePlainText", prefix: "/api/backend", rewrite: { tag: "DropPrefix" }
                , hostname: "127.0.0.1", portnum: $port }] }')
jq -n --argjson a "$(site_stanza alpha "${alpha_api}")" --argjson b "$(site_stanza beta '{"tag":"NoProxying"}')" \
  '{ services: [$a, $b], fallback: { tag: "FallbackWithOminousError" } }' > "${workdir}/sites.json"

ms_http=$(free_port)
ms_https=$(free_port)
start multisite "${KITCHEN_SINK}" multisite --configFile "${workdir}/sites.json" \
  --httpPort "${ms_http}" --httpsPort "${ms_https}" \
  --tlsCertFile "${tls}/default.test.pem" --tlsKeyFile "${tls}/default.test.key"
if wait_http multisite "http://127.0.0.1:${ms_http}/index.html"; then
  for scheme_port in "http ${ms_http}" "https ${ms_https}"; do
    read -r scheme port <<< "${scheme_port}"
    run_check --host alpha.test --cacert "${tls}/ca.pem" --title "Site alpha" \
      --api "backend/hello.txt=hello from the backend" "${scheme}://127.0.0.1:${port}"
    run_check --host beta.test --cacert "${tls}/ca.pem" --title "Site beta" "${scheme}://127.0.0.1:${port}"
  done
  run_check --host unknown.test --mode fallback "http://127.0.0.1:${ms_http}"
  # an unknown SNI name gets the default certificate, not one of the sites'
  subject=$(openssl s_client -connect "127.0.0.1:${ms_https}" -servername unknown.test < /dev/null 2> /dev/null \
    | openssl x509 -noout -subject 2> /dev/null || true)
  case "${subject}" in
    *default.test*) echo "  ok   unknown SNI name gets the default certificate" ;;
    *)
      echo "  FAIL unknown SNI name got: ${subject:-no certificate}"
      failures=$((failures + 1))
      ;;
  esac
fi

# 4. ACME (tls-alpn-01), without an ACME server: the certificate manager
# serves what a previous run stored (<acmeStateDir>/<domain>/{key,certificate}.pem),
# so the certificates of the private CA stand in for ACME ones, and the ACME
# directory points at a closed local port. What is checked: the flags, the
# HTTPS server presenting the managed certificates (serve, and multisite mixing
# file and ACME certificates), the acme-tls/1 protocol being taken over, and a
# domain the ACME server cannot be reached for not stopping the daemon. What
# is not: an actual ACME exchange (see the acme-not-a-joke test suites).
echo "== ACME (tls-alpn-01 and http-01, stored certificates)"
no_acme=$(free_port)
acme_state="${workdir}/acme-state"
for name in alpha.test beta.test; do
  mkdir -p "${acme_state}/${name}"
  cp "${tls}/${name}.key" "${acme_state}/${name}/key.pem"
  cp "${tls}/${name}.pem" "${acme_state}/${name}/certificate.pem"
done

acme_http=$(free_port)
acme_https=$(free_port)
start serve-acme "${KITCHEN_SINK}" serve --srcDir "${workdir}/alpha/src" --servMode SERVE \
  --httpPort "${acme_http}" --httpsPort "${acme_https}" \
  --acmeDomain alpha.test --acmeContact certmaster@alpha.test \
  --acmeDirectory "http://127.0.0.1:${no_acme}/" --acmeStateDir "${acme_state}"
if wait_http serve-acme "https://127.0.0.1:${acme_https}/index.html" --resolve "alpha.test:${acme_https}:127.0.0.1" -k; then
  run_check --title "Site alpha" --host alpha.test --cacert "${tls}/ca.pem" "https://127.0.0.1:${acme_https}"
  # a client asking for acme-tls/1 gets a challenge certificate or nothing,
  # never the site certificate: there is no pending challenge, so nothing
  subject=$(openssl s_client -connect "127.0.0.1:${acme_https}" -servername alpha.test -alpn acme-tls/1 < /dev/null 2> /dev/null \
    | openssl x509 -noout -subject 2> /dev/null || true)
  if [ -z "${subject}" ]; then
    echo "  ok   acme-tls/1 handshake without a pending challenge gets no certificate"
  else
    echo "  FAIL acme-tls/1 handshake got: ${subject}"
    failures=$((failures + 1))
  fi
fi
if ! grep -q "alpha.test: serving the stored certificate" "${workdir}/serve-acme.log"; then
  echo "  FAIL serve-acme did not load the stored certificate, last lines of serve-acme.log:"
  tail -n 20 "${workdir}/serve-acme.log" | sed 's/^/    /'
  failures=$((failures + 1))
fi

# --acmeDomain without --acmeDirectory is refused at startup
if "${KITCHEN_SINK}" serve --srcDir "${workdir}/alpha/src" --servMode SERVE \
  --httpsPort "$(free_port)" --acmeDomain alpha.test > "${workdir}/acme-nodir.log" 2>&1; then
  echo "  FAIL --acmeDomain without --acmeDirectory was accepted"
  failures=$((failures + 1))
elif grep -q "acmeDirectory" "${workdir}/acme-nodir.log"; then
  echo "  ok   --acmeDomain without --acmeDirectory is refused"
else
  echo "  FAIL --acmeDomain without --acmeDirectory: unexpected output"
  sed 's/^/    /' "${workdir}/acme-nodir.log"
  failures=$((failures + 1))
fi

# --acmeChallenge http-01: the same stored certificate on HTTPS, the HTTP
# server answers the site (and an unknown challenge token falls through to it),
# and the challenge type is reported. An unknown challenge type is refused.
acme01_http=$(free_port)
acme01_https=$(free_port)
start serve-acme-http01 "${KITCHEN_SINK}" serve --srcDir "${workdir}/alpha/src" --servMode SERVE \
  --httpPort "${acme01_http}" --httpsPort "${acme01_https}" \
  --acmeDomain alpha.test --acmeContact certmaster@alpha.test --acmeChallenge http-01 \
  --acmeDirectory "http://127.0.0.1:${no_acme}/" --acmeStateDir "${acme_state}"
if wait_http serve-acme-http01 "http://127.0.0.1:${acme01_http}/index.html"; then
  run_check --title "Site alpha" --host alpha.test --cacert "${tls}/ca.pem" "https://127.0.0.1:${acme01_https}"
  run_check --title "Site alpha" "http://127.0.0.1:${acme01_http}"
  code=$(curl -s -o /dev/null -w '%{http_code}' "http://127.0.0.1:${acme01_http}/.well-known/acme-challenge/no-such-token")
  if [ "${code}" = "404" ]; then
    echo "  ok   http-01: an unknown challenge token falls through to the site (404)"
  else
    echo "  FAIL http-01: an unknown challenge token got HTTP ${code}"
    failures=$((failures + 1))
  fi
  if grep -q "managing certificates for alpha.test (http-01)" "${workdir}/serve-acme-http01.log"; then
    echo "  ok   http-01 challenge type reported"
  else
    echo "  FAIL http-01 challenge type not reported, last lines of serve-acme-http01.log:"
    tail -n 20 "${workdir}/serve-acme-http01.log" | sed 's/^/    /'
    failures=$((failures + 1))
  fi
fi
if "${KITCHEN_SINK}" serve --srcDir "${workdir}/alpha/src" --servMode SERVE \
  --httpsPort "$(free_port)" --acmeDomain alpha.test --acmeDirectory letsencrypt-staging \
  --acmeChallenge dns-01 > "${workdir}/acme-badchallenge.log" 2>&1; then
  echo "  FAIL --acmeChallenge dns-01 was accepted"
  failures=$((failures + 1))
elif grep -q "unknown ACME challenge" "${workdir}/acme-badchallenge.log"; then
  echo "  ok   an unknown --acmeChallenge is refused"
else
  echo "  FAIL --acmeChallenge dns-01: unexpected output"
  sed 's/^/    /' "${workdir}/acme-badchallenge.log"
  failures=$((failures + 1))
fi

# multisite: alpha keeps its certificate files, beta's certificate comes from
# ACME, and gamma.test (ACME, nothing stored, ACME server unreachable) has no
# certificate yet: the daemon keeps serving the other two.
acme_stanza() {
  jq --argjson tls "$1" '.tls = [$tls]'
}
ms_acme_beta=$(site_stanza beta '{"tag":"NoProxying"}' | acme_stanza '{"sniDomains":["beta.test","gamma.test"],"certificate":{"tag":"AcmeCertificate"}}')
jq -n --argjson a "$(site_stanza alpha '{"tag":"NoProxying"}')" --argjson b "${ms_acme_beta}" \
  '{ services: [$a, $b], fallback: { tag: "FallbackWithOminousError" } }' > "${workdir}/sites-acme.json"
ms_acme_http=$(free_port)
ms_acme_https=$(free_port)
start multisite-acme "${KITCHEN_SINK}" multisite --configFile "${workdir}/sites-acme.json" \
  --httpPort "${ms_acme_http}" --httpsPort "${ms_acme_https}" \
  --acmeContact certmaster@beta.test \
  --acmeDirectory "http://127.0.0.1:${no_acme}/" --acmeStateDir "${acme_state}"
if wait_http multisite-acme "http://127.0.0.1:${ms_acme_http}/index.html"; then
  run_check --host alpha.test --cacert "${tls}/ca.pem" --title "Site alpha" "https://127.0.0.1:${ms_acme_https}"
  run_check --host beta.test --cacert "${tls}/ca.pem" --title "Site beta" "https://127.0.0.1:${ms_acme_https}"
  for _ in $(seq 1 60); do
    if grep -q "gamma.test: no certificate" "${workdir}/multisite-acme.log"; then break; fi
    sleep 0.5
  done
  if grep -q "gamma.test: no certificate" "${workdir}/multisite-acme.log"; then
    echo "  ok   an unreachable ACME server is reported and retried, not fatal"
    run_check --host beta.test --cacert "${tls}/ca.pem" --title "Site beta" "https://127.0.0.1:${ms_acme_https}"
  else
    echo "  FAIL no ACME failure reported for gamma.test, last lines of multisite-acme.log:"
    tail -n 20 "${workdir}/multisite-acme.log" | sed 's/^/    /'
    failures=$((failures + 1))
  fi
fi

# 5. forward-auth: a stub auth service lets a request through when it carries
# the cookie session=ok, and otherwise answers a 302 to a login page (with a
# Set-Cookie and a body, which must reach the client as is). An auth URL on a
# closed port must fail closed with a 503. Covered for serve (SERVE and DEV)
# and for multisite (per-site forwardAuth field). The stub logs every check
# it answers, and also plays oauth2-proxy's own routes under /api/oauth2/,
# which are exempt from the check (--forwardAuthExempt / exemptPrefixes):
# such a request must be served without an auth call, while /api/oauth2evil,
# dot segments and encoded slashes must still be checked.
echo "== forward-auth"
auth=$(free_port)
no_auth=$(free_port)
cat > "${workdir}/auth-stub.py" << 'EOF_STUB'
import sys
from http.server import BaseHTTPRequestHandler, HTTPServer

class Handler(BaseHTTPRequestHandler):
    def do_GET(self):
        method = self.headers.get("X-Forwarded-Method")
        uri = self.headers.get("X-Forwarded-Uri")
        if self.path == "/ready":
            self.send_response(204); self.end_headers(); return
        if self.path.startswith("/api/oauth2/"):
            body = ("oauth2 sign-in user=%s\n" % self.headers.get("X-Forwarded-User", "")).encode()
            self.send_response(200)
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)
            return
        with open(sys.argv[2], "a") as log:
            log.write("%s\n" % uri)
        if not method or not uri:
            self.send_response(400); self.end_headers(); return
        if "session=ok" in (self.headers.get("Cookie") or ""):
            self.send_response(200)
            self.send_header("X-Forwarded-User", "alice")
            self.end_headers()
            return
        proto = self.headers.get("X-Forwarded-Proto", "")
        host = self.headers.get("X-Forwarded-Host", "")
        body = b"login required\n"
        self.send_response(302)
        self.send_header("Location", "http://idp.test/login?rd=%s://%s%s" % (proto, host, uri))
        self.send_header("Set-Cookie", "auth_state=pending; Path=/")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def log_message(self, *args):
        pass

HTTPServer(("127.0.0.1", int(sys.argv[1])), Handler).serve_forever()
EOF_STUB
auth_log="${workdir}/auth-calls.log"
touch "${auth_log}"
start auth-stub python3 "${workdir}/auth-stub.py" "${auth}" "${auth_log}"
wait_http auth-stub "http://127.0.0.1:${auth}/ready" || true

# fa_check <label> <url> [curl args...]: the allow, deny-with-redirect cases
fa_check() {
  local label=$1 url=$2
  shift 2
  local code headers body
  code=$(curl -s -o "${workdir}/fa-body" -w '%{http_code}' --max-time 10 -b "session=ok" "$@" "${url}/index.html" || true)
  if [ "${code}" = "200" ] && grep -q "<title>" "${workdir}/fa-body"; then
    echo "  ok   ${label}: allowed request gets the page"
  else
    echo "  FAIL ${label}: allowed request got ${code}"
    failures=$((failures + 1))
  fi
  headers="${workdir}/fa-headers"
  code=$(curl -s -D "${headers}" -o "${workdir}/fa-body" -w '%{http_code}' --max-time 10 "$@" "${url}/index.html" || true)
  body=$(cat "${workdir}/fa-body")
  if [ "${code}" = "302" ] \
    && grep -qi '^location: http://idp.test/login?rd=http://.*/index.html' "${headers}" \
    && grep -qi '^set-cookie: auth_state=pending' "${headers}" \
    && [ "${body}" = "login required" ]; then
    echo "  ok   ${label}: denied request gets the auth service's redirect, cookie and body"
  else
    echo "  FAIL ${label}: denied request got ${code}"
    sed 's/^/    /' "${headers}"
    failures=$((failures + 1))
  fi
}

# fa_down <label> <url> [curl args...]: an unreachable auth service gives a 503
fa_down() {
  local label=$1 url=$2
  shift 2
  local code
  code=$(curl -s -o "${workdir}/fa-body" -w '%{http_code}' --max-time 15 -b "session=ok" "$@" "${url}/index.html" || true)
  if [ "${code}" = "503" ] && ! grep -q "<title>" "${workdir}/fa-body"; then
    echo "  ok   ${label}: unreachable auth service fails closed (503)"
  else
    echo "  FAIL ${label}: unreachable auth service gave ${code}"
    failures=$((failures + 1))
  fi
}

# fa_exempt <label> <url> <proxied: yes|no> [curl args...]: /api/oauth2/ is
# exempt, at segment boundaries only, and never for dot segments or encoded
# slashes.
probe=0
fa_exempt() {
  local label=$1 url=$2 proxied=$3
  shift 3
  local code path
  probe=$((probe + 1))
  code=$(curl -s -o "${workdir}/fa-body" -w '%{http_code}' --max-time 10 -H "X-Forwarded-User: mallory" \
    "$@" "${url}/api/oauth2/start?probe=${probe}" || true)
  sleep 0.2
  if grep -q "probe=${probe}\$" "${auth_log}"; then
    echo "  FAIL ${label}: exempt path went through the auth service"
    failures=$((failures + 1))
  elif [ "${proxied}" = "yes" ]; then
    if [ "${code}" = "200" ] && [ "$(cat "${workdir}/fa-body")" = "oauth2 sign-in user=" ]; then
      echo "  ok   ${label}: exempt path proxied without the auth call, forged X-Forwarded-User dropped"
    else
      echo "  FAIL ${label}: exempt path got ${code}: $(head -c 200 "${workdir}/fa-body")"
      failures=$((failures + 1))
    fi
  elif [ "${code}" != "302" ] && [ "${code}" != "000" ]; then
    echo "  ok   ${label}: exempt path served without the auth call (${code})"
  else
    echo "  FAIL ${label}: exempt path got ${code}"
    failures=$((failures + 1))
  fi
  for path in "/api/oauth2evil" "/api/oauth2/../../index.html" "/api/oauth2/%2e%2e/%2e%2e/index.html" "/api%2Foauth2/start"; do
    code=$(curl -s --path-as-is -o /dev/null -w '%{http_code}' --max-time 10 "$@" "${url}${path}" || true)
    if [ "${code}" = "302" ]; then
      echo "  ok   ${label}: ${path} is still checked"
    else
      echo "  FAIL ${label}: ${path} got ${code}, expected the auth service's 302"
      failures=$((failures + 1))
    fi
  done
}

fa_http=$(free_port)
start serve-fa "${KITCHEN_SINK}" serve --srcDir "${workdir}/alpha/src" --servMode SERVE \
  --httpPort "${fa_http}" --forwardAuthUrl "http://127.0.0.1:${auth}/check" --forwardAuthHeader X-Forwarded-User \
  --forwardAuthExempt /api/oauth2/
if wait_http serve-fa "http://127.0.0.1:${fa_http}/index.html"; then
  fa_check "serve SERVE" "http://127.0.0.1:${fa_http}"
  fa_exempt "serve SERVE" "http://127.0.0.1:${fa_http}" no
fi

# exempting the root would turn the check off: refused at startup
if timeout 30 "${KITCHEN_SINK}" serve --srcDir "${workdir}/alpha/src" --servMode SERVE \
  --httpPort "$(free_port)" --forwardAuthUrl "http://127.0.0.1:${auth}/check" \
  --forwardAuthExempt / > "${workdir}/serve-fa-root.log" 2>&1; then
  echo "  FAIL serve SERVE: --forwardAuthExempt / was accepted"
  failures=$((failures + 1))
elif grep -q "invalid exempt prefix" "${workdir}/serve-fa-root.log"; then
  echo "  ok   serve SERVE: --forwardAuthExempt / is refused at startup"
else
  echo "  FAIL serve SERVE: --forwardAuthExempt / did not fail with the expected message"
  sed 's/^/    /' "${workdir}/serve-fa-root.log"
  failures=$((failures + 1))
fi

fa_dev=$(free_port)
start dev-fa "${KITCHEN_SINK}" serve --srcDir "${workdir}/beta/src" --outDir "${workdir}/beta/www-fa" --servMode DEV \
  --httpPort "${fa_dev}" --forwardAuthUrl "http://127.0.0.1:${no_auth}/check"
if wait_http dev-fa "http://127.0.0.1:${fa_dev}/index.html"; then
  fa_down "serve DEV" "http://127.0.0.1:${fa_dev}"
fi

with_auth() {
  jq --arg u "$1" '.forwardAuth = { url: $u, responseHeaders: ["X-Forwarded-User"], timeoutSeconds: 5, exemptPrefixes: ["/api/oauth2/"] }'
}
oauth2_api=$(jq -n --argjson port "${auth}" \
  '{ tag: "SlashApiProxyList"
   , contents: [{ security: "UsePlainText", prefix: "/api/oauth2", rewrite: { tag: "NoRewrite" }
                , hostname: "127.0.0.1", portnum: $port }] }')
jq -n --argjson a "$(site_stanza alpha "${oauth2_api}" | with_auth "http://127.0.0.1:${auth}/check")" \
  --argjson b "$(site_stanza beta '{"tag":"NoProxying"}' | with_auth "http://127.0.0.1:${no_auth}/check")" \
  '{ services: [$a, $b], fallback: { tag: "FallbackWithOminousError" } }' > "${workdir}/sites-fa.json"
ms_fa_http=$(free_port)
start multisite-fa "${KITCHEN_SINK}" multisite --configFile "${workdir}/sites-fa.json" --httpPort "${ms_fa_http}"
if wait_http multisite-fa "http://127.0.0.1:${ms_fa_http}/index.html"; then
  fa_check "multisite alpha.test" "http://127.0.0.1:${ms_fa_http}" -H "Host: alpha.test"
  fa_exempt "multisite alpha.test" "http://127.0.0.1:${ms_fa_http}" yes -H "Host: alpha.test"
  fa_down "multisite beta.test" "http://127.0.0.1:${ms_fa_http}" -H "Host: beta.test"
  run_check --host unknown.test --mode fallback "http://127.0.0.1:${ms_fa_http}"
fi

# 6. the refresh hook: a POST authorized by a bearer token or a GitHub
# signature runs --refreshCommand in the background (debounced). The command
# appends a line to a file per run. Forward-auth points at a closed port, so
# that the site itself answers 503: the hook must be answered before it.
echo "== refresh hook"
hook_secrets="${workdir}/hook"
mkdir -p "${hook_secrets}"
printf 'hook-token\n' > "${hook_secrets}/token"
printf 'hook-secret\n' > "${hook_secrets}/github"
runs="${workdir}/refresh-runs"
: > "${runs}"
hook_http=$(free_port)
start serve-hook "${KITCHEN_SINK}" serve --srcDir "${workdir}/alpha/src" --servMode SERVE \
  --httpPort "${hook_http}" --forwardAuthUrl "http://127.0.0.1:${no_auth}/check" \
  --refreshCommand "echo run >> '${runs}'" --refreshTokenFile "${hook_secrets}/token" \
  --refreshGithubSecretFile "${hook_secrets}/github" --refreshGitRef main --refreshDebounce 1
hook_url="http://127.0.0.1:${hook_http}/_kitchen-sink/refresh"

# hook_expect <label> <expected code> [curl args...]
hook_expect() {
  local label=$1 expected=$2
  shift 2
  local code
  code=$(curl -s -o "${workdir}/hook-body" -w '%{http_code}' --max-time 10 "$@" "${hook_url}" || true)
  if [ "${code}" = "${expected}" ]; then
    echo "  ok   ${label} (${code})"
  else
    echo "  FAIL ${label}: got ${code}, expected ${expected}: $(head -c 200 "${workdir}/hook-body")"
    failures=$((failures + 1))
  fi
}

# github <label> <expected code> <event> <ref> [secret]: a signed delivery
github() {
  local label=$1 expected=$2 event=$3 ref=$4 secret=${5:-hook-secret}
  local payload="${workdir}/hook-payload.json" sig
  jq -n --arg ref "${ref}" '{ ref: $ref, deleted: false, repository: { default_branch: "main" } }' > "${payload}"
  sig=$(openssl dgst -sha256 -hmac "${secret}" < "${payload}" | sed 's/^.* //')
  hook_expect "${label}" "${expected}" -X POST -H "Content-Type: application/json" \
    -H "X-GitHub-Event: ${event}" -H "X-Hub-Signature-256: sha256=${sig}" --data-binary "@${payload}"
}

# runs_are <label> <n>: the command ran n times so far (after the debounce)
runs_are() {
  sleep 2.5
  local n
  n=$(wc -l < "${runs}")
  if [ "${n}" -eq "$2" ]; then
    echo "  ok   $1: ${n} run(s)"
  else
    echo "  FAIL $1: ${n} run(s), expected $2"
    failures=$((failures + 1))
  fi
}

if wait_http serve-hook "http://127.0.0.1:${hook_http}/index.html"; then
  hook_expect "GET is refused" 405
  hook_expect "POST without credentials is refused" 401 -X POST
  hook_expect "POST with a wrong token is refused" 401 -X POST -H "Authorization: Bearer nope"
  github "GitHub push with a wrong signature is refused" 401 push refs/heads/main wrong-secret
  runs_are "refused requests" 0
  for _ in 1 2 3; do
    hook_expect "POST with the token is accepted" 202 -X POST -H "Authorization: Bearer hook-token"
  done
  runs_are "three triggers within the debounce window" 1
  github "GitHub ping" 200 ping refs/heads/main
  github "GitHub push to another branch is ignored" 202 push refs/heads/other
  runs_are "ping and a push to another branch" 1
  github "GitHub push to the watched branch" 202 push refs/heads/main
  runs_are "a push to the watched branch" 2
  code=$(curl -s -o /dev/null -w '%{http_code}' --max-time 15 "http://127.0.0.1:${hook_http}/index.html" || true)
  if [ "${code}" = "503" ]; then
    echo "  ok   the rest of the site still goes through forward-auth (503)"
  else
    echo "  FAIL the site answered ${code} with forward-auth down"
    failures=$((failures + 1))
  fi
fi

# --refresh* options without --refreshCommand are refused at startup
if timeout 30 "${KITCHEN_SINK}" serve --srcDir "${workdir}/alpha/src" --servMode SERVE \
  --httpPort "$(free_port)" --refreshTokenFile "${hook_secrets}/token" > "${workdir}/hook-nocmd.log" 2>&1; then
  echo "  FAIL --refreshTokenFile without --refreshCommand was accepted"
  failures=$((failures + 1))
elif grep -q "need --refreshCommand" "${workdir}/hook-nocmd.log"; then
  echo "  ok   --refreshTokenFile without --refreshCommand is refused"
else
  echo "  FAIL --refreshTokenFile without --refreshCommand: unexpected output"
  sed 's/^/    /' "${workdir}/hook-nocmd.log"
  failures=$((failures + 1))
fi

# 7. serve --dynamic with a sign-in: a page with "auth":"required" is only for
# signed-in users, and so is everything else in its source file. The site is
# crawled without credentials (every URL the daemon lists, plus those the
# datasets of the page would have) for a marker that only the protected page
# holds. Passwords and secrets are throwaway examples.
echo "== sign-in (serve --dynamic)"
dyn="${workdir}/dynamic"
"${KITCHEN_SINK}" init --dir "${dyn}" > /dev/null
python3 - "${dyn}/library.db" << 'EOF_DB'
import sqlite3, sys
db = sqlite3.connect(sys.argv[1])
db.execute("CREATE TABLE books (title TEXT, owner TEXT)")
db.executemany("INSERT INTO books VALUES (?, ?)", [("Emma", "alice"), ("Persuasion", "bob|ops")])
db.commit()
EOF_DB
cat > "${dyn}/src/my-ledger.cmark" << 'EOF_PAGE'
=base:build-info.json
{"layout":"dynamic","publicationStatus":"Public","route":"/my/ledger","auth":"required"}

=base:preamble.json
{"author":"Example","title":"KS-PRIVATE title","date":"2026-01-01T00:00:00Z"}

=base:topic.json
{"topics":["private-topic"],"keywords":["KS-PRIVATE"]}

=base:summary.cmark
KS-PRIVATE summary #privatetag

=base:dataset.json ledger
{"note":"KS-PRIVATE json"}

=base:dataset.csv rows
KS-PRIVATE,csv

=base:dataset.tramaj-json computed
{ format: "json", contents: {note: "KS-PRIVATE tramaj"} }

=generator:cmd.json
{"cmd":"echo","args":["KS-PRIVATE generated"],"target":"private.txt"}

=base:dataset.sql mine
SELECT title FROM books WHERE owner = :user_id ORDER BY title

=base:main-content.tramaj-doc
.div(.p("Signed in as ", $ctx.request.user), .ul(map($ctx.datasets.mine, (b) => .li($b.title))))
EOF_PAGE
cat > "${dyn}/src/whoami.cmark" << 'EOF_PAGE'
=base:build-info.json
{"layout":"dynamic","publicationStatus":"Public","route":"/whoami/:id"}

=base:preamble.json
{"author":"Example","title":"Who am I","date":"2026-01-01T00:00:00Z"}

=base:topic.json
{"topics":["some topic"],"keywords":[]}

=base:glossary.json
{"glossary":[{"term":"visitor","definition":"who asks"}]}

=base:dataset.json public-notes
{"note":"public json"}

=base:dataset.sql who
SELECT coalesce(:user_id, 'nobody') AS name, :id AS id, coalesce(:color, 'no color') AS color

=base:main-content.tramaj-doc
.div(map($ctx.datasets.who, (w) => .p($w.name, "/", $w.id, "/", $w.color)))
EOF_PAGE
# the same two pages with another layout, or another status: they have no static
# page either, and serve --dynamic answers them as well
sed -e 's#"layout":"dynamic"#"layout":"article"#; s#/my/ledger#/my/other-ledger#' \
  "${dyn}/src/my-ledger.cmark" > "${dyn}/src/other-ledger.cmark"
sed -e 's#"layout":"dynamic"#"layout":"article"#; s#/whoami/:id#/article-whoami/:id#; s#some topic#some topic","only routed#' \
  "${dyn}/src/whoami.cmark" > "${dyn}/src/article-whoami.cmark"
sed -e 's#"publicationStatus":"Public"#"publicationStatus":"Archived"#; s#/whoami/:id#/archived-whoami/:id#' \
  "${dyn}/src/whoami.cmark" > "${dyn}/src/archived-whoami.cmark"
cat > "${dyn}/src/broken-query.cmark" << 'EOF_PAGE'
=base:build-info.json
{"layout":"dynamic","publicationStatus":"Public","route":"/broken"}

=base:dataset.sql nope
SELECT * FROM no_such_table

=base:main-content.tramaj-doc
.div("never")
EOF_PAGE
secret="throwaway-example-secret-0123456789"
alice_hash=$("${KITCHEN_SINK}" hashpassword --password "example-password")
# without --password, the password is read from the standard input
bob_hash=$(printf 'example-password-2\n' | "${KITCHEN_SINK}" hashpassword 2> /dev/null || true)
# dyn_config <cookieSecret> <users>: the configuration, with the sign-in
dyn_config() {
  jq --arg db "${dyn}/library.db" --arg s "$1" --argjson users "$2" --arg t "Site dynamic" \
    '. + { title: $t, datasources: { main: { sqlite: $db } }, auth: { provider: { users: $users }, cookieSecret: $s } }' \
    "${dyn}/src/kitchen-sink.json"
}
both_users=$(jq -n --arg a "${alice_hash}" --arg b "${bob_hash}" \
  '[{ username: "alice", passwordHash: $a }, { username: "bob|ops", passwordHash: $b }]')
only_bob=$(jq '.[1:]' <<< "${both_users}")
# the configuration in use, and another one, both next to the sources
dyn_config "${secret}" "${both_users}" > "${dyn}/production.json"
cp "${dyn}/production.json" "${dyn}/src/production.json"
cp "${dyn}/production.json" "${dyn}/src/staging.json"
printf '{"fruit":"apple"}\n' > "${dyn}/src/fruits.json"

ok() { echo "  ok   $1"; }
fail() {
  echo "  FAIL $1"
  failures=$((failures + 1))
}

# dyn_expect <label> <expected code> <text the body must hold> <url> [curl args...]
dyn_expect() {
  local label=$1 expected=$2 text=$3 url=$4
  shift 4
  local code
  code=$(curl -s -o "${workdir}/dyn-body" -w '%{http_code}' --max-time 20 "$@" "${url}" || true)
  if [ "${code}" = "${expected}" ] && grep -aqF -- "${text}" "${workdir}/dyn-body"; then
    ok "${label} (${code})"
  else
    fail "${label}: got ${code}, expected ${expected} with '${text}': $(head -c 200 "${workdir}/dyn-body")"
  fi
}

# no_leak <label> <base url> [curl args...]: nothing of the protected page, nor
# of a configuration file, is served to a visitor without credentials
no_leak() {
  local label=$1 url=$2
  shift 2
  local paths="${workdir}/dyn-paths" listed path leaks=0
  curl -s --max-time 20 "$@" "${url}/json/paths.json" | jq -r '.paths[][0]' > "${paths}"
  # DEV mode has its own list (a 404 otherwise)
  curl -s --max-time 20 "$@" "${url}/dev/targets" | jq -r '.[]?' >> "${paths}" 2> /dev/null || true
  listed=$(wc -l < "${paths}")
  if [ "${listed}" -lt 20 ]; then fail "${label}: only ${listed} URLs listed"; fi
  if grep -E 'ledger|private|production|staging' "${paths}" > "${workdir}/dyn-listed"; then
    fail "${label}: URLs of the protected page or of a configuration are listed: $(sort -u "${workdir}/dyn-listed" | tr '\n' ' ')"
  else
    ok "${label}: the protected page's files are not listed"
  fi
  printf '%s\n' /my-ledger /my-ledger.html /my/ledger.html /my/ledger/ /json/my-ledger.cmark.json \
    /text/my-ledger.cmark.text /raw/data/my-ledger.cmark__ledger1.json /raw/data/my-ledger.cmark__rows2.csv \
    /raw/data/my-ledger.cmark__computed3.tramaj-json /raw/data/my-ledger.cmark__mine4.sql \
    /gen/out/my-ledger.cmark__private.txt /topics/private-topic.html /topics/private-topic.atom \
    /other-ledger /other-ledger.html /json/other-ledger.cmark.json /text/other-ledger.cmark.text \
    /raw/data/other-ledger.cmark__ledger1.json /raw/data/other-ledger.cmark__computed3.tramaj-json \
    /gen/out/other-ledger.cmark__private.txt \
    /hashtags/privatetag.html /raw/production.json /raw/staging.json /raw/kitchen-sink.json >> "${paths}"
  while read -r path; do
    if curl -s --max-time 20 "$@" "${url}${path}" | grep -aqE 'KS-PRIVATE|(my|other)-ledger|privatetag|cookieSecret|throwaway-example-secret|pbkdf2-sha256'; then
      echo "       leak: ${path}"
      leaks=$((leaks + 1))
    fi
  done < <(sort -u "${paths}")
  if [ "${leaks}" -eq 0 ]; then
    ok "${label}: nothing of the protected page in $(sort -u "${paths}" | wc -l) URLs"
  else
    fail "${label}: ${leaks} URL(s) leak the protected page or the configuration"
  fi
}

# not_listed <label> <base url> [curl args...]: the public dynamic page has a
# topic and a glossary, but no static address: every URL the daemon lists
# answers (the feed of that topic included), and none links to whoami.html. The
# same goes for the pages with a route and another layout or status.
not_listed() {
  local label=$1 url=$2
  shift 2
  local paths="${workdir}/dyn-paths" path code bad=0
  curl -s --max-time 20 "$@" "${url}/json/paths.json" | jq -r '.paths[][0]' > "${paths}"
  if ! grep -qx '/topics/some-topic.atom' "${paths}"; then fail "${label}: no feed for the topic of the dynamic page"; fi
  if grep -E 'only-routed|whoami\.html' "${paths}"; then fail "${label}: a page or topic without a static address is listed"; fi
  while read -r path; do
    code=$(curl -s -o "${workdir}/dyn-body" -w '%{http_code}' --max-time 20 "$@" "${url}${path}" || true)
    if [ "${code}" != 200 ] || grep -aqF 'whoami.html' "${workdir}/dyn-body"; then
      echo "       ${path} (${code})"
      bad=$((bad + 1))
    fi
  done < "${paths}"
  if [ "${bad}" -eq 0 ]; then
    ok "${label}: every listed URL answers and none links to a dynamic page"
  else
    fail "${label}: ${bad} URL(s) fail or link to a static address of a dynamic page"
  fi
}

dyn_http=$(free_port)
start serve-dynamic "${KITCHEN_SINK}" serve --srcDir "${dyn}/src" --ksFile "${dyn}/src/production.json" \
  --servMode SERVE --httpPort "${dyn_http}" --dynamic
dyn_url="http://127.0.0.1:${dyn_http}"
if wait_http serve-dynamic "${dyn_url}/index.html"; then
  run_check --title "Site dynamic" "${dyn_url}"
  no_leak "serve SERVE --dynamic" "${dyn_url}"
  not_listed "serve SERVE --dynamic" "${dyn_url}"
  dyn_expect "a page without auth keeps publishing its datasets" 200 "public json" "${dyn_url}/raw/data/whoami.cmark__public-notes1.json"
  dyn_expect "an ordinary raw file is still published" 200 "apple" "${dyn_url}/raw/fruits.json"

  dyn_expect "no credentials" 401 "authentication required" "${dyn_url}/my/ledger"
  dyn_expect "wrong password" 401 "authentication required" "${dyn_url}/my/ledger" -u "alice:nope"
  dyn_expect "alice signs in" 200 "<li>Emma</li>" "${dyn_url}/my/ledger" -u "alice:example-password" \
    -c "${workdir}/alice.jar" -D "${workdir}/dyn-headers"
  if grep -qi '^cache-control: no-store' "${workdir}/dyn-headers"; then
    ok "the answer must not be cached"
  else
    fail "the protected answer has no Cache-Control: no-store"
  fi
  dyn_expect "alice's session" 200 "Signed in as alice" "${dyn_url}/my/ledger" -b "${workdir}/alice.jar"
  dyn_expect "a user name with a | signs in" 200 "<li>Persuasion</li>" "${dyn_url}/my/ledger" -u "bob|ops:example-password-2" \
    -c "${workdir}/bob.jar"
  dyn_expect "... and keeps the session" 200 "Signed in as bob|ops" "${dyn_url}/my/ledger" -b "${workdir}/bob.jar"

  # malformed credentials are no credentials, not an internal error
  dyn_expect "a cookie that is not UTF-8" 401 "authentication required" "${dyn_url}/my/ledger" -H $'Cookie: ks_session=\xff\xfe.\xff'
  dyn_expect "a cookie that is not a session" 401 "authentication required" "${dyn_url}/my/ledger" -H 'Cookie: ks_session=a.b; ;=;x'
  dyn_expect "Basic credentials that are not UTF-8" 401 "authentication required" "${dyn_url}/my/ledger" \
    -H "Authorization: Basic $(printf '\xff\xfe:\xff' | base64)"
  dyn_expect "Basic credentials that are not base64" 401 "authentication required" "${dyn_url}/my/ledger" -H 'Authorization: Basic !!!'
  dyn_expect "a malformed cookie on a public page" 200 "nobody/7" "${dyn_url}/whoami/7" -H $'Cookie: ks_session=\xff\xfe.\xff'

  # :user_id is who signed in, whatever the query string says
  dyn_expect "?user_id= does not sign in" 200 "nobody/7/red" "${dyn_url}/whoami/7?user_id=alice&color=red"
  dyn_expect "?user%5Fid= neither" 200 "nobody/7" "${dyn_url}/whoami/7?user%5Fid=alice"
  dyn_expect "a signed-in user on a public page" 200 "alice/7" "${dyn_url}/whoami/7?user_id=mallory" -b "${workdir}/alice.jar"

  dyn_expect "a route on the article layout" 200 "nobody/7" "${dyn_url}/article-whoami/7"
  dyn_expect "a route on an archived page" 200 "nobody/7" "${dyn_url}/archived-whoami/7"
  dyn_expect "... which have no static page" 404 "not found" "${dyn_url}/article-whoami.html"
  dyn_expect "a protected route on the article layout" 401 "authentication required" "${dyn_url}/my/other-ledger"
  dyn_expect "... for signed-in users" 200 "<li>Emma</li>" "${dyn_url}/my/other-ledger" -b "${workdir}/alice.jar"
  for page in article-whoami archived-whoami other-ledger; do
    if grep -q "${page}.cmark: warning: this page has a \"route\"" "${workdir}/serve-dynamic.log"; then
      ok "${page}: a warning names the file"
    else
      fail "${page}: no warning about its route"
    fi
  done

  dyn_expect "a failing query" 500 "could not be rendered" "${dyn_url}/broken"
  if grep -qE 'no_such_table|library.db|SQL' "${workdir}/dyn-body"; then
    fail "the error page shows internal details: $(head -c 200 "${workdir}/dyn-body")"
  else
    ok "the error page shows no internal details"
  fi
  if grep -q "broken-query.cmark: error: .*no_such_table" "${workdir}/serve-dynamic.log"; then
    ok "... and the log has them"
  else
    fail "the reason of the failing query is not in the log"
  fi
fi

# a user taken out of the configuration has no session left, after a restart
dyn_config "${secret}" "${only_bob}" > "${dyn}/only-bob.json"
bob_http=$(free_port)
start serve-only-bob "${KITCHEN_SINK}" serve --srcDir "${dyn}/src" --ksFile "${dyn}/only-bob.json" \
  --servMode SERVE --httpPort "${bob_http}" --dynamic
if wait_http serve-only-bob "http://127.0.0.1:${bob_http}/index.html"; then
  dyn_expect "the session of a removed user" 401 "authentication required" "http://127.0.0.1:${bob_http}/my/ledger" -b "${workdir}/alice.jar"
  dyn_expect "the session of a user who stays" 200 "Signed in as bob|ops" "http://127.0.0.1:${bob_http}/my/ledger" -b "${workdir}/bob.jar"
fi

dyn_dev=$(free_port)
start dev-dynamic "${KITCHEN_SINK}" serve --srcDir "${dyn}/src" --ksFile "${dyn}/src/production.json" \
  --servMode DEV --httpPort "${dyn_dev}" --dynamic
if wait_http dev-dynamic "http://127.0.0.1:${dyn_dev}/index.html"; then
  no_leak "serve DEV --dynamic" "http://127.0.0.1:${dyn_dev}"
  not_listed "serve DEV --dynamic" "http://127.0.0.1:${dyn_dev}"
  # an edit that would make the page public by mistake keeps the previous site
  sed -i 's/"auth":"required"/"auth":"Required"/' "${dyn}/src/my-ledger.cmark"
  sleep 2
  dyn_expect "a misspelled auth in a live edit" 401 "authentication required" "http://127.0.0.1:${dyn_dev}/my/ledger"
  sed -i 's/"auth":"Required"/"auth":"required"/' "${dyn}/src/my-ledger.cmark"
fi

# without --dynamic the page does not exist, and still does not leak
dyn_ms=$(free_port)
jq -n --arg p "${dyn}/src" \
  '{ services: [{ domain: "dyn.test", extraDomains: [], tls: []
                , site: { tag: "KitchenSinkDirectorySource"
                        , contents: { path: $p, metadata: { title: "Dyn", publishURL: "http://dyn.test" }, execRoot: null } }
                , api: { tag: "NoProxying" } }]
   , fallback: { tag: "FallbackWithOminousError" } }' > "${workdir}/sites-dyn.json"
start multisite-dynamic "${KITCHEN_SINK}" multisite --configFile "${workdir}/sites-dyn.json" --httpPort "${dyn_ms}"
if wait_http multisite-dynamic "http://127.0.0.1:${dyn_ms}/index.html"; then
  no_leak "multisite" "http://127.0.0.1:${dyn_ms}" -H "Host: dyn.test"
  not_listed "multisite" "http://127.0.0.1:${dyn_ms}" -H "Host: dyn.test"
  dyn_expect "multisite: no dynamic page" 404 "not found" "http://127.0.0.1:${dyn_ms}/my/ledger" -H "Host: dyn.test"
fi

# refused_start <label> <message> <srcDir> <ksFile>: `serve --dynamic` stops at once
refused_start() {
  local log="${workdir}/refused.log"
  if timeout 15 "${KITCHEN_SINK}" serve --srcDir "$3" --ksFile "$4" --servMode SERVE \
    --httpPort "$(free_port)" --dynamic > "${log}" 2>&1; then
    fail "$1 was accepted"
  elif grep -qF -- "$2" "${log}"; then
    ok "$1 is refused at start"
  else
    fail "$1: not refused with '$2', last lines of the log:"
    tail -n 5 "${log}" | sed 's/^/    /'
    echo
  fi
}
for case in "empty|" "blank|      " "short|abc123" "placeholder|<output of: openssl rand -base64 32>"; do
  dyn_config "${case#*|}" "${both_users}" > "${dyn}/bad-secret.json"
  refused_start "a cookieSecret that is ${case%%|*}" "anybody could forge a session" "${dyn}/src" "${dyn}/bad-secret.json"
done
# bad_page <label> <message> <build-info>
bad_page() {
  rm -rf "${dyn}/bad-src"
  cp -r "${dyn}/src" "${dyn}/bad-src"
  printf '=base:build-info.json\n%s\n\n=base:main-content.tramaj-doc\n.div("x")\n' "$3" > "${dyn}/bad-src/bad-page.cmark"
  refused_start "$1" "$2" "${dyn}/bad-src" "${dyn}/production.json"
}
bad_page 'the page setting "auth":"Required"' 'bad-page.cmark: unknown "auth" value' \
  '{"layout":"dynamic","route":"/bad","auth":"Required"}'
bad_page 'the page setting "auth":true' 'bad-page.cmark: the "auth" value is not a string' \
  '{"layout":"dynamic","route":"/bad","auth":true}'
bad_page '"auth":"required" without a route' 'bad-page.cmark: "auth":"required" only protects a dynamic page' \
  '{"layout":"article","auth":"required"}'
bad_page 'a protected page with an unreadable build-info' 'bad-page.cmark: the build-info section has an "auth" key but cannot be read' \
  '{"layout":"dynamic","route":"/bad","auth":"required",}'

if [ "${failures}" -ne 0 ]; then
  echo "daemon-test: ${failures} check(s) failed"
  exit 1
fi
echo "daemon-test: all checks passed"
