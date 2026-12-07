#!/bin/bash
#
# `podman run` equivalent of kitchen-sink-site.container, as an example:
#   bash deploy/podman/run.sh ./site.env
# The image is built from the repository root with
#   podman build -t localhost/kitchen-sink-oauth2 -f deploy/podman/Containerfile .
# and the secrets are created once, as in kitchen-sink-site.container.

set -euo pipefail

env_file="${1:?usage: run.sh <env-file>}"

exec podman run --detach --name kitchen-sink-site \
  --env-file "${env_file}" \
  --secret ks-git-token \
  --secret ks-oauth2-client-secret \
  --secret ks-oauth2-cookie-secret \
  --publish 443:8443 \
  --volume kitchen-sink-acme:/var/lib/kitchen-sink/acme \
  localhost/kitchen-sink-oauth2:latest
