#!/bin/bash
# Setup script of a Claude cloud environment: installs OxCaml in about a minute, by
# downloading only the layer of the Docker image that holds it.
set -euo pipefail
image=digarnier/oxcaml-dev
layer=sha256:LAYER_DIGEST

[ -x /opt/oxcaml/install.sh ] && exit 0
apt-get update -qq || true
apt-get install -y -qq autoconf build-essential git libgmp-dev m4 pkg-config rsync unzip
token=$(curl -fsS "https://auth.docker.io/token?service=registry.docker.io&scope=repository:$image:pull" |
  python3 -c 'import json, sys; print(json.load(sys.stdin)["token"])')
file=$(mktemp)
curl -fsSL --retry 3 -H "Authorization: Bearer $token" -o "$file" \
  "https://registry-1.docker.io/v2/$image/blobs/$layer"
echo "${layer#sha256:}  $file" | sha256sum -c -
tar -xf "$file" -C /
rm "$file"
/opt/oxcaml/install.sh
