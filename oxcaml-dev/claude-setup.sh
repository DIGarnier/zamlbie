#!/bin/bash
# Setup script of a Claude cloud environment: installs OxCaml 5.4.0-ox9 from the layer of
# the Docker image digarnier/oxcaml-dev that holds it. The rest of the image isn't needed.
set -euo pipefail
image=digarnier/oxcaml-dev
layer=0d6961bbab42cc6da31ed0254af06545093d195fc4b44689627b4f6feddf88e4

[ -x /opt/oxcaml/install.sh ] && exit 0
apt-get update -qq || true
apt-get install -y -qq autoconf build-essential git libgmp-dev pkg-config rsync unzip zstd
token=$(curl -fsS "https://auth.docker.io/token?service=registry.docker.io&scope=repository:$image:pull" |
  python3 -c 'import json, sys; print(json.load(sys.stdin)["token"])')
file=$(mktemp)
curl -fsSL --retry 3 -H "Authorization: Bearer $token" -o "$file" \
  "https://registry-1.docker.io/v2/$image/blobs/sha256:$layer"
echo "$layer  $file" | sha256sum -c -
zstd -dc "$file" | tar -x -C /
rm "$file"
/opt/oxcaml/install.sh
