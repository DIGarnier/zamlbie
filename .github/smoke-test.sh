#!/bin/bash
# Checks that an image of the server works, with as little as a free host gives it:
#   .github/smoke-test.sh <image>
set -euo pipefail
name=zamlbie-smoke-test port=17777
docker run --detach --name $name --cpus 0.1 --memory 512m \
  --env PORT=$port --publish 127.0.0.1:$port:$port "$1" > /dev/null
finish() {
  docker logs $name 2>&1 | tail -20
  docker rm --force $name > /dev/null
}
trap finish EXIT

ask() { curl --silent --show-error --fail --max-time 5 "$@"; }
for _ in {1..30}; do
  ask http://127.0.0.1:$port/lobbies > /dev/null 2>&1 && break
  sleep 1
done
[ "$(ask http://127.0.0.1:$port/lobbies)" = '["Lobbies",[]]' ]
ask --head http://127.0.0.1:$port/lobbies > /dev/null
# It must see that it has a tenth of a core, and not all those of the machine.
docker logs $name 2>&1 | grep --quiet --fixed-strings '(up to 1 worker(s))'

config='{"human_view_radius":10,"zombie_view_radius":8,"width":20,"height":20,
  "max_player_count":2,"time_limit":60,"tick_delta":0.5,"theme_name":"Default",
  "map":"Mixed","staircases_per_floor":2,"number_of_floor":3,"window_probability":0.3}'
ask --data "[\"CreateGame\",$config]" http://127.0.0.1:$port/create_game
ask http://127.0.0.1:$port/lobbies | grep --quiet '"max_players":2'

# Someone can join it. The connection stays open: curl gives up after 2 seconds.
key=$(head --bytes 16 /dev/urandom | base64)
curl --silent --http1.1 --no-buffer --max-time 2 --output joined --header "Connection: Upgrade" \
  --header "Upgrade: websocket" --header "Sec-WebSocket-Version: 13" \
  --header "Sec-WebSocket-Key: $key" http://127.0.0.1:$port/join/0 || true
grep --quiet --text J0 joined
rm joined
docker logs $name 2>&1 | grep --quiet 'game 0: player 0 joined'

# Browsers get the page, and whoever opens it for the first time starts with the lesson.
ask --compressed http://127.0.0.1:$port/ | grep --quiet '<title>zamlbie</title>'
[ "$(ask --head http://127.0.0.1:$port/client.js | grep --count --ignore-case 'gzip')" = 1 ]
[ "$(ask --head http://127.0.0.1:$port/art/title-wide.webp | grep --count 'image/webp')" = 1 ]
ask --head http://127.0.0.1:$port/art/favicon-32.png | grep --quiet 'image/png'
ask --compressed http://127.0.0.1:$port/manifest.json | grep --quiet '"start_url"'
browser=${BROWSER:-google-chrome}
"$browser" --headless --no-sandbox --enable-unsafe-swiftshader --virtual-time-budget=10000 \
  --dump-dom "http://127.0.0.1:$port/#0" 2> /dev/null > page.html
grep --quiet '<span id="lesson-now"[^>]*>Hold the arrows' page.html || {
  echo "the page did not start:"
  cat page.html
  exit 1
}
rm page.html

# Hosts ask before they kill.
docker stop --time 10 $name > /dev/null
[ "$(docker inspect --format '{{.State.ExitCode}}' $name)" != 137 ]
docker logs $name 2>&1 | grep --quiet 'Stopping'
echo "the image works"
