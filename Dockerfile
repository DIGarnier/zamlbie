# The game server, with the page for browsers. It is built with OxCaml and the libraries that
# are already compiled in digarnier/oxcaml-dev (see oxcaml-dev/README.md), so it takes
# minutes and not an hour.
#
#   docker build .                  the server
#   docker build --target test .    runs the tests

FROM digarnier/oxcaml-dev:5.4.0-ox9-js@sha256:e2603b61e25169cdc8a491a5939a3c095e75e0e8c4f345dd6b8aa8956388d8e1 AS source
WORKDIR /src
COPY . .

FROM source AS build
RUN dune build --profile release bin/main_server.exe

# Goes on from there, so that nothing is compiled twice.
FROM build AS test
RUN dune build --profile release @default @runtest

# The page alone, for a site of its own: docker build --target page --output <directory> .
FROM scratch AS page
COPY --from=build /src/web/index.html /src/web/manifest.json /src/servers.json /
COPY --from=build /src/_build/default/web/main.bc.js /client.js
COPY --from=build /src/web/art/*.png /src/web/art/*.webp /art/

# The same system as the one it is built on, for its libc. It needs nothing else.
FROM ubuntu:24.04
COPY --from=build /src/_build/default/bin/main_server.exe /app/server
USER ubuntu
WORKDIR /app

# Hosts like Render say on which port to listen with PORT, which comes first.
ENV ZAMLBIE_SERVER_PORT=7777 ZAMLBIE_SERVER_INTERFACE=0.0.0.0
EXPOSE 7777
CMD ["/app/server"]
