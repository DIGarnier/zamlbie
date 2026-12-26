# The game server, with the page for browsers. It is built with OxCaml and the libraries that
# are already compiled in digarnier/oxcaml-dev (see oxcaml-dev/README.md), so it takes
# minutes and not an hour.
#
#   docker build .                  the server
#   docker build --target test .    runs the tests

FROM digarnier/oxcaml-dev:5.4.0-ox9@sha256:2f5e0cf17bf2e801f2a084b8823a8ae508faa0a9a7c657e70f127117523a5afe AS tools

# What compiles the client for browsers. It comes before the source, so that it is only done
# once by those who keep the layers. The toplevel is of no use here, and would be compiled
# again.
RUN opam remove --yes utop lambda-term && \
    opam install --yes js_of_ocaml.6.4.1+ox js_of_ocaml-ppx.6.4.1+ox && \
    opam clean && /opt/oxcaml/install.sh

FROM tools AS source
WORKDIR /src
COPY . .

FROM source AS test
# To check that the game is the same once it is compiled to JavaScript.
RUN apt-get update && apt-get install -y --no-install-recommends nodejs
RUN dune build @default @runtest

FROM source AS build
RUN dune build --profile release bin/main_server.exe

# The page alone, for a site of its own: docker build --target page --output <directory> .
FROM scratch AS page
COPY --from=build /src/web/index.html /src/servers.json /
COPY --from=build /src/_build/default/web/main.bc.js /client.js

# The same system as the one it is built on, for its libc. It needs nothing else.
FROM ubuntu:24.04
COPY --from=build /src/_build/default/bin/main_server.exe /app/server
USER ubuntu
WORKDIR /app

# Hosts like Render say on which port to listen with PORT, which comes first.
ENV ZAMLBIE_SERVER_PORT=7777 ZAMLBIE_SERVER_INTERFACE=0.0.0.0
EXPOSE 7777
CMD ["/app/server"]
