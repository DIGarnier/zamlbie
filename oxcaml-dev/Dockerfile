# An OxCaml development environment: the compiler, its tools, common libraries and a
# project ready to be worked on in /workarea. See README.md.

FROM ubuntu:24.04 AS compiler

RUN apt-get update && \
    apt-get install -y --no-install-recommends \
      autoconf build-essential bzip2 ca-certificates curl git libgmp-dev m4 patch \
      pkg-config python3 rsync unzip

COPY --from=ocaml/opam:debian-12-opam /usr/bin/opam-2.6 /opt/oxcaml/bin/opam

ENV PATH=/opt/oxcaml/bin:$PATH OPAMROOT=/opt/oxcaml/opam OPAMROOTISOK=1 OPAMYES=1

# Commit of the OxCaml package repository, which decides the versions of the compiler
# and of the libraries patched for it. Bump it deliberately.
ARG OXCAML_REPO_REV=5ff118a6d20fc726ca45ec51f8b2d72428c096dd
ARG OXCAML_VERSION=5.4.0+ox

# About 20 minutes. The libraries below take 40 more.
RUN opam init --bare --disable-sandboxing --no-setup && \
    opam switch create ox $OXCAML_VERSION \
      --repos "ox=git+https://github.com/oxcaml/opam-repository.git#${OXCAML_REPO_REV},default" && \
    opam clean

FROM compiler AS builder

# The tools. This version of ocaml-lsp-server doesn't build with a newer odoc-parser,
# and opam finds no solution if given a range of versions.
RUN opam install dune merlin ocaml-lsp-server ocamlformat utop odoc-parser.3.2.2 && \
    opam clean

# Common libraries, and from atdgen on what else zamlbie needs.
RUN opam install \
      core ppx_jane eio_main cmdliner yojson \
      atdgen atdgen-runtime angstrom base64 bigstringaf ca-certs cohttp-eio cstruct digestif \
      domain-name faraday gluten-eio http httpun-types mtime notty-community tls-eio uri x509 && \
    opam clean

# Compiling ox, which parallel depends on, takes 8 GB of memory for a single file, so
# only one at a time.
RUN opam install --jobs=1 ox && opam clean
RUN opam install parallel && opam clean -a

# To compile to JavaScript.
RUN opam install js_of_ocaml js_of_ocaml-ppx && opam clean -a

COPY slim.py /tmp/
RUN python3 /tmp/slim.py /opt/oxcaml/opam

COPY install.sh /opt/oxcaml/
COPY template /opt/oxcaml/template

FROM ubuntu:24.04

# What opam needs to install more packages, git for everyday work, and node to run what
# is compiled to JavaScript.
RUN apt-get update && \
    apt-get install -y --no-install-recommends \
      autoconf build-essential bzip2 ca-certificates curl git less libgmp-dev m4 nodejs \
      patch pkg-config rsync unzip && \
    rm -rf /var/lib/apt/lists/*

# All of OxCaml is in this one layer, so that it can be downloaded without the rest of
# the image: see claude-setup.sh.
COPY --from=builder /opt/oxcaml /opt/oxcaml

# The trace records the environment of the build, which is nobody's business.
RUN /opt/oxcaml/install.sh && cd /workarea && dune build @default @runtest && \
    rm -f _build/trace.csexp

WORKDIR /workarea
CMD ["bash"]
