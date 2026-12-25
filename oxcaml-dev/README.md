# oxcaml-dev

A Docker image to work with [OxCaml](https://oxcaml.org): the compiler, `dune`, `opam`,
editor support (`merlin`, `ocamllsp`), `ocamlformat`, `utop`, common libraries (`core`,
`ppx_jane`, `parallel`, Eio with its HTTP and TLS libraries, all that zamlbie needs), and
a small project in `/workarea`, already built.

```bash
docker run -it --rm digarnier/oxcaml-dev                              # the sample project
docker run -it --rm -v "$PWD:/workarea" digarnier/oxcaml-dev          # yours
docker run -it --rm digarnier/oxcaml-dev dune build --watch @runtest  # rebuild and test on changes
```

Images are tagged with the version of the compiler, such as `5.4.0-ox9`.

## In a Claude cloud environment

These can't start from an image, but a setup script can take OxCaml out of it. Paste
[claude-setup.sh](claude-setup.sh) in the environment's settings, under "Setup script".
Every session then has the tools on its `PATH`, and the sample project in `/workarea`.

## Making a new version

1. Change `OXCAML_REPO_REV` in the [Dockerfile](Dockerfile), then build it (about half an
   hour) and push it.
2. Put the digest of the layer that holds `/opt/oxcaml` in `claude-setup.sh`. It is the
   largest one of `docker manifest inspect digarnier/oxcaml-dev:<version>`.

Everything lives in `/opt/oxcaml`, whose place can't change as opam and the compiler
remember it. `/opt/oxcaml/install.sh` makes the tools available in `/usr/local/bin`; run
it again after installing more of them with opam.
