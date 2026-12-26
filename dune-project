(lang dune 3.16)

(name zamlbie)

(generate_opam_files true)

(source
 (github yoangau/zamlbie))

(authors "Yoan Gauthier" "David Isaac Garnier")

(maintainers "Yoan Gauthier" "David Isaac Garnier")

(license LICENSE)

(documentation https://github.com/yoangau/zamlbie)

(package
 (name zamlbie)
 (synopsis "CLI zombie infectionator game in ocaml")
 (description "CLI zombie infectionator game in ocaml")
 (depends
  (oxcaml-compiler
   (>= 5.4.0-ox9))
  dune
  cmdliner
  notty-community
  base
  (eio
   (>= 1.0))
  eio_main
  mtime
  httpun-types
  gluten-eio
  angstrom
  base64
  gluten
  faraday
  bigstringaf
  cstruct
  digestif
  (cohttp-eio
   (>= 6.0.0))
  http
  tls-eio
  ca-certs
  mirage-crypto-rng
  domain-name
  x509
  uri
  atdgen
  atdgen-runtime
  yojson)
 ; For the client that runs in browsers
 (depopts js_of_ocaml js_of_ocaml-ppx)
 (tags (gamedev)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
