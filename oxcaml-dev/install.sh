#!/bin/sh
# Makes the OxCaml tools of /opt/oxcaml available to everyone, whatever their shell or
# environment, and creates /workarea unless there is one. Can be run again, for example
# after installing more tools with opam.
set -eu

cat > /opt/oxcaml/run <<'EOF'
#!/bin/sh
# Runs the tool this script is called as, in the OxCaml switch.
export OPAMROOT=/opt/oxcaml/opam OPAMSWITCH=ox OPAMROOTISOK=1
export OPAM_SWITCH_PREFIX=$OPAMROOT/ox
export CAML_LD_LIBRARY_PATH=$OPAM_SWITCH_PREFIX/lib/stublibs:$OPAM_SWITCH_PREFIX/lib/ocaml/stublibs:$OPAM_SWITCH_PREFIX/lib/ocaml
export OCAMLTOP_INCLUDE_PATH=$OPAM_SWITCH_PREFIX/lib/toplevel
case ":$PATH:" in
  *":$OPAM_SWITCH_PREFIX/bin:"*) ;;
  *) export PATH="$OPAM_SWITCH_PREFIX/bin:/opt/oxcaml/bin:$PATH" ;;
esac
tool=${0##*/}
if [ "$tool" = opam ]; then exec /opt/oxcaml/bin/opam "$@"; fi
exec "$OPAM_SWITCH_PREFIX/bin/$tool" "$@"
EOF
chmod +x /opt/oxcaml/run

for tool in /opt/oxcaml/bin/opam /opt/oxcaml/opam/ox/bin/*; do
  ln -sf /opt/oxcaml/run "/usr/local/bin/${tool##*/}"
done

[ -e /workarea ] || cp -R /opt/oxcaml/template /workarea
