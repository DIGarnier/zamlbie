"""Removes from an opam root what isn't needed to use it: build leftovers, caches that
opam makes again, bytecode versions of the tools and debugging information."""

import os
import shutil
import subprocess
import sys

root = sys.argv[1]
switch = os.path.join(root, "ox")


def remove(path):
    if os.path.isdir(path) and not os.path.islink(path):
        shutil.rmtree(path)
    elif os.path.lexists(path):
        os.remove(path)


for name in ("sources", "build", "backup"):
    remove(os.path.join(switch, ".opam-switch", name))
for name in ("download-cache", "log"):
    remove(os.path.join(root, name))
for name in os.listdir(os.path.join(root, "repo")):
    if name.startswith("state-") or name == "lock":
        remove(os.path.join(root, "repo", name))
for name in os.listdir(os.path.join(switch, "bin")):
    if name.endswith(".byte") or name in ("ocamldebug", "ocamlnat"):
        remove(os.path.join(switch, "bin", name))

stripped = 0
for folder, _, names in os.walk(switch):
    for name in names:
        path = os.path.join(folder, name)
        if os.path.islink(path) or os.path.getsize(path) < 4096:
            continue
        with open(path, "rb") as file:
            magic = file.read(8)
            file.seek(-16, os.SEEK_END)
            end = file.read()
        # Some bytecode programs follow a native launcher, and stripping it would
        # remove them.
        is_native = magic[:4] == b"\x7fELF" or magic == b"!<arch>\n"
        if is_native and b"Caml1999" not in end:
            mode = os.stat(path).st_mode
            os.chmod(path, mode | 0o200)
            subprocess.run(["strip", "--strip-debug", path], check=True)
            os.chmod(path, mode)
            stripped += 1
print("stripped", stripped, "files")
