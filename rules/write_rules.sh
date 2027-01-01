#!/bin/sh
# After a change of the rules: writes them as sources of fortback
set -eu
cd "$(dirname "$0")/.."
b=$PWD/build/rules
(cd rules && fpm install --prefix "$b" >&2)
"$b/bin/write_simpler_values" > "$b/simpler_values.f90"
mv "$b/simpler_values.f90" src/simpler_values.f90
