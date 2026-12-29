#!/bin/sh
# Builds ./enfor with gfortran under Linux or macOS. Afterwards selfhost.sh lets it compile itself.
# The program made here has no target of its own, so it needs an option: ./enfor -linux, -mac ... The one that it makes
# from its own source (self/enfor) uses the system it was made for.
cd "$(dirname "$0")/src" || exit 1
mkdir -p ../self/gfortran
${FC:-gfortran} -O2 -std=f2018 -w -J ../self/gfortran -o ../enfor $(cat files.txt) && echo "made: enfor"
