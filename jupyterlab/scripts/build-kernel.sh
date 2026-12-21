#!/usr/bin/env bash
# Builds the xeus-r kernel and installs hera and jdv into the pixi
# environment. Run it with `pixi run build-kernel` from this directory.
#
# xeus-r and hera are built from the commits this preview was tested with:
# the kernel API that hera calls is not in a xeus-r release yet.
set -euo pipefail

xeus_r_commit=17161d76791d1e04281ba5dec26f3ff658a59139
hera_commit=49055273ed41ea020e3f0f48ba59c291af709abc

: "${CONDA_PREFIX:?Run this script in the pixi environment: pixi run build-kernel}"
here=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
build="$here/.build"
mkdir -p "$build"

fetch() {
  local url=$1 commit=$2 dir=$3
  if [ ! -d "$dir/.git" ]; then
    git init -q "$dir"
    git -C "$dir" remote add origin "$url"
  fi
  git -C "$dir" fetch -q --depth 1 origin "$commit"
  git -C "$dir" checkout -q --detach "$commit"
}

fetch https://github.com/jupyter-xeus/xeus-r.git "$xeus_r_commit" "$build/xeus-r"
fetch https://github.com/r-jupyter/hera.git "$hera_commit" "$build/hera"

cmake -S "$build/xeus-r" -B "$build/xeus-r-build" \
  -DCMAKE_BUILD_TYPE=Release \
  -DCMAKE_PREFIX_PATH="$CONDA_PREFIX" \
  -DCMAKE_INSTALL_PREFIX="$CONDA_PREFIX" \
  -DCMAKE_INSTALL_LIBDIR=lib \
  -DBUILD_TESTING=OFF \
  -DXEUS_R_BUILD_STATIC=OFF \
  -DR_COMMAND="$CONDA_PREFIX/bin/R" \
  -DR_SCRIPT_COMMAND="$CONDA_PREFIX/bin/Rscript" \
  -DR_HOME="$CONDA_PREFIX/lib/R" \
  -DR_INCLUDE_DIR="$CONDA_PREFIX/lib/R/include" \
  -DR_LIBRARY_BASE="$CONDA_PREFIX/lib/R/lib/libR.so"
cmake --build "$build/xeus-r-build" --parallel "${JDV_BUILD_JOBS:-4}"
cmake --install "$build/xeus-r-build"

R CMD INSTALL --preclean "$build/hera"
R CMD INSTALL --preclean "$here/../r-pkg"
jupyter kernelspec list
