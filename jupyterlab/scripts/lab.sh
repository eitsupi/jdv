#!/usr/bin/env bash
# Starts JupyterLab on this directory for the demo. Run it with
# `pixi run lab`. Apache Arrow JS is served from the copy vendored in
# server/web/vendor, as /static/arrow-21.2.0.min.js.
set -euo pipefail

here=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
mkdir -p "$here/.build/jupyter-config" "$here/.build/jupyter-runtime"
export JUPYTER_CONFIG_DIR="$here/.build/jupyter-config"
export JUPYTER_RUNTIME_DIR="$here/.build/jupyter-runtime"

exec jupyter lab \
  --ServerApp.root_dir="$here" \
  --ServerApp.extra_static_paths="$here/../server/web/vendor" \
  "$@"
