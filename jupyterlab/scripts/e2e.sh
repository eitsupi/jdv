#!/usr/bin/env bash
# Runs the browser test of the viewer. Run it with `pixi run e2e` after
# `pixi run build-kernel`. Deno comes from the repository's toolchain
# (mise.toml), and JDV_TEST_BROWSER names a Chromium executable.
set -euo pipefail

: "${JDV_TEST_BROWSER:?Set JDV_TEST_BROWSER to a Chromium executable}"
here=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
cd "$here/.."
exec deno test --frozen -A jupyterlab/tests/lab_e2e_test.ts "$@"
