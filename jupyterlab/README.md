# jdv in JupyterLab (preview)

This directory is a preview of the jdv data viewer in JupyterLab 4. An R
notebook running on the [xeus-r](https://github.com/jupyter-xeus/xeus-r)
kernel calls `View(x)`, and the data opens in a JupyterLab tab. R and the
browser talk over a Jupyter comm, on the connection that the notebook already
has to the kernel. jdv opens no socket or server of its own.

It is an experiment for one notebook in one browser tab. It is not packaged
yet, and the viewer is a plain table, not jdv's full web viewer.

## Contents

| Path | What it is |
| --- | --- |
| `extension/index.ts` | The JupyterLab extension: one plugin, loaded with the Plugin Playground |
| `R/jdv-jupyter.R` | The R adapter, sourced in a notebook: `View()`, `jdv_jupyter_view()`, `jdv_jupyter_status()` |
| `python/jdv_python_peer.py` | A minimal producer in Python, which shows that the extension does not depend on R |
| `demo/` | Demo notebooks for R and Python |
| `tests/lab_e2e_test.ts` | A browser test with JupyterLab, xeus-r and Python kernels |
| `pixi.toml`, `pixi.lock` | The environment: JupyterLab, R, and the tools to build xeus-r |

## How it works

`View(x)` registers `x` with jdv's embedding API, as any host would do. Then
it opens a comm to the JupyterLab extension, and answers the viewer's
requests with `jdv_rpc_response()`.

- **The jdv protocol is unchanged.** Messages are jdv v1 messages, the same
  as over jdv's socket transport. A data frame is paged by R (`grid/rows`).
  An Arrow stream is read forward, one Arrow IPC page at a time
  (`stream/next`).
- **The comm binding is separate from jdv's protocol**, with its own
  version. The kernel opens a comm to the `jdv.comm` target with
  `data = {"version": 1}`. Each comm message, in either direction, has
  `data = {"jdv": "<one jdv v1 JSON message>"}`. When a response describes
  a binary body in `result.transfer`, the body is the single buffer of that
  comm message. Closing the comm, from either side, ends the jdv session.
- **The extension knows jdv, not R.** `python/jdv_python_peer.py` answers it
  from a Python kernel.

The preview behaves as follows:

- One view is open at a time. A new `View()` closes the previous view, and
  that panel shows that it is disconnected.
- The adapter only ends the jdv session it started. When another host owns
  jdv's session in the R process, `View()` signals an error of class
  `jdv_jupyter_in_use`, and leaves that session and its views alone. That
  host can be `jdv_view()`'s viewer connection or another embedding host.
- Sourcing `R/jdv-jupyter.R` again closes the current viewer first.
- Requests are never retried. A `stream/next` page is consumed when R
  answers. If the page can't be delivered, or arrives out of order, the
  session ends instead of showing the wrong rows.
- A viewer that stops clears its rows. This happens when the comm closes,
  the kernel restarts or dies, the connection is lost, or the panel is
  closed. Its message says to run `View()` again.
- While a cell runs, the kernel can't answer the viewer: Jupyter kernels
  read comm messages between cells. The viewer says that the kernel is busy,
  and loads the page when the cell finishes.
- Without the extension, JupyterLab closes the comm before answering.
  `jdv_jupyter_status()` then returns `"closed_unanswered"`, with a message
  that asks whether the extension is installed.
- Nothing is written to the notebook. `View()` produces no cell output and
  no metadata. A saved notebook opens without a kernel and shows no data.

## Try it

You need Linux on x86-64 and [pixi](https://pixi.sh). In this directory:

```sh
pixi run build-kernel
pixi run lab
```

`build-kernel` builds xeus-r into the pixi environment, and installs hera
and jdv from this repository. It builds xeus-r and hera from the commits
named in `scripts/build-kernel.sh`, because the kernel API that hera calls
is not in a xeus-r release yet. `lab` starts JupyterLab on this directory,
and serves Apache Arrow JS from `../server/web/vendor`.

In JupyterLab:

1. Open `extension/index.ts`, and choose **Load as extension** from the
   Plugin Playground's toolbar. Reloading the page unloads the extension.
2. Open `demo/jdv-demo.ipynb`, with the `xr` kernel, and run its cells.
3. Open `demo/python-peer.ipynb`, with the Python kernel, and run it.

## Test

`pixi run test-adapter` tests the R adapter with hera's mock kernel, which
plays the frontend. It needs only `pixi run install-jdv` and hera, which
`build-kernel` installs.

The browser test needs [Deno](https://deno.com) at the repository's version
(`mise.toml`), and a Chromium executable in `JDV_TEST_BROWSER`, as for the
repository's other browser tests. After `pixi run build-kernel`:

```sh
JDV_TEST_BROWSER=/path/to/chrome pixi run e2e
```

The test checks the following:

- the response without the extension;
- that `View()` refuses, and keeps, the embedded session of another host;
- two pages of a data frame, and an Arrow stream;
- the busy message, and closing a panel;
- a kernel restart and a page reload;
- the Python producer;
- that saved notebooks contain only code, and open without a kernel.

## Open questions

These questions are for discussion. The preview leaves them open on purpose.

- **`utils::View()`.** The adapter's `View()` masks `utils::View()` only for
  unqualified calls. A call such as `utils::View(x)`, or `View()` from a
  package namespace, still reaches the kernel's own `View()`. Taking those
  calls would mean patching `utils`, as xeus-r and vscode-R do. A hook in
  the kernel, or in hera, would let a viewer register itself instead.
- **Discovery.** hera's `frontend_has()` can tell R whether a frontend
  announced the extension before `View()` opens anything. The preview
  doesn't use it yet. It detects a missing extension only afterwards.
- **Several frontends, reloads and shared kernels.** A comm opened by the
  kernel reaches only the frontends connected at that time. A comm closed
  by a frontend without the extension is closed for all of them. After a
  reload, the panel is gone, and the R side learns it only at the next
  `View()`. A browser-opened comm, or a MIME output that opens the viewer,
  would handle these cases better.
- **JupyterLite.** Comms work in JupyterLite, but jdv's C code would need an
  emscripten-forge build of the package.
- **Packaging.** The extension is loaded from source with the Plugin
  Playground. A prebuilt extension, as a Python wheel, is the next step. It
  would also bundle Apache Arrow JS instead of loading it from the server's
  static files.
- **jdv's web viewer.** This preview shows a plain table. It doesn't sort,
  filter or browse resources. Reusing `server/web/` in the extension is
  the next question.
