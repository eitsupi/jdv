// End-to-end test of the JupyterLab viewer, with a real JupyterLab, the xeus-r
// kernel and a Python kernel. Run it with `pixi run e2e` from jupyterlab/;
// JDV_TEST_BROWSER must name a Chromium executable, as for the other browser
// tests of this repository.

import type { Page } from "@astral/astral";
import { operation } from "../../server/tests/astral_page.ts";
import {
  launchOwnedBrowser,
  phase,
} from "../../server/tests/bounded_browser.ts";
import {
  cleanupDeadline,
  finishIntegrationCleanup,
  removeCacheDirectory,
} from "../../server/tests/integration_cleanup.ts";
import { assert, assertEquals } from "../../server/tests/assert.ts";

const here = new URL("..", import.meta.url).pathname;
const vendor = new URL("../../server/web/vendor", import.meta.url).pathname;
const browserLibraries = Deno.env.get("JDV_TEST_BROWSER_LIBS");

const NATIVE = "native.ipynb";
const PYTHON = "python.ipynb";
const ADAPTER = 'source("R/jdv-jupyter.R")';
const NATIVE_CELLS = [
  // 0: without the extension, JupyterLab closes the comm unanswered.
  ADAPTER + '\nView(data.frame(value = 1:3), "No extension")',
  'stopifnot(identical(suppressMessages(jdv_jupyter_status()), "closed_unanswered"))',
  // 2: another embedded host keeps its session: View() refuses to replace it.
  "other <- jdv::jdv_register(data.frame(other = 1:2))\n" +
  "refused <- tryCatch(View(data.frame(value = 1)), jdv_jupyter_in_use = function(e) TRUE)\n" +
  'stopifnot(isTRUE(refused), identical(jdv::jdv_connection()$owner, "embedded"))\n' +
  "stopifnot(length(jdv::jdv_notifications()) == 2L)\n" +
  "jdv::jdv_disconnect()",
  // 3: a paged data frame.
  'View(data.frame(label = paste0("row", 1:25), value = 1:25), "Native grid")',
  // 4: an Arrow stream, which replaces the grid.
  'View(nanoarrow::as_nanoarrow_array_stream(data.frame(label = c("alpha", "beta"), value = c(11L, 22L))), "Native Arrow")',
  // 5: the kernel is busy when the viewer asks for its first page.
  'View(data.frame(label = paste0("late", 1:3), value = 1:3), "Busy kernel")\nSys.sleep(4)',
  // 6: the panel of cell 5 has been closed by then.
  'stopifnot(identical(jdv_jupyter_status(), "closed"))',
];
const PYTHON_CELLS = [
  'exec(open("python/jdv_python_peer.py").read())\n' +
  'view_rows("Python peer", ["label", "value"], [["alpha", 11], ["beta", 22]])',
];

function notebook(cells: string[], kernel: string, language: string) {
  return JSON.stringify({
    cells: cells.map((source, i) => ({
      cell_type: "code",
      id: `cell-${i}`,
      metadata: {},
      execution_count: null,
      outputs: [],
      source,
    })),
    metadata: {
      kernelspec: { display_name: kernel, language, name: kernel },
    },
    nbformat: 4,
    nbformat_minor: 5,
  });
}

function freePort() {
  const listener = Deno.listen({ hostname: "127.0.0.1", port: 0 });
  const port = (listener.addr as Deno.NetAddr).port;
  listener.close();
  return port;
}

async function run<T>(page: Page, expression: string): Promise<T> {
  return await operation(
    "lab evaluate",
    () => page.evaluate(expression) as Promise<T>,
    30_000,
  );
}

async function until<T>(
  page: Page,
  expression: string,
  timeoutMs = 30_000,
): Promise<T> {
  const deadline = Date.now() + timeoutMs;
  while (Date.now() < deadline) {
    // Dismiss JupyterLab's startup questions, such as news notifications.
    await run(
      page,
      `[...document.querySelectorAll('.jp-Dialog button, .jp-toast-button')]
        .find(b => b.textContent.trim() === 'No')?.click()`,
    );
    const value = await run<T>(page, expression);
    if (value) return value;
    await new Promise((resolve) => setTimeout(resolve, 200));
  }
  const text = await run<string>(page, "document.body.innerText.slice(-1500)");
  throw new Error(`Timed out waiting for ${expression}\n${text}`);
}

// The extension is loaded from its source with the Plugin Playground, as the
// README describes. A page reload unloads it.
async function loadExtension(page: Page) {
  await until(
    page,
    "Boolean(window.jupyterapp?.commands.hasCommand('plugin-playground:load-as-extension'))",
    60_000,
  );
  await run(
    page,
    `(async () => {
      await jupyterapp.restored;
      const editor = await jupyterapp.commands.execute('docmanager:open', {
        path: 'extension/index.ts', factory: 'Editor'
      });
      await editor.context.ready;
      jupyterapp.shell.activateById(editor.id);
      await jupyterapp.commands.execute('plugin-playground:load-as-extension');
      editor.dispose();
    })()`,
  );
  await until(page, "jupyterapp.isPluginActivated('jdv-jupyterlab:viewer')");
}

async function openNotebook(page: Page, name: string, path: string) {
  const kernel = await run<string | undefined>(
    page,
    `(async () => {
      window.${name} = await jupyterapp.commands.execute('docmanager:open', {
        path: ${JSON.stringify(path)}
      });
      await ${name}.sessionContext.ready;
      return ${name}.sessionContext.session?.kernel?.name;
    })()`,
  );
  assert(kernel, `${path} has no kernel`);
}

// Runs one cell and waits until it has finished, or only until it has
// started when `wait` is false.
async function runCell(page: Page, name: string, index: number, wait = true) {
  await run(
    page,
    `(async () => {
      jupyterapp.shell.activateById(${name}.id);
      ${name}.content.activeCellIndex = ${index};
      window.__jdvRun = jupyterapp.commands.execute('notebook:run-cell');
    })()`,
  );
  if (!wait) return;
  await run(page, "window.__jdvRun");
  await until(
    page,
    `(() => {
      const cell = ${name}.content.widgets[${index}];
      return cell.model.executionCount !== null &&
        ${name}.sessionContext.session?.kernel?.status === 'idle';
    })()`,
    60_000,
  );
  const errors = await run<string[]>(
    page,
    `${name}.content.widgets[${index}].model.outputs.toJSON()
      .filter(o => o.output_type === 'error').map(o => o.ename + ': ' + o.evalue)`,
  );
  assert(errors.length === 0, `cell ${index} of ${name}: ${errors.join("; ")}`);
}

// The newest viewer panel with this title, or undefined.
const viewer = (title: string) =>
  `([...document.querySelectorAll('.jdv-viewer')].filter(node =>
     jupyterapp.shell.widgets('main').some(w =>
       w.title.label === ${
    JSON.stringify(title)
  } && w.node.contains(node))).at(-1))`;

const viewerText = (title: string) =>
  `(() => { const node = ${
    viewer(title)
  }; return node ? node.textContent : ''; })()`;

Deno.test({
  name: "the JupyterLab viewer shows R and Python views",
  sanitizeOps: false,
  sanitizeResources: false,
  async fn() {
    const root = await Deno.makeTempDir({ prefix: "jdv-jupyterlab-e2e-" });
    const config = `${root}/.jupyter`;
    for (const dir of ["extension", "R", "python"]) {
      await Deno.mkdir(`${root}/${dir}`, { recursive: true });
      for await (const entry of Deno.readDir(`${here}${dir}`)) {
        if (entry.isFile) {
          await Deno.copyFile(
            `${here}${dir}/${entry.name}`,
            `${root}/${dir}/${entry.name}`,
          );
        }
      }
    }
    await Deno.writeTextFile(
      `${root}/${NATIVE}`,
      notebook(NATIVE_CELLS, "xr", "R"),
    );
    await Deno.writeTextFile(
      `${root}/${PYTHON}`,
      notebook(PYTHON_CELLS, "python3", "python"),
    );

    const port = freePort();
    const token = crypto.randomUUID();
    const lab = new Deno.Command("jupyter", {
      args: [
        "lab",
        "--no-browser",
        "--ServerApp.ip=127.0.0.1",
        `--ServerApp.port=${port}`,
        "--ServerApp.port_retries=0",
        `--ServerApp.root_dir=${root}`,
        `--ServerApp.extra_static_paths=${vendor}`,
        `--IdentityProvider.token=${token}`,
        "--LabApp.expose_app_in_browser=True",
      ],
      env: {
        JUPYTER_CONFIG_DIR: config,
        JUPYTER_RUNTIME_DIR: `${config}/runtime`,
      },
      stdin: "null",
      stdout: "null",
      stderr: "piped",
    }).spawn();
    const labLog: string[] = [];
    const logDrain = lab.stderr.pipeThrough(new TextDecoderStream())
      .pipeTo(
        new WritableStream({ write: (chunk) => void labLog.push(chunk) }),
      );

    let owned: Awaited<ReturnType<typeof launchOwnedBrowser>> | undefined;
    const failures: unknown[] = [];
    try {
      const url = `http://127.0.0.1:${port}`;
      await phase("JupyterLab start", async () => {
        while (true) {
          try {
            const response = await fetch(`${url}/api/status`, {
              headers: { Authorization: `token ${token}` },
            });
            await response.body?.cancel();
            if (response.ok) return;
          } catch {
            // Not listening yet.
          }
          await new Promise((resolve) => setTimeout(resolve, 300));
        }
      }, 60_000);

      owned = await launchOwnedBrowser({
        args: ["--no-sandbox", "--disable-dev-shm-usage"],
        ...(browserLibraries
          ? {
            env: {
              ...Deno.env.toObject(),
              LD_LIBRARY_PATH: browserLibraries,
            },
          }
          : {}),
      });
      const browser = owned.browser;
      await phase("JupyterLab scenario", async () => {
        const page = await browser.newPage(`${url}/lab?token=${token}`, {
          waitUntil: "none",
        });
        await until(page, "Boolean(window.jupyterapp)", 60_000);
        await run(page, "jupyterapp.restored");

        // Without the extension, the kernel learns that nobody answered.
        await openNotebook(page, "native", NATIVE);
        await runCell(page, "native", 0);
        await runCell(page, "native", 1);
        await runCell(page, "native", 2);
        assertEquals(
          await run(page, "document.querySelectorAll('.jdv-viewer').length"),
          0,
        );

        // Hold the Arrow loader and deliver each binary Comm message twice.
        // Both deliveries run before the first decode can resume.
        await run(
          page,
          `(() => {
          const kernel = native.sessionContext.session.kernel;
          const register = kernel.registerCommTarget.bind(kernel);
          kernel.registerCommTarget = (name, onOpen) => register(name, (comm, message) => {
            onOpen(comm, message);
            const receive = comm.onMsg;
            if (name === 'jdv.comm' && receive) {
              comm.onMsg = incoming => {
                receive(incoming);
                if (incoming.buffers?.length) {
                  receive(incoming);
                  window.__jdvBinaryDeliveries = (window.__jdvBinaryDeliveries ?? 0) + 1;
                }
              };
            }
          });

          const append = document.head.append.bind(document.head);
          document.head.append = (...nodes) => {
            if (nodes.some(node => node instanceof HTMLScriptElement &&
                  new URL(node.src).pathname.endsWith('/arrow-21.2.0.min.js'))) {
              window.__jdvReleaseArrow = () => {
                document.head.append = append;
                append(...nodes);
              };
            } else {
              append(...nodes);
            }
          };
        })()`,
        );
        await loadExtension(page);
        await run(page, `jupyterapp.shell.activateById(native.id)`);

        // A paged data frame: two pages.
        await runCell(page, "native", 3);
        await until(page, `${viewerText("Native grid")}.includes('row20')`);
        assert(
          !(await run<string>(page, viewerText("Native grid"))).includes(
            "row21",
          ),
        );
        await run(
          page,
          `${viewer("Native grid")}.querySelector('.jdv-viewer-next').click()`,
        );
        await until(page, `${viewerText("Native grid")}.includes('row25')`);

        // Close the first Arrow view during the held decode, then check that
        // duplicate replies append the next view's rows exactly once.
        await runCell(page, "native", 4);
        await until(
          page,
          "window.__jdvBinaryDeliveries === 1 && Boolean(window.__jdvReleaseArrow)",
        );
        await run(
          page,
          `(() => {
            window.__jdvClosedArrow = ${viewer("Native Arrow")};
            jupyterapp.shell.widgets('main').find(w => w.title.label === 'Native Arrow').dispose();
          })()`,
        );
        await runCell(page, "native", 4);
        await until(page, "window.__jdvBinaryDeliveries === 2");
        await run(page, "window.__jdvReleaseArrow()");
        await until(
          page,
          `${viewerText("Native Arrow")}.includes('beta') && ${
            viewerText("Native Arrow")
          }.includes('22')`,
        );
        assertEquals(
          await run(
            page,
            `${viewer("Native Arrow")}.querySelectorAll('tbody tr').length`,
          ),
          2,
        );
        assertEquals(
          await run(
            page,
            "window.__jdvClosedArrow.querySelectorAll('tbody tr').length",
          ),
          0,
        );
        const arrowText = await run<string>(page, viewerText("Native Arrow"));
        assert(
          arrowText.includes("alpha") && arrowText.includes("11"),
          arrowText,
        );
        await until(
          page,
          `${viewerText("Native grid")}.includes('Run View() again') && !${
            viewer("Native grid")
          }?.querySelector('tbody td')`,
        );

        // A busy kernel: the viewer says so, then gets its page.
        await runCell(page, "native", 5, false);
        await until(
          page,
          `${viewerText("Busy kernel")}.includes('The kernel is busy')`,
        );
        await until(
          page,
          `${viewerText("Busy kernel")}.includes('late3')`,
          30_000,
        );

        // Closing the panel closes the comm, and ends the R session.
        await run(
          page,
          `jupyterapp.shell.widgets('main').find(w => w.title.label === 'Busy kernel').dispose()`,
        );
        await runCell(page, "native", 6);

        // A restart stops the viewer and clears its rows.
        await runCell(page, "native", 4);
        await until(page, `${viewerText("Native Arrow")}.includes('alpha')`);
        await run(page, "native.sessionContext.restartKernel()");
        await until(
          page,
          `(() => {
            const nodes = [...document.querySelectorAll('.jdv-viewer-stopped')];
            return nodes.length > 0 && nodes.every(n => !n.querySelector('tbody td'));
          })()`,
        );

        // The Python peer uses the same frontend.
        await openNotebook(page, "python", PYTHON);
        await runCell(page, "python", 0);
        await until(
          page,
          `${viewerText("Python peer")}.includes('beta') && ${
            viewerText("Python peer")
          }.includes('22')`,
        );

        // Saved notebooks hold the code only.
        await run(page, "native.context.save()");
        await run(page, "python.context.save()");
        for (
          const [path, cells] of [[NATIVE, NATIVE_CELLS], [
            PYTHON,
            PYTHON_CELLS,
          ]] as const
        ) {
          const saved = JSON.parse(await Deno.readTextFile(`${root}/${path}`));
          assertEquals(
            saved.cells.map((c: { source: string | string[] }) =>
              Array.isArray(c.source) ? c.source.join("") : c.source
            ),
            [...cells],
          );
          for (const cell of saved.cells) {
            assert(cell.outputs.length === 0, `${path} outputs`);
            assertEquals(Object.keys(cell.metadata), []);
          }
          assert(
            Object.keys(saved.metadata).every((key) =>
              ["kernelspec", "language_info"].includes(key)
            ),
            `${path} metadata: ${JSON.stringify(saved.metadata)}`,
          );
        }

        // A reload unloads the Playground extension and the open viewers.
        // After loading it again, View() works on the same kernel.
        await run(page, "location.reload()");
        await until(page, "Boolean(window.jupyterapp)", 60_000);
        await run(page, "jupyterapp.restored");
        await loadExtension(page);
        for (const widget of ["native", "python"]) {
          await run(page, `window.${widget} = undefined`);
        }
        await openNotebook(page, "native", NATIVE);
        await runCell(page, "native", 0);
        await runCell(page, "native", 4);
        await until(page, `${viewerText("Native Arrow")}.includes('beta')`);

        // Reopened without a kernel, the notebook shows no viewer data.
        await run(
          page,
          `(() => {
            for (const w of [...jupyterapp.shell.widgets('main')]) w.dispose();
          })()`,
        );
        const offline = await run(
          page,
          `(async () => {
            const notebook = await jupyterapp.commands.execute('docmanager:open', {
              path: ${JSON.stringify(NATIVE)}, factory: 'Notebook',
              kernelPreference: { shouldStart: false, shouldReuse: false }
            });
            await notebook.sessionContext.ready;
            return { kernel: Boolean(notebook.sessionContext.session?.kernel),
                     viewer: Boolean(document.querySelector('.jdv-viewer tbody td')) };
          })()`,
        );
        assertEquals(offline, { kernel: false, viewer: false });
      }, 300_000);
    } catch (error) {
      failures.push(error);
      console.error(labLog.join("").slice(-4000));
    } finally {
      await finishIntegrationCleanup([
        () => owned?.close(),
        async () => {
          try {
            lab.kill("SIGTERM");
          } catch {
            // Already exited.
          }
          await cleanupDeadline(lab.status, 20_000, "JupyterLab did not stop.");
        },
        () =>
          cleanupDeadline(
            logDrain,
            5_000,
            "JupyterLab log drain did not finish.",
          ),
        () => removeCacheDirectory(root),
      ], failures);
    }
    if (failures.length) throw failures[0];
  },
});
