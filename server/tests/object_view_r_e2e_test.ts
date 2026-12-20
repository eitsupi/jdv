import type { Page } from "@astral/astral";
import { assert, assertEquals } from "./assert.ts";
import {
  clickButton,
  collectPageErrors,
  evaluate,
  waitFor,
} from "./astral_page.ts";
import { launchOwnedBrowser, phase } from "./bounded_browser.ts";
import {
  assertServerReleased,
  cleanupDeadline,
  finishIntegrationCleanup,
  finishRFixture,
  fixturePid,
  ProcessLines,
  removeCacheDirectory,
} from "./integration_cleanup.ts";
import { startServer } from "../main.ts";

const testLibrary = Deno.env.get("JDV_TEST_R_LIB")?.trim();
const browserExecutable = Deno.env.get("JDV_TEST_BROWSER");
const browserLibraryPath = Deno.env.get("JDV_TEST_BROWSER_LIBS");

declare const document: {
  querySelector(selector: string): {
    textContent: string | null;
    hidden: boolean;
  } | null;
  querySelectorAll(selector: string): { textContent: string | null }[];
};

function shown() {
  const get = (selector: string) => document.querySelector(selector);
  return {
    objectHidden: get("#object-viewer")?.hidden ?? null,
    objectTitle: get("#object-title")?.textContent ?? null,
    content: get("#object-content")?.textContent ?? null,
    type: get("#object-type")?.hidden
      ? null
      : get("#object-type")?.textContent ?? null,
    language: get("#object-language")?.hidden
      ? null
      : get("#object-language")?.textContent ?? null,
    parentReturnHidden: get("#object-parent-return")?.hidden ?? null,
    treeHidden: get("#tree-viewer")?.hidden ?? null,
    treeTitle: get("#tree-title")?.textContent ?? null,
    breadcrumb: Array.from(document.querySelectorAll("#view-breadcrumb li"))
      .map((item) => item.textContent),
  };
}

Deno.test({
  name: "R opens functions as object views for a host found through discovery",
  sanitizeOps: false,
  sanitizeResources: false,
  async fn() {
    // A short directory keeps the Unix-domain socket path within its limit.
    const cacheRoot = await Deno.makeTempDir({
      prefix: "jdv-object-r-",
      ...(Deno.build.os === "darwin" ? { dir: "/tmp" } : {}),
    });
    const cacheDir = `${cacheRoot}/jdv`;
    const scriptPath = `${cacheRoot}/object-view.R`;
    const donePath = `${cacheRoot}/finish-r-loop`;
    // The default listener is a Unix-domain socket or a named pipe, so the
    // producer uses the view kinds the discovery file declares.
    const server = await phase(
      "HTTP server startup",
      () => startServer({ mode: "default", httpPort: 0, cacheDir }),
    );
    const rEnv = Deno.env.toObject();
    for (
      const name of [
        "JDV_ADDRESS",
        "JDV_DISCOVERY_PATH",
        "JDV_CACHE_DIR",
        "R_PROFILE_USER",
        "R_ENVIRON_USER",
      ]
    ) delete rEnv[name];
    if (testLibrary) rEnv.R_LIBS_USER = testLibrary;
    const source = [
      "args <- commandArgs(trailingOnly = TRUE)",
      "done_path <- args[[1L]]",
      "options(jdv.discovery_path = args[[2L]])",
      "library(jdv)",
      "increment <- function(x) {",
      "  x + 1",
      "}",
      "holder <- list(double = function(y) y * 2, values = 1:3)",
      "print_calls <- 0L",
      "print.e2e_shown <- function(x, ...) {",
      "  print_calls <<- print_calls + 1L",
      '  cat("print call", print_calls, "\\n")',
      "  invisible(x)",
      "}",
      'e2e_target <- structure(list(), class = "e2e_shown")',
      'function_id <- jdv_view(increment, title = "increment")',
      'tree_id <- jdv_view(holder, title = "holder")',
      'cat("READY\\t", function_id, "\\t", tree_id, "\\t", Sys.getpid(), "\\n", sep = "")',
      "flush.console()",
      "repeat {",
      "  jdv_rpc(NULL)",
      "  if (file.exists(done_path)) break",
      "  Sys.sleep(0.01)",
      "}",
      'cat("CLOSED\\n")',
      "flush.console()",
    ].join("\n");
    await Deno.writeTextFile(scriptPath, source);
    let rChild: Deno.ChildProcess | undefined;
    let owned: Awaited<ReturnType<typeof launchOwnedBrowser>> | undefined;
    let page: Page | undefined;
    const originalFailure: unknown[] = [];
    let outputReader: ReadableStreamDefaultReader<Uint8Array> | undefined;
    let stderrOutput: Promise<string> | undefined;
    let rPid: number | undefined;
    try {
      rChild = new Deno.Command("Rscript", {
        args: ["--vanilla", scriptPath, donePath, server.discoveryPath],
        // The child gets only rEnv, so a JDV_ADDRESS of the test runner
        // cannot take precedence over the discovery file.
        clearEnv: true,
        env: rEnv,
        stdout: "piped",
        stderr: "piped",
      }).spawn();
      outputReader = rChild.stdout.getReader();
      stderrOutput = new Response(rChild.stderr).text();
      const lines = new ProcessLines(outputReader);
      const readyLine = await lines.read(30_000);
      if (!readyLine?.startsWith("READY\t")) {
        throw new Error(
          `R object fixture did not start. Output: ${
            readyLine ?? "<timeout>"
          }\n${await cleanupDeadline(stderrOutput, 5_000, "stderr").catch(() =>
            ""
          )}`,
        );
      }
      rPid = fixturePid(readyLine.split("\t")[3]);

      // The browser connects after the views were opened and receives them in
      // its welcome message.
      owned = await launchOwnedBrowser({
        path: browserExecutable,
        args: ["--no-sandbox"],
        ...(browserLibraryPath
          ? {
            env: {
              ...Deno.env.toObject(),
              LD_LIBRARY_PATH: browserLibraryPath,
            },
          }
          : {}),
      });
      const browser = owned.browser;
      await phase("R object view browser body", async () => {
        page = await browser.newPage("about:blank", { waitUntil: "none" });
        const pageErrors: string[] = [];
        collectPageErrors(page, pageErrors);
        await phase(
          "navigate to viewer",
          () => page!.goto(server.url, { waitUntil: "load" }),
          25_000,
        );
        await waitFor(
          page,
          () => document.querySelectorAll("#tables article").length === 2,
        );

        // Let the resource rows settle before locating the first button.
        // Their arrival can move the table list between pointer events.
        await waitFor(
          page,
          () =>
            Array.from(document.querySelectorAll("#resources .resource-label"))
              .some((label) => label.textContent === "e2e_target"),
        );
        await clickButton(
          page,
          "Open object",
          "#tables article",
          0,
          "increment",
        );
        await waitFor(
          page,
          () =>
            document.querySelector("#object-title")?.textContent ===
              "increment",
        );
        const top = await evaluate(page, shown);
        assertEquals(top.objectHidden, false);
        assertEquals(top.type, "Source");
        assertEquals(top.language, "r");
        assertEquals(top.parentReturnHidden, true);
        assert(
          top.content?.includes("x + 1") === true,
          `Unexpected source: ${top.content}`,
        );

        // A function inside a tree opens as an object view that returns to
        // its parent.
        await clickButton(page, "Open object", "#tables article", 0, "holder");
        await waitFor(
          page,
          () => document.querySelector("#tree-title")?.textContent === "holder",
        );
        await clickButton(
          page,
          "Open view",
          "#tree-child-list li",
          0,
          "double",
        );
        await waitFor(
          page,
          () =>
            document.querySelector("#object-viewer")?.hidden === false &&
            document.querySelector("#object-content")?.textContent?.includes(
                "y * 2",
              ) === true,
        );
        const child = await evaluate(page, shown);
        assertEquals(child.parentReturnHidden, false);
        assertEquals(child.breadcrumb.length, 2);
        assertEquals(child.breadcrumb[0], "holder");
        await clickButton(page, "Back to parent", "#object-viewer");
        await waitFor(
          page,
          () =>
            document.querySelector("#tree-viewer")?.hidden === false &&
            document.querySelector("#tree-title")?.textContent === "holder",
        );
        assertEquals((await evaluate(page, shown)).objectHidden, true);

        // The session offers the other displays as separate buttons. A tree
        // child function opens as a tree on request.
        await clickButton(
          page,
          "Open as tree",
          "#tree-child-list li",
          0,
          "double",
        );
        await waitFor(
          page,
          () =>
            document.querySelector("#tree-viewer")?.hidden === false &&
            document.querySelectorAll("#view-breadcrumb li").length === 2,
        );
        assertEquals((await evaluate(page, shown)).objectHidden, true);

        // The Resource Tree prints a binding once when asked.
        await clickButton(
          page,
          "Print (runs code)",
          "#resources .resource-row",
          0,
          "e2e_target",
        );
        await waitFor(
          page,
          () =>
            document.querySelector("#object-viewer")?.hidden === false &&
            document.querySelector("#object-content")?.textContent ===
              "print call 1 \n",
        );
        const printedView = await evaluate(page, shown);
        assertEquals([printedView.type, printedView.language], ["Text", null]);
        // Reconnect to the same session and open the cached snapshot.
        // The next explicit print also checks the counter in R.
        await page.goto(server.url, { waitUntil: "load" });
        await waitFor(
          page,
          () =>
            Array.from(document.querySelectorAll("#resources .resource-label"))
              .some((label) => label.textContent === "e2e_target"),
        );
        await clickButton(
          page,
          "Open object",
          "#tables article",
          0,
          "e2e_target",
        );
        await waitFor(
          page,
          () =>
            document.querySelector("#object-content")?.textContent ===
              "print call 1 \n",
        );
        await clickButton(
          page,
          "Print (runs code)",
          "#resources .resource-row",
          0,
          "e2e_target",
        );
        await waitFor(
          page,
          () =>
            document.querySelector("#object-content")?.textContent ===
              "print call 2 \n",
        );
        // The default Open of a function shows its source, and the tree
        // display its structure.
        await clickButton(
          page,
          "Open",
          "#resources .resource-row",
          0,
          "increment",
        );
        await waitFor(
          page,
          () =>
            document.querySelector("#object-viewer")?.hidden === false &&
            document.querySelector("#object-content")?.textContent?.includes(
                "x + 1",
              ) === true,
        );
        await clickButton(
          page,
          "Open as tree",
          "#resources .resource-row",
          0,
          "increment",
        );
        await waitFor(
          page,
          () =>
            document.querySelector("#tree-viewer")?.hidden === false &&
            document.querySelector("#tree-title")?.textContent === "increment",
        );
        assertEquals(pageErrors, []);
      });
    } catch (error) {
      originalFailure.push(error);
      throw error;
    } finally {
      await finishIntegrationCleanup([
        () => page?.close(),
        () => owned?.close(),
        () =>
          rChild && stderrOutput
            ? finishRFixture(rChild, donePath, stderrOutput, rPid)
            : undefined,
        () =>
          outputReader
            ? cleanupDeadline(
              outputReader.cancel(),
              5_000,
              "R stdout cancellation timed out.",
            )
            : undefined,
        () => outputReader?.releaseLock(),
        () => phase("HTTP server shutdown", () => server.close(), 5_000),
        () => assertServerReleased(server),
        () => removeCacheDirectory(cacheRoot),
      ], originalFailure);
    }
  },
});
