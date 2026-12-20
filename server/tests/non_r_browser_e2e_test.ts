import type { Page } from "@astral/astral";
import {
  clickButton,
  collectPageErrors,
  evaluate,
  evaluateElement,
  selectOption,
  text,
  texts,
  waitFor,
  waitForSelector,
} from "./astral_page.ts";
import { launchOwnedBrowser, phase } from "./bounded_browser.ts";
import { finishIntegrationCleanup } from "./integration_cleanup.ts";
import { assert, assertEquals } from "./assert.ts";
import { NonRProducerHarness } from "./fixtures/non_r_producer.ts";

const browserExecutable = Deno.env.get("JDV_TEST_BROWSER");
const browserLibraryPath = Deno.env.get("JDV_TEST_BROWSER_LIBS");
type BrowserDocument = {
  querySelector(selector: string): {
    textContent: string | null;
    disabled?: boolean;
  } | null;
  querySelectorAll(selector: string): unknown[];
};

Deno.test({
  name:
    "non-R producer renders sequential Arrow and jdv-json grids in Chromium",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const harness = await NonRProducerHarness.start();
    let owned: Awaited<ReturnType<typeof launchOwnedBrowser>> | undefined;
    let page: Page | undefined;
    const pageErrors: string[] = [];

    try {
      await harness.producer.openSequential();
      await harness.producer.openSnapshot();
      await harness.producer.openRandom();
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
      await phase("non-R browser test body", async () => {
        page = await browser.newPage("about:blank", { waitUntil: "none" });
        collectPageErrors(page, pageErrors);
        await phase(
          "navigate to non-R fixture",
          () => page!.goto(harness.url, { waitUntil: "load" }),
          25_000,
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument })
              .document;
          return document.querySelectorAll("#tables article").length === 3;
        });

        await clickButton(
          page,
          "Open view",
          "#tables article",
          0,
          "Sequential fixture",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument })
              .document;
          return document.querySelector("#table-title")?.textContent ===
            "Sequential fixture";
        });
        await clickButton(page, "Load next", "#sequential-controls");
        try {
          await waitForSelector(
            page,
            '.tabulator-row [tabulator-field="c0"]',
          );
        } catch (error) {
          throw new Error(
            `${error}\nstatus: ${await text(
              page,
              "#status",
            )}\nmeta: ${await text(
              page,
              "#table-meta",
            )}\nprogress: ${await text(
              page,
              "#sequential-progress",
            )}\nnotice: ${await text(
              page,
              "#sequential-notice",
            )}\nwarnings: ${await text(page, "#warnings")}\nrows: ${
              JSON.stringify(await texts(page, ".tabulator-row"))
            }\ncolumns: ${
              JSON.stringify(await texts(page, ".tabulator-col"))
            }` +
              `\npage errors: ${pageErrors.join("; ")}`,
          );
        }
        assertEquals(
          (await text(page, '.tabulator-row [tabulator-field="c0"]'))
            ?.replace("Inspect", ""),
          "1",
        );
        await clickButton(page, "Load next", "#sequential-controls");
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument })
              .document;
          return document.querySelectorAll(
            '.tabulator-row [tabulator-field="c0"]',
          ).length === 3;
        });
        assertEquals(
          (await texts(page, '.tabulator-row [tabulator-field="c0"]')).map(
            (value) => value.replace("Inspect", ""),
          ),
          ["1", "2", "3"],
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelector("#sequential-next")?.disabled ===
            false;
        });
        await clickButton(page, "Load next", "#sequential-controls");
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument })
              .document;
          return document.querySelector("#sequential-progress")?.textContent
            ?.includes("end of stream") === true;
        });
        assert(
          (await text(page, "#sequential-progress"))?.includes("3 rows seen"),
          "The sequential grid should report all rows after reaching EOF.",
        );
        assert(
          (await text(page, "#sequential-progress"))?.includes("end of stream"),
          "The sequential grid should report EOF in its progress status.",
        );
        assertEquals(
          await evaluateElement(
            page,
            "#sequential-next",
            (element: { disabled: boolean }) => element.disabled,
          ),
          true,
        );

        await clickButton(
          page,
          "Open view",
          "#tables article",
          0,
          "Snapshot fixture",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument })
              .document;
          return document.querySelector("#table-title")?.textContent ===
            "Snapshot fixture";
        });
        await waitForSelector(
          page,
          '.tabulator-row [tabulator-field="c0"]',
        );
        assertEquals(
          await text(page, '.tabulator-row [tabulator-field="c0"]'),
          "10",
        );

        await clickButton(
          page,
          "Open view",
          "#tables article",
          0,
          "Random fixture",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument })
              .document;
          return document.querySelector("#table-title")?.textContent ===
            "Random fixture";
        });
        await waitForSelector(
          page,
          '.tabulator-row [tabulator-field="c0"]',
        );
        assertEquals(
          await text(page, '.tabulator-row [tabulator-field="c0"]'),
          "10",
        );
      });

      assertEquals(pageErrors, []);
    } finally {
      await finishIntegrationCleanup([
        () => page?.close(),
        () => owned?.close(),
        () => harness.close(),
      ]);
    }
  },
});

type ObjectDocument = {
  querySelector(selector: string): {
    textContent: string | null;
    hidden: boolean;
    childElementCount: number;
    value?: string;
  } | null;
  querySelectorAll(selector: string): { textContent: string | null }[];
};

function objectState() {
  const document = (globalThis as unknown as { document: ObjectDocument })
    .document;
  const get = (selector: string) => document.querySelector(selector);
  return {
    viewerHidden: get("#object-viewer")?.hidden ?? null,
    title: get("#object-title")?.textContent ?? null,
    content: get("#object-content")?.textContent ?? null,
    contentHidden: get("#object-content")?.hidden ?? null,
    contentElements: get("#object-content")?.childElementCount ?? null,
    choices: Array.from(document.querySelectorAll("#object-choice option"))
      .map((option) => option.textContent),
    choiceHidden: get("#object-choice")?.hidden ?? null,
    choice: get("#object-choice")?.value ?? null,
    type: get("#object-type")?.hidden ? null : get("#object-type")?.textContent,
    language: get("#object-language")?.hidden
      ? null
      : get("#object-language")?.textContent,
    truncated: get("#object-truncated")?.hidden === false,
    controlsDisplay: (globalThis as unknown as {
      getComputedStyle(element: unknown): { display: string };
    }).getComputedStyle(get("#object-controls")).display,
    error: get("#object-error")?.hidden
      ? null
      : get("#object-error")?.textContent,
    injected: (globalThis as unknown as { __jdvInjected?: number })
      .__jdvInjected ?? null,
  };
}

Deno.test({
  name: "non-R producer object views render as text, switch, and close",
  sanitizeOps: false,
  sanitizeResources: false,
  fn: async () => {
    const harness = await NonRProducerHarness.start({
      viewKinds: ["grid", "tree", "object"],
    });
    let owned: Awaited<ReturnType<typeof launchOwnedBrowser>> | undefined;
    let page: Page | undefined;
    const pageErrors: string[] = [];
    const markup =
      '<b>bold</b><img src=x onerror="globalThis.__jdvInjected = 1">' +
      "<script>globalThis.__jdvInjected = 2</script>";

    try {
      harness.producer.openObject("fixture-object", "Fixture function", [
        // A media type the viewer does not display is skipped, whatever its
        // data is.
        { type: "acme.chart", media_type: "image/png", data: { any: true } },
        { type: "acme.note", media_type: "text/plain", data: markup },
        {
          type: "jdv.source",
          media_type: "text/plain",
          data: "function(x) {\n  x + 1\n}",
          metadata: { language: "r" },
        },
        {
          type: "jdv.text",
          media_type: "text/plain",
          data: "first lines",
          metadata: { truncated: true },
        },
      ], {
        refreshed: (generation) =>
          generation === 3
            ? [{ type: "jdv.source", media_type: "text/plain", data: "v3" }]
            : generation === 5
            ? [{ type: "acme.chart", media_type: "image/png", data: "" }]
            : [
              {
                type: "jdv.source",
                media_type: "text/plain",
                data: `v${generation}`,
              },
              {
                type: "jdv.text",
                media_type: "text/plain",
                data: `text v${generation}`,
              },
            ],
      });
      harness.producer.openObject("fixture-invalid", "Invalid object", [
        { type: "acme.chart", media_type: "image/png", data: "" },
      ]);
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
      await phase("non-R object view test body", async () => {
        page = await browser.newPage("about:blank", { waitUntil: "none" });
        collectPageErrors(page, pageErrors);
        await phase(
          "navigate to non-R fixture",
          () => page!.goto(harness.url, { waitUntil: "load" }),
          25_000,
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelectorAll("#tables article").length === 2;
        });
        assertEquals(await texts(page, "#tables article p"), [
          "Object view · acme.note, Source, Text · fixture.python:compat-1",
          "Object view · cannot be displayed · fixture.python:compat-1",
        ]);

        await clickButton(
          page,
          "Open object",
          "#tables article",
          0,
          "Fixture function",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelector("#object-title")?.textContent ===
            "Fixture function";
        });
        // The first displayable representation is shown as text: the markup
        // creates no element and runs nothing.
        assertEquals(await evaluate(page, objectState), {
          viewerHidden: false,
          title: "Fixture function",
          content: markup,
          contentHidden: false,
          contentElements: 0,
          choices: ["acme.note", "Source", "Text"],
          choiceHidden: false,
          choice: "acme.note",
          type: null,
          language: null,
          truncated: false,
          controlsDisplay: "flex",
          error: null,
          injected: null,
        });

        await selectOption(page, "#object-choice", "jdv.source");
        const source = await evaluate(page, objectState);
        assertEquals(
          [source.content, source.language, source.truncated],
          ["function(x) {\n  x + 1\n}", "r", false],
        );
        await selectOption(page, "#object-choice", "jdv.text");
        const text = await evaluate(page, objectState);
        assertEquals(
          [text.content, text.language, text.truncated],
          ["first lines", null, true],
        );
        // Showing and switching sent no request to the producer.
        assertEquals(harness.producer.objectRequests, []);

        // A refresh keeps the type the user picked while it is offered.
        await clickButton(
          page,
          "Refresh",
          "#tables article",
          0,
          "Fixture function",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelector("#object-content")?.textContent ===
            "text v2";
        });
        const refreshed = await evaluate(page, objectState);
        assertEquals(
          [refreshed.choices, refreshed.choice, refreshed.truncated],
          [["Source", "Text"], "jdv.text", false],
        );
        // When it is gone, the new default is shown and the single type is
        // labelled without a selector.
        await clickButton(
          page,
          "Refresh",
          "#tables article",
          0,
          "Fixture function",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelector("#object-content")?.textContent ===
            "v3";
        });
        const single = await evaluate(page, objectState);
        assertEquals(
          [single.choiceHidden, single.type, single.language],
          [true, "Source", null],
        );

        // The type picked before generation 3 dropped it is not restored when
        // generation 4 offers it again.
        await clickButton(
          page,
          "Refresh",
          "#tables article",
          0,
          "Fixture function",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelector("#object-content")?.textContent ===
            "v4";
        });
        const reoffered = await evaluate(page, objectState);
        assertEquals(
          [reoffered.choices, reoffered.choice, reoffered.controlsDisplay],
          [["Source", "Text"], "jdv.source", "flex"],
        );
        // An invalid generation also forgets the picked type.
        await selectOption(page, "#object-choice", "jdv.text");
        await clickButton(
          page,
          "Refresh",
          "#tables article",
          0,
          "Fixture function",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelector("#object-error")?.textContent ===
            "This object view cannot be displayed: no representation is plain text.";
        });
        assertEquals(
          (await evaluate(page, objectState)).controlsDisplay,
          "none",
        );
        await clickButton(
          page,
          "Refresh",
          "#tables article",
          0,
          "Fixture function",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelector("#object-content")?.textContent ===
            "v6";
        });
        const afterInvalid = await evaluate(page, objectState);
        assertEquals(
          [
            afterInvalid.choice,
            afterInvalid.error,
            afterInvalid.controlsDisplay,
          ],
          ["jdv.source", null, "flex"],
        );

        // An invalid descriptor shows an error instead of content, and the
        // controls of the previous view are not left above it.
        await clickButton(
          page,
          "Open object",
          "#tables article",
          0,
          "Invalid object",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelector("#object-title")?.textContent ===
            "Invalid object";
        });
        const invalid = await evaluate(page, objectState);
        assertEquals(
          [
            invalid.error,
            invalid.content,
            invalid.contentHidden,
            invalid.controlsDisplay,
          ],
          [
            "This object view cannot be displayed: no representation is plain text.",
            "",
            true,
            "none",
          ],
        );
        // A displayable view shows its controls again.
        await clickButton(
          page,
          "Open object",
          "#tables article",
          0,
          "Fixture function",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelector("#object-content")?.textContent ===
            "v6";
        });
        assertEquals(
          (await evaluate(page, objectState)).controlsDisplay,
          "flex",
        );
        // Both can be closed from the list, which removes them.
        await clickButton(
          page,
          "Close view",
          "#tables article",
          0,
          "Invalid object",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelectorAll("#tables article").length === 1;
        });
        // Closing another view keeps the selected one.
        const kept = await evaluate(page, objectState);
        assertEquals([kept.viewerHidden, kept.content], [false, "v6"]);
        await clickButton(
          page,
          "Close view",
          "#tables article",
          0,
          "Fixture function",
        );
        await waitFor(page, () => {
          const document =
            (globalThis as unknown as { document: BrowserDocument }).document;
          return document.querySelectorAll("#tables article").length === 0;
        });
        assertEquals((await evaluate(page, objectState)).viewerHidden, true);
        assertEquals(
          harness.producer.objectRequests.map((request) =>
            `${request.view} ${request.method} ${request.params.generation}`
          ),
          [
            "fixture-object view/refresh 1",
            "fixture-object view/refresh 2",
            "fixture-object view/refresh 3",
            "fixture-object view/refresh 4",
            "fixture-object view/refresh 5",
            "fixture-invalid view/close 1",
            "fixture-object view/close 6",
          ],
        );
      });

      assertEquals(pageErrors, []);
    } finally {
      await finishIntegrationCleanup([
        () => page?.close(),
        () => owned?.close(),
        () => harness.close(),
      ]);
    }
  },
});
