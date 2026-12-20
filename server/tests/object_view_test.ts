import { assertEquals } from "./assert.ts";
import {
  displayableChoices,
  isTruncated,
  languageOf,
  objectViewState,
  representationsProblem,
  selectChoice,
  typeLabel,
} from "../web/object_view.js";

type Json = Record<string, unknown>;

function descriptor(representations: unknown, extra: Json = {}): Json {
  return {
    view: "v-1",
    generation: 1,
    kind: "object",
    access: "snapshot",
    encoding: "jdv-json",
    representations,
    ...extra,
  };
}

const source = {
  type: "jdv.source",
  media_type: "text/plain",
  data: "function(x) x + 1",
  metadata: { language: "r" },
};

Deno.test("object view format: unknown access or encoding is unsupported", () => {
  assertEquals(objectViewState(descriptor([source])).status, "displayable");
  for (
    const extra of [
      { access: "paged" },
      { access: undefined },
      { encoding: "arrow-ipc" },
      { kind: "tree" },
    ]
  ) {
    assertEquals(
      objectViewState(descriptor([source], extra)),
      { status: "unsupported" },
    );
  }
  assertEquals(objectViewState(null), { status: "unsupported" });
});

Deno.test("the first displayable representation is the default", () => {
  const representations = [
    { type: "acme.a", media_type: "image/png", data: "iVBOR" },
    { type: "acme.b", media_type: "text/plain", data: "b" },
    { type: "acme.a", media_type: "text/plain", data: "a" },
  ];
  const state = objectViewState(descriptor(representations));
  if (state.status !== "displayable") throw new Error(state.status);
  // Types are offered in the order they first have a displayable
  // representation, so B comes before A.
  assertEquals(state.choices.map((choice: Json) => choice.data), ["b", "a"]);
  assertEquals(selectChoice(state.choices).data, "b");
  assertEquals(selectChoice(state.choices, "acme.a").data, "a");
  assertEquals(selectChoice(state.choices, "acme.gone").data, "b");
});

Deno.test("each type offers its first displayable representation", () => {
  const choices = displayableChoices([
    { type: "jdv.text", media_type: "text/html", data: "<b>x</b>" },
    { type: "jdv.text", media_type: "text/plain", data: "x" },
    { type: "jdv.source", media_type: "text/plain", data: "y" },
    { type: "jdv.source", media_type: "text/x-other", data: "z" },
  ]);
  assertEquals(choices.map((choice: Json) => [choice.type, choice.data]), [
    ["jdv.text", "x"],
    ["jdv.source", "y"],
  ]);
});

Deno.test("unknown types and media types are accepted without reading data", () => {
  const representations = [
    { type: "acme.chart", media_type: "application/vnd.acme+json", data: null },
    { type: "acme.chart", media_type: "image/svg+xml", data: { any: [1] } },
    { type: "jdv.future", media_type: "text/plain", data: "future" },
    {
      type: "acme.note",
      media_type: "text/plain",
      data: "note",
      metadata: { language: "AcmeQL", extension: { nested: true } },
      extra_field: 1,
    },
  ];
  assertEquals(representationsProblem(representations), null);
  const state = objectViewState(descriptor(representations));
  if (state.status !== "displayable") throw new Error(state.status);
  assertEquals(state.choices.map((choice: Json) => choice.type), [
    "jdv.future",
    "acme.note",
  ]);
});

Deno.test("invalid representations make the descriptor invalid", () => {
  const plain = { type: "jdv.text", media_type: "text/plain", data: "x" };
  const cases: [unknown, string][] = [
    [undefined, "it has no representations"],
    [[], "it has no representations"],
    [{}, "it has no representations"],
    [[null], "a representation is not an object"],
    [[["x"]], "a representation is not an object"],
    [[{ ...plain, type: "jdv" }], "a representation type is not valid"],
    [[{ ...plain, type: "Jdv.text" }], "a representation type is not valid"],
    [[{ ...plain, type: "jdv..text" }], "a representation type is not valid"],
    [[{ ...plain, type: "jdv.text\n" }], "a representation type is not valid"],
    [
      [{ ...plain, type: `a.${"b".repeat(127)}` }],
      "a representation type is not valid",
    ],
    [[{ ...plain, type: 1 }], "a representation type is not valid"],
    [
      [{ ...plain, media_type: "text/plain; charset=utf-8" }],
      "a representation media type is not valid",
    ],
    [
      [{ ...plain, media_type: "Text/Plain" }],
      "a representation media type is not valid",
    ],
    [
      [{ ...plain, media_type: "text" }],
      "a representation media type is not valid",
    ],
    [
      [{ ...plain, media_type: "text/plain\n" }],
      "a representation media type is not valid",
    ],
    [
      [{ type: "jdv.text", media_type: "text/plain" }],
      "a representation has no data",
    ],
    [
      [plain, { type: "acme.x", media_type: "image/png" }],
      "a representation has no data",
    ],
    [
      [{ ...plain, data: 1 }],
      "a plain text representation does not hold a string",
    ],
    [
      [{ ...plain, data: null }],
      "a plain text representation does not hold a string",
    ],
    [
      [{ ...plain, metadata: null }],
      "representation metadata is not an object",
    ],
    [[{ ...plain, metadata: [] }], "representation metadata is not an object"],
    [
      [{ ...plain, metadata: { language: null } }],
      "a representation language is not valid",
    ],
    [
      [{ ...plain, metadata: { language: "" } }],
      "a representation language is not valid",
    ],
    [
      [{ ...plain, metadata: { language: "r lang" } }],
      "a representation language is not valid",
    ],
    [
      [{ ...plain, metadata: { language: "r\n" } }],
      "a representation language is not valid",
    ],
    [
      [{ ...plain, metadata: { language: "x".repeat(65) } }],
      "a representation language is not valid",
    ],
    [
      [{ ...plain, metadata: { language: "é" } }],
      "a representation language is not valid",
    ],
    [
      [{ ...plain, metadata: { truncated: "yes" } }],
      "a representation truncated flag is not a Boolean",
    ],
    [
      [{ ...plain, metadata: { truncated: null } }],
      "a representation truncated flag is not a Boolean",
    ],
    // Metadata and duplicates are checked on representations the viewer does
    // not display too.
    [
      [plain, {
        type: "acme.x",
        media_type: "image/png",
        data: "",
        metadata: { truncated: 1 },
      }],
      "a representation truncated flag is not a Boolean",
    ],
    [
      [plain, { type: "acme.x", media_type: "image/png", data: "" }, {
        type: "acme.x",
        media_type: "image/png",
        data: "",
      }],
      "two representations have the same type and media type",
    ],
    [
      [plain, { ...plain, data: "y" }],
      "two representations have the same type and media type",
    ],
    [
      [{ type: "acme.x", media_type: "image/png", data: "" }],
      "no representation is plain text",
    ],
  ];
  for (const [representations, problem] of cases) {
    assertEquals(
      { representations, problem: representationsProblem(representations) },
      { representations, problem },
    );
    assertEquals(objectViewState(descriptor(representations)), {
      status: "invalid",
      problem,
    });
  }
});

Deno.test("labels, language, and truncation come from the representation", () => {
  assertEquals(typeLabel("jdv.source"), "Source");
  assertEquals(typeLabel("jdv.text"), "Text");
  assertEquals(typeLabel("acme.note"), "acme.note");
  assertEquals(languageOf(source), "r");
  assertEquals(languageOf({ ...source, metadata: undefined }), null);
  assertEquals(isTruncated(source), false);
  assertEquals(
    isTruncated({ ...source, metadata: { truncated: true } }),
    true,
  );
  assertEquals(
    isTruncated({ ...source, metadata: { truncated: false } }),
    false,
  );
});
