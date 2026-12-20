import { assert, assertEquals } from "./assert.ts";
import {
  beginOpen,
  beginStaleRecovery,
  canExpand,
  canOpen,
  closeExplorer,
  collapse,
  createExplorer as createTypedExplorer,
  createResourceViewTracker,
  declaresResources,
  endOpen,
  expand,
  failLoad,
  finishLoad,
  hasMore,
  hiddenCount,
  isFetching,
  isStale,
  markChanged,
  nodeFor as typedNodeFor,
  nodeIdOf,
  normalizeKind,
  openParams,
  refreshAll,
  refreshDue,
  restartExplorer,
  rowLabel,
  rowSummaryText,
  startLoad,
  visibleChildren,
} from "../web/resource_tree.js";

// deno-lint-ignore no-explicit-any
type Any = any;
const nodeFor = (...args: Any[]): Any => (typedNodeFor as Any)(...args);
const createExplorer = (options: Any = {}): Any => createTypedExplorer(options);

const entry = (
  id: string | undefined,
  extra: Record<string, unknown> = {},
) => ({
  ...(id === undefined ? {} : { id }),
  label: id ?? "no id",
  kind: "table",
  has_children: false,
  viewable: true,
  ...extra,
});

const page = (
  offset: number,
  children: unknown[],
  next: number | null = null,
  total = 10,
) => ({
  node: null,
  offset,
  children,
  total_children: total,
  next_offset: next,
});

function load(explorer: Any, node: Any, offset: number, result: unknown) {
  // Like the viewer, a node waiting for its parent is fetched as a follow-up.
  const token = startLoad(explorer, node, offset, { follow: true });
  assert(token, "The fetch should start.");
  return finishLoad(explorer, node, token, result);
}

Deno.test("capability and kind helpers", () => {
  assert(declaresResources({ capabilities: { resources: true } }));
  assert(!declaresResources({ capabilities: { resources: false } }));
  assert(!declaresResources({ capabilities: { resources: "yes" } }));
  assert(!declaresResources({}));
  assert(!declaresResources(undefined));
  assertEquals(normalizeKind("table"), "table");
  assertEquals(normalizeKind("catalog"), "unknown");
  assertEquals(normalizeKind(undefined), "unknown");
  assertEquals(rowLabel({ label: "x" }), "x");
  assertEquals(rowLabel({}), "(unnamed)");
  assertEquals(
    rowSummaryText({ class: ["a", 1, "b"], summary: "s" }),
    "a, b · s",
  );
  assertEquals(rowSummaryText({}), "");
});

Deno.test("expand and open controls follow the node fields", () => {
  assert(canExpand(entry("a", { has_children: true })));
  assert(!canExpand(entry("a")));
  assert(!canExpand(entry(undefined, { has_children: true })));
  assert(
    !canExpand(entry("a", { has_children: true, unavailable: "stale" })),
  );
  assert(canOpen(entry("a")));
  assert(!canOpen(entry("a", { viewable: false })));
  assert(!canOpen(entry("a", { unavailable: "stale" })));
  assert(!canOpen(entry(undefined)));
});

Deno.test("later pages append by next_offset and drop duplicate ids", () => {
  const explorer = createExplorer();
  const root = explorer.root;
  load(explorer, root, 0, page(0, [entry("a"), entry("b")], 2));
  assertEquals(root.nextOffset, 2);
  // A page that is not at next_offset is not requested.
  assertEquals(startLoad(explorer, root, 5), null);
  load(
    explorer,
    root,
    2,
    page(2, [entry("b"), entry("c"), entry(undefined), entry(undefined)], null),
  );
  assertEquals(
    root.children.map((child: Any) => child.id ?? "none"),
    ["a", "b", "c", "none", "none"],
  );
  assert(!hasMore(root));
  // Fetching again from offset 0 starts the duplicate set over.
  load(explorer, root, 0, page(0, [entry("c"), entry("b")], null));
  assertEquals(root.children.map((child: Any) => child.id), ["c", "b"]);
});

Deno.test("a next page cannot start while a fetch is in flight", () => {
  const explorer = createExplorer();
  const root = explorer.root;
  load(explorer, root, 0, page(0, [entry("a")], 1));
  const token = startLoad(explorer, root, 1);
  assert(token);
  assertEquals(startLoad(explorer, root, 1), null);
  assert(failLoad(explorer, root, token, "boom"));
  assertEquals(root.error, "boom");
  assertEquals(root.failedOffset, 1);
  assert(startLoad(explorer, root, 1));
});

Deno.test("hidden filtering uses the hidden field only", () => {
  const explorer = createExplorer();
  const root = explorer.root;
  load(
    explorer,
    root,
    0,
    page(0, [
      entry(".dotted"),
      entry("quiet", { hidden: true }),
      entry("flag", { hidden: false }),
    ], 3),
  );
  assertEquals(
    visibleChildren(root, false).map((child: Any) => child.id),
    [".dotted", "flag"],
  );
  assertEquals(visibleChildren(root, true).length, 3);
  assertEquals(hiddenCount(root), 1);
});

Deno.test("a page of only hidden nodes keeps the next page entry", () => {
  const explorer = createExplorer();
  const root = explorer.root;
  load(
    explorer,
    root,
    0,
    page(0, [entry("h1", { hidden: true }), entry("h2", { hidden: true })], 2),
  );
  assertEquals(visibleChildren(root, false), []);
  assert(hasMore(root));
});

Deno.test("a refresh makes an older response obsolete", () => {
  const explorer = createExplorer();
  const root = explorer.root;
  const first = startLoad(explorer, root, 0)!;
  root.requestId = "req-1";
  const second = startLoad(explorer, root, 0)!;
  assertEquals(second.cancelId, "req-1");
  const stale = finishLoad(explorer, root, first, page(0, [entry("old")]));
  assertEquals(stale.applied, false);
  assertEquals(root.children, []);
  assert(!failLoad(explorer, root, first, "late"));
  assertEquals(root.error, null);
  assert(finishLoad(explorer, root, second, page(0, [entry("new")])).applied);
  assertEquals(root.children.map((child: Any) => child.id), ["new"]);
});

Deno.test("collapsing retires the fetch in flight", () => {
  const explorer = createExplorer();
  const node = nodeFor(explorer, ["n"], entry("n", { has_children: true }));
  assert(expand(explorer, node));
  const token = startLoad(explorer, node, 0)!;
  node.requestId = "req-2";
  assertEquals(collapse(node), "req-2");
  assertEquals(
    finishLoad(explorer, node, token, page(0, [entry("x")])).applied,
    false,
  );
  assertEquals(node.loaded, false);
  // Expanding again fetches, because nothing was loaded.
  assert(expand(explorer, node));
});

Deno.test("refresh targets the visible expanded nodes and marks the rest stale", () => {
  const explorer = createExplorer();
  load(
    explorer,
    explorer.root,
    0,
    page(0, [entry("p", { has_children: true })]),
  );
  const p = nodeFor(explorer, ["p"]);
  expand(explorer, p);
  load(
    explorer,
    p,
    0,
    page(0, [
      entry("q", { has_children: true }),
      entry("r", { has_children: true }),
    ]),
  );
  const q = nodeFor(explorer, ["p", "q"]);
  const r = nodeFor(explorer, ["p", "r"]);
  // Sibling nodes are expanded at the same time.
  expand(explorer, q);
  expand(explorer, r);
  load(explorer, q, 0, page(0, [entry("q1")]));
  load(explorer, r, 0, page(0, [entry("r1")]));
  // r is hidden behind a collapsed parent after p collapses.
  collapse(p);
  let { targets } = refreshAll(explorer);
  assertEquals(targets, [explorer.root]);
  assert(p.stale && q.stale && r.stale);
  assert(!p.awaiting && !q.awaiting && !r.awaiting);
  // Expanding the parent again fetches it because it was marked stale.
  expand(explorer, p);
  ({ targets } = refreshAll(explorer));
  // Only the root is read at once; the visible expanded nodes wait for it.
  assertEquals(targets, [explorer.root]);
  assert(p.awaiting && q.awaiting && r.awaiting);
  assert(isFetching(explorer));
});

Deno.test("a refresh drops the state of nodes that disappeared", () => {
  const explorer = createExplorer();
  load(
    explorer,
    explorer.root,
    0,
    page(0, [
      entry("keep", { has_children: true }),
      entry("gone", { has_children: true }),
    ]),
  );
  const gone = nodeFor(explorer, ["gone"]);
  gone.requestId = "req-3";
  gone.loading = true;
  const result = load(
    explorer,
    explorer.root,
    0,
    page(0, [
      entry("keep", { has_children: true }),
    ]),
  );
  assertEquals(result.cancelIds, ["req-3"]);
  assert(!explorer.nodes.has(JSON.stringify(["gone"])));
  assert(explorer.nodes.has(JSON.stringify(["keep"])));
});

Deno.test("an invalid page is rejected and a closed explorer ignores responses", () => {
  const explorer = createExplorer();
  const token = startLoad(explorer, explorer.root, 0)!;
  let failed = false;
  try {
    finishLoad(explorer, explorer.root, token, page(5, []));
  } catch {
    failed = true;
  }
  assert(failed);
  explorer.closed = true;
  assertEquals(startLoad(explorer, explorer.root, 0), null);
  assertEquals(
    finishLoad(explorer, explorer.root, token, page(0, [])).applied,
    false,
  );
});

Deno.test("only one Open is in flight per node", () => {
  const explorer = createExplorer();
  assert(beginOpen(explorer, "t"));
  assert(!beginOpen(explorer, "t"));
  assert(beginOpen(explorer, "u"));
  endOpen(explorer, "t");
  assert(beginOpen(explorer, "t"));
});

Deno.test("resource views stay recognized across generations until closed", () => {
  const tracker = createResourceViewTracker();
  tracker.note("s", { view: "v", generation: 1, reason: "resource" });
  tracker.note("s", { view: "other", generation: 1, reason: "register" });
  tracker.note("s", { view: "v", generation: 2, reason: "refresh" });
  assert(tracker.has("s", "v"));
  assert(!tracker.has("s", "other"));
  assert(!tracker.has("t", "v"));
  tracker.forget("s", "v");
  assert(!tracker.has("s", "v"));
  tracker.note("s", { view: "a", generation: 1, reason: "resource" });
  tracker.note("t", { view: "a", generation: 1, reason: "resource" });
  tracker.forgetSession("s");
  assert(!tracker.has("s", "a") && tracker.has("t", "a"));
});

const key = (...path: string[]) => JSON.stringify(path);
const dir = (id: string) => entry(id, { has_children: true, viewable: false });
const tables = (from: number, to: number) =>
  Array.from({ length: to - from }, (_, index) => dir(`n${from + index}`));

// Runs a refresh the way the viewer does: sweep requests until no more.
function sweep(
  explorer: Any,
  node: Any,
  answer: (offset: number) => unknown,
): string[] {
  const offsets: string[] = [];
  let offset: number | null = 0;
  while (offset !== null) {
    const token = startLoad(explorer, node, offset, {
      refresh: true,
      follow: true,
    });
    assert(token, `The sweep should request offset ${offset}.`);
    offsets.push(String(offset));
    const result = finishLoad(explorer, node, token, answer(offset));
    assert(result.applied);
    offset = result.continueAt;
  }
  return offsets;
}

function loadedParent() {
  const explorer = createExplorer();
  const root = explorer.root;
  load(explorer, root, 0, page(0, [dir("p")], null, 1));
  const p = nodeFor(explorer, ["p"]);
  expand(explorer, p);
  load(explorer, p, 0, page(0, tables(0, 200), 200, 300));
  load(explorer, p, 200, page(200, tables(200, 300), null, 300));
  return { explorer, root, p };
}

Deno.test("a refresh reads the loaded pages again and keeps the state of a node on page two", () => {
  const { explorer, root, p } = loadedParent();
  // Node 220 lives on the second page and is expanded.
  const deep = nodeFor(explorer, ["p", "n220"], dir("n220"));
  expand(explorer, deep);
  load(explorer, deep, 0, page(0, [entry("leaf")]));
  const { targets } = refreshAll(explorer);
  assertEquals(targets, [root]);
  assert(p.awaiting && deep.awaiting);
  const offsets = sweep(
    explorer,
    p,
    (offset) =>
      offset === 0
        ? page(0, tables(0, 200), 200, 300)
        : page(200, tables(200, 300), null, 300),
  );
  assertEquals(offsets, ["0", "200"]);
  assertEquals(p.children.length, 300);
  assert(!hasMore(p));
  assert(deep.expanded && deep.loaded);
  assertEquals(deep.children.length, 1);
  assert(explorer.nodes.has(key("p", "n220")));
});

Deno.test("the listing stays whole until the sweep has finished", () => {
  const { explorer, p } = loadedParent();
  const first = startLoad(explorer, p, 0, { refresh: true, follow: true })!;
  const result = finishLoad(
    explorer,
    p,
    first,
    page(0, tables(0, 200), 200, 300),
  );
  assertEquals(result.continueAt, 200);
  assertEquals(p.children.length, 300);
  // A refresh in progress does not allow Load more or another page.
  assertEquals(startLoad(explorer, p, 5), null);
  const second = startLoad(explorer, p, 200, { refresh: true, follow: true })!;
  finishLoad(explorer, p, second, page(200, tables(200, 300), null, 300));
  assertEquals(p.children.length, 300);
});

Deno.test("only nodes missing from the fully re-read listing are dropped", () => {
  const { explorer, p } = loadedParent();
  for (const id of ["n10", "n220", "n290"]) {
    const record = nodeFor(explorer, ["p", id], dir(id));
    expand(explorer, record);
  }
  // n220 is gone; the rest of the listing, including n290, is still there.
  const fresh = [...tables(0, 220), ...tables(221, 300)];
  const offsets = sweep(
    explorer,
    p,
    (offset) =>
      offset === 0
        ? page(0, fresh.slice(0, 200), 200, 299)
        : page(200, fresh.slice(200), null, 299),
  );
  assertEquals(offsets, ["0", "200"]);
  assert(explorer.nodes.has(key("p", "n10")));
  assert(explorer.nodes.has(key("p", "n290")));
  assert(!explorer.nodes.has(key("p", "n220")));
});

Deno.test("a refresh that reads only part of a listing drops nothing", () => {
  const { explorer, p } = loadedParent();
  const deep = nodeFor(explorer, ["p", "n250"], dir("n250"));
  expand(explorer, deep);
  // A plain first-page fetch with more pages to come cannot prove deletions.
  load(explorer, p, 0, page(0, tables(0, 200), 200, 300));
  assertEquals(p.children.length, 200);
  assert(explorer.nodes.has(key("p", "n250")));
  assert(deep.expanded);
  // The state is back once the node is listed again.
  load(explorer, p, 200, page(200, tables(200, 300), null, 300));
  assert(explorer.nodes.has(key("p", "n250")));
  // When the listing ends without it, the record is discarded.
  load(explorer, p, 0, page(0, tables(0, 100), null, 100));
  assert(!explorer.nodes.has(key("p", "n250")));
});

Deno.test("a sweep goes on until an expanded node that moved is found again", () => {
  const { explorer, p } = loadedParent();
  const moved = nodeFor(explorer, ["p", "n5"], dir("n5"));
  expand(explorer, moved);
  // n5 moved to the end of a listing that has grown past what was loaded.
  const fresh = [...tables(0, 5), ...tables(6, 300), dir("n5")];
  const offsets = sweep(
    explorer,
    p,
    (offset) =>
      offset === 0
        ? page(0, fresh.slice(0, 200), 200, 300)
        : page(200, fresh.slice(200), null, 300),
  );
  assertEquals(offsets, ["0", "200"]);
  assert(moved.expanded);
  assertEquals(p.children.length, 300);
  assertEquals(p.children[299].id, "n5");
});

Deno.test("a node listed under two parents has independent state", () => {
  const explorer = createExplorer();
  load(explorer, explorer.root, 0, page(0, [dir("a"), dir("b")], null, 2));
  const a = nodeFor(explorer, ["a"]);
  const b = nodeFor(explorer, ["b"]);
  expand(explorer, a);
  expand(explorer, b);
  load(explorer, a, 0, page(0, [dir("shared"), dir("only_a")]));
  load(explorer, b, 0, page(0, [dir("shared")]));
  const underA = nodeFor(explorer, ["a", "shared"]);
  const underB = nodeFor(explorer, ["b", "shared"]);
  assert(underA !== underB);
  assertEquals(nodeIdOf(underA), "shared");
  assertEquals(nodeIdOf(explorer.root), null);
  expand(explorer, underA);
  assert(underA.expanded && !underB.expanded);
  expand(explorer, underB);
  load(explorer, underB, 0, page(0, [entry("leaf")]));
  collapse(underA);
  assert(!underA.expanded && underB.expanded && underB.loaded);
  // Dropping it from one parent leaves the other alone.
  load(explorer, a, 0, page(0, [dir("only_a")]));
  assert(!explorer.nodes.has(key("a", "shared")));
  assert(explorer.nodes.has(key("b", "shared")));
  assert(underB.expanded);
  assertEquals(underB.children.length, 1);
  // A refresh walks both parents' expanded copies separately, top-down.
  const onlyA = nodeFor(explorer, ["a", "only_a"]);
  expand(explorer, onlyA);
  const { targets } = refreshAll(explorer);
  assertEquals(targets, [explorer.root]);
  const rootDone = load(
    explorer,
    explorer.root,
    0,
    page(0, [dir("a"), dir("b")], null, 2),
  );
  assertEquals(rootDone.follow, [a, b]);
  const bDone = load(explorer, b, 0, page(0, [dir("shared")]));
  assertEquals(bDone.follow, [underB]);
  const aDone = load(explorer, a, 0, page(0, [dir("only_a")]));
  assertEquals(aDone.follow, [onlyA]);
});

Deno.test("dropping a node drops its subtree and cancels its fetches", () => {
  const explorer = createExplorer();
  load(explorer, explorer.root, 0, page(0, [dir("a"), dir("keep")], null, 2));
  const a = nodeFor(explorer, ["a"]);
  expand(explorer, a);
  load(explorer, a, 0, page(0, [dir("inner")]));
  const inner = nodeFor(explorer, ["a", "inner"]);
  expand(explorer, inner);
  startLoad(explorer, inner, 0);
  inner.requestId = "req-inner";
  const result = load(
    explorer,
    explorer.root,
    0,
    page(0, [dir("keep")], null, 1),
  );
  assertEquals(result.cancelIds, ["req-inner"]);
  assert(
    !explorer.nodes.has(key("a")) && !explorer.nodes.has(key("a", "inner")),
  );
});

Deno.test("a stale sweep response is discarded", () => {
  const { explorer, p } = loadedParent();
  const old = startLoad(explorer, p, 0, { refresh: true, follow: true })!;
  const newer = startLoad(explorer, p, 0, { refresh: true, follow: true })!;
  const stale = finishLoad(explorer, p, old, page(0, tables(0, 200), 200, 300));
  assertEquals(stale.applied, false);
  assertEquals(stale.continueAt, null);
  assert(
    finishLoad(explorer, p, newer, page(0, tables(0, 200), 200, 300)).applied,
  );
  // Collapsing mid-sweep retires it and leaves the node stale.
  const third = startLoad(explorer, p, 200, { refresh: true, follow: true })!;
  collapse(p);
  assertEquals(
    finishLoad(explorer, p, third, page(200, tables(200, 300))).applied,
    false,
  );
  assert(p.stale);
  assertEquals(p.children.length, 300);
});

Deno.test("retrying a refresh whose first page failed sweeps the loaded range again", () => {
  const { explorer, p } = loadedParent();
  const failed = startLoad(explorer, p, 0, { refresh: true, follow: true })!;
  assert(failLoad(explorer, p, failed, "timeout"));
  assertEquals(p.failedOffset, 0);
  // The Retry button asks for the failed offset without any options.
  const offsets: number[] = [];
  let offset: number | null = p.failedOffset;
  while (offset !== null) {
    const token = startLoad(explorer, p, offset);
    assert(token?.sweep, "The retry should continue as a sweep.");
    offsets.push(offset);
    const result = finishLoad(
      explorer,
      p,
      token,
      offset === 0
        ? page(0, tables(0, 200), 200, 300)
        : page(200, tables(200, 300), null, 300),
    );
    offset = result.continueAt;
  }
  assertEquals(offsets, [0, 200]);
  assertEquals(p.children.length, 300);
  assert(!hasMore(p));
  assertEquals(p.sweep, null);
});

Deno.test("retrying a sweep page that failed halfway resumes at that page", () => {
  const { explorer, p } = loadedParent();
  const first = startLoad(explorer, p, 0, { refresh: true, follow: true })!;
  finishLoad(explorer, p, first, page(0, tables(0, 200), 200, 300));
  const second = startLoad(explorer, p, 200)!;
  assert(failLoad(explorer, p, second, "timeout"));
  assertEquals(p.failedOffset, 200);
  // The listing on screen is untouched while the sweep waits for the retry.
  assertEquals(p.children.length, 300);
  const retry = startLoad(explorer, p, p.failedOffset)!;
  assert(retry.sweep);
  finishLoad(explorer, p, retry, page(200, tables(200, 300), null, 300));
  assertEquals(p.children.length, 300);
  assertEquals(p.sweep, null);
});

Deno.test("retrying an ordinary failed load is not a sweep", () => {
  const explorer = createExplorer();
  const failed = startLoad(explorer, explorer.root, 0)!;
  assert(failLoad(explorer, explorer.root, failed, "boom"));
  const retry = startLoad(explorer, explorer.root, explorer.root.failedOffset)!;
  assertEquals(retry.sweep, false);
  // A loaded node whose plain reload failed is not turned into a sweep either.
  const { explorer: loaded, p } = loadedParent();
  const reload = startLoad(loaded, p, 0)!;
  assert(failLoad(loaded, p, reload, "boom"));
  assertEquals(startLoad(loaded, p, p.failedOffset)!.sweep, false);
});

// Starts the sweeps a refresh asks for and returns their tokens.
function startRefresh(explorer: Any) {
  const { targets } = refreshAll(explorer);
  return targets.map((node: Any) => ({
    node,
    token: startLoad(explorer, node, 0, { refresh: true, follow: true }),
  }));
}

Deno.test("a change notice before the first fetch is covered by a trailing refresh", () => {
  const explorer = createExplorer();
  const token = startLoad(explorer, explorer.root, 0);
  assert(isFetching(explorer));
  markChanged(explorer);
  assert(!refreshDue(explorer), "A fetch in flight defers the refresh.");
  finishLoad(explorer, explorer.root, token, page(0, [entry("a")]));
  assert(!isFetching(explorer));
  assert(refreshDue(explorer));
  const [started] = startRefresh(explorer);
  assert(started.token);
  assert(!explorer.dirty, "Starting the refresh clears the flag.");
  assert(!refreshDue(explorer));
});

Deno.test("a notice during a multi-page sweep lets it finish and then refreshes once more", () => {
  const explorer = createExplorer();
  load(explorer, explorer.root, 0, page(0, [entry("a"), entry("b")], 2, 4));
  load(explorer, explorer.root, 2, page(2, [entry("c"), entry("d")], null, 4));
  assertEquals(explorer.root.loadedEnd, 4);
  const [first] = startRefresh(explorer);
  const generation = explorer.root.generation;
  const result = finishLoad(
    explorer,
    explorer.root,
    first.token,
    page(0, [entry("a"), entry("b")], 2, 4),
  );
  assertEquals(result.continueAt, 2);
  // Notices keep arriving; none of them cancels or restarts the sweep.
  markChanged(explorer);
  markChanged(explorer);
  assertEquals(explorer.root.generation, generation);
  const second = startLoad(explorer, explorer.root, 2);
  assert(second, "The sweep continues at the next offset.");
  assert(!refreshDue(explorer));
  // The notice arrives just before the last page is delivered.
  const done = finishLoad(
    explorer,
    explorer.root,
    second,
    page(2, [entry("c"), entry("e")], null, 4),
  );
  assertEquals(done.continueAt, null);
  assertEquals(explorer.root.children.map((child: Any) => child.id), [
    "a",
    "b",
    "c",
    "e",
  ]);
  assert(
    refreshDue(explorer),
    "The pending notice asks for a trailing refresh.",
  );
  startRefresh(explorer);
  assert(!explorer.dirty);
});

Deno.test("a refresh with expanded children completes only when every node is done", () => {
  const explorer = createExplorer();
  load(
    explorer,
    explorer.root,
    0,
    page(0, [entry("p", { has_children: true })]),
  );
  const parent = nodeFor(explorer, ["p"]);
  parent.expanded = true;
  load(explorer, parent, 0, page(0, [entry("x")]));
  const started = startRefresh(explorer);
  assertEquals(started.length, 1);
  markChanged(explorer);
  const [rootRun] = started;
  assert(!refreshDue(explorer), "The child waits for its parent.");
  const { follow } = finishLoad(
    explorer,
    rootRun.node,
    rootRun.token,
    page(0, [
      entry("p", { has_children: true }),
    ]),
  );
  assertEquals(follow, [parent]);
  assert(!refreshDue(explorer), "The child's refresh has yet to finish.");
  const parentRun = startLoad(explorer, parent, 0, {
    refresh: true,
    follow: true,
  });
  assert(parentRun && !parent.awaiting);
  finishLoad(explorer, parent, parentRun, page(0, [entry("x")]));
  assert(refreshDue(explorer));
});

Deno.test("collapsed nodes are only marked stale by an automatic refresh", () => {
  const explorer = createExplorer();
  load(
    explorer,
    explorer.root,
    0,
    page(0, [entry("p", { has_children: true })]),
  );
  const parent = nodeFor(explorer, ["p"]);
  parent.expanded = true;
  load(explorer, parent, 0, page(0, [entry("x")]));
  collapse(parent);
  markChanged(explorer);
  assert(refreshDue(explorer));
  const { targets } = refreshAll(explorer);
  assertEquals(targets, [explorer.root]);
  assert(parent.stale);
  assert(!parent.loading);
  assert(expand(explorer, parent), "Expanding fetches a stale node again.");
});

Deno.test("a failed fetch is not retried on its own", () => {
  const explorer = createExplorer();
  load(explorer, explorer.root, 0, page(0, [entry("a")]));
  const [run] = startRefresh(explorer);
  assert(failLoad(explorer, run.node, run.token, "boom"));
  // Nothing is pending, so nothing asks again until a notice arrives.
  assert(!explorer.dirty);
  assert(!refreshDue(explorer));
  markChanged(explorer);
  assert(refreshDue(explorer));
});

Deno.test("a failure keeps the notice that arrived during the sweep", () => {
  const explorer = createExplorer();
  load(
    explorer,
    explorer.root,
    0,
    page(0, [entry("p", { has_children: true })]),
  );
  const parent = nodeFor(explorer, ["p"]);
  parent.expanded = true;
  load(explorer, parent, 0, page(0, [entry("x")]));
  const runs = startRefresh(explorer);
  assertEquals(runs.length, 1);
  markChanged(explorer);
  assert(!refreshDue(explorer), "Fetches in flight defer the refresh.");
  const { follow } = finishLoad(
    explorer,
    runs[0].node,
    runs[0].token,
    page(0, [entry("p", { has_children: true })]),
  );
  assertEquals(follow, [parent]);
  const child = startLoad(explorer, parent, 0, { refresh: true, follow: true });
  assert(failLoad(explorer, parent, child, "boom"));
  assert(explorer.dirty, "The failure does not erase the new notice.");
  assert(refreshDue(explorer), "The pending notice asks for another refresh.");
  // That refresh clears the flag; a failure alone does not start another.
  const again = startRefresh(explorer);
  assert(!explorer.dirty);
  for (const run of again) failLoad(explorer, run.node, run.token, "boom");
  assert(!refreshDue(explorer));
});

Deno.test("a closed explorer ignores change notices", () => {
  const explorer = createExplorer();
  closeExplorer(explorer);
  markChanged(explorer);
  assert(!refreshDue(explorer));
});

// Checked listings (the session declared resource_tokens).

const start = (...args: Any[]): Any => (startLoad as Any)(...args);

const checkedPage = (
  token: string,
  offset: number,
  children: unknown[],
  next: number | null = null,
  total = 10,
) => ({ ...page(offset, children, next, total), token });

function checkedLoad(explorer: Any, node: Any, offset: number, result: Any) {
  const token = start(explorer, node, offset, { refresh: true, follow: true });
  assert(token && !token.stale, "The fetch should start.");
  return { params: token.params, ...finishLoad(explorer, node, token, result) };
}

Deno.test("an unchecked explorer sends no token fields", () => {
  const explorer = createExplorer();
  const token = start(explorer, explorer.root, 0);
  assertEquals(token.params, { node: null, offset: 0, limit: 200 });
  finishLoad(explorer, explorer.root, token, page(0, [dir("a")]));
  const a = nodeFor(explorer, ["a"]);
  expand(explorer, a);
  assertEquals(start(explorer, a, 0).params, {
    node: "a",
    offset: 0,
    limit: 200,
  });
  assertEquals(openParams(explorer, explorer.root, dir("a")), { node: "a" });
});

Deno.test("checked requests carry the token of the page that listed the node", () => {
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  let result = checkedLoad(
    explorer,
    root,
    0,
    checkedPage("t1", 0, [dir("a"), dir("b")], 2, 4),
  );
  assertEquals(result.params, {
    node: null,
    offset: 0,
    limit: 200,
    want_token: true,
  });
  // The next page carries the token of the page before it, and an id listed
  // again on it keeps the token of the page that listed it first.
  result = checkedLoad(
    explorer,
    root,
    2,
    checkedPage("t2", 2, [dir("a"), dir("c")], null, 4),
  );
  assertEquals(result.params.token, "t1");
  assertEquals(root.nextToken, null);
  assertEquals(root.pageTokens.get("a"), "t1");
  assertEquals(root.pageTokens.get("c"), "t2");
  const c = nodeFor(explorer, ["c"]);
  expand(explorer, c);
  assertEquals(start(explorer, c, 0).params, {
    node: "c",
    offset: 0,
    limit: 200,
    token: "t2",
  });
  assertEquals(openParams(explorer, root, dir("b")), {
    node: "b",
    token: "t1",
  });
  assertEquals(openParams(explorer, root, dir("unknown")), null);
});

Deno.test("a checked request without a token is not sent", () => {
  const explorer = createExplorer({ checked: true });
  const orphan = nodeFor(explorer, ["x"], dir("x"));
  const generation = orphan.generation;
  assertEquals(start(explorer, orphan, 0), { stale: true });
  assertEquals(orphan.generation, generation);
  assert(!orphan.loading);
  // A checked page must carry a token.
  const token = start(explorer, explorer.root, 0);
  let thrown = false;
  try {
    finishLoad(explorer, explorer.root, token, page(0, [dir("x")]));
  } catch {
    thrown = true;
  }
  assert(thrown);
});

Deno.test("a checked sweep keeps the old tokens until it swaps in the fresh listing", () => {
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  checkedLoad(explorer, root, 0, checkedPage("old1", 0, [dir("a")], 1, 2));
  checkedLoad(explorer, root, 1, checkedPage("old2", 1, [dir("b")], null, 2));
  const b = nodeFor(explorer, ["b"]);
  expand(explorer, b);
  checkedLoad(explorer, b, 0, checkedPage("b1", 0, [entry("leaf")]));
  const { targets } = refreshAll(explorer);
  assertEquals(targets, [root]);
  const first = start(explorer, root, 0, { refresh: true, follow: true });
  assertEquals(first.params.want_token, true);
  const partial = finishLoad(
    explorer,
    root,
    first,
    checkedPage("new1", 0, [dir("a")], 1, 2),
  );
  assertEquals(partial.continueAt, 1);
  assertEquals(root.pageTokens.get("b"), "old2");
  const second = start(explorer, root, 1, { refresh: true, follow: true });
  assertEquals(second.params.token, "new1");
  const done = finishLoad(
    explorer,
    root,
    second,
    checkedPage("new2", 1, [dir("b")], null, 2),
  );
  assertEquals(done.follow, [b]);
  assertEquals(root.pageTokens.get("b"), "new2");
  assertEquals(
    start(explorer, b, 0, { refresh: true, follow: true }).params.token,
    "new2",
  );
});

Deno.test("an expanded node that can no longer be expanded stops waiting", () => {
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  checkedLoad(explorer, root, 0, checkedPage("t1", 0, [dir("a"), dir("b")]));
  const a = nodeFor(explorer, ["a"]);
  const b = nodeFor(explorer, ["b"]);
  expand(explorer, a);
  expand(explorer, b);
  checkedLoad(explorer, a, 0, checkedPage("a1", 0, [dir("deep")]));
  checkedLoad(explorer, b, 0, checkedPage("b1", 0, [entry("leaf")]));
  const deep = nodeFor(explorer, ["a", "deep"]);
  expand(explorer, deep);
  checkedLoad(explorer, deep, 0, checkedPage("d1", 0, [entry("leaf")]));
  refreshAll(explorer);
  assert(a.awaiting && b.awaiting && deep.awaiting);
  // a became a leaf and b is unavailable now.
  const done = checkedLoad(
    explorer,
    root,
    0,
    checkedPage(
      "t2",
      0,
      [
        entry("a"),
        dir("b"),
      ].map((value, index) =>
        index === 1 ? { ...value, unavailable: "cycle" } : value
      ),
    ),
  );
  assertEquals(done.follow, []);
  assert(!a.awaiting && !b.awaiting && !deep.awaiting);
  assert(a.stale && b.stale && deep.stale);
  assert(!isFetching(explorer));
});

Deno.test("a failed or collapsed parent releases the nodes waiting for it", () => {
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  checkedLoad(explorer, root, 0, checkedPage("t1", 0, [dir("a")]));
  const a = nodeFor(explorer, ["a"]);
  expand(explorer, a);
  checkedLoad(explorer, a, 0, checkedPage("a1", 0, [dir("x")]));
  const x = nodeFor(explorer, ["a", "x"]);
  expand(explorer, x);
  checkedLoad(explorer, x, 0, checkedPage("x1", 0, [entry("leaf")]));
  refreshAll(explorer);
  const rootRun = start(explorer, root, 0, { refresh: true, follow: true });
  assert(failLoad(explorer, root, rootRun, "boom"));
  assert(!a.awaiting && !x.awaiting && a.stale && x.stale);
  assert(!isFetching(explorer));
  // Collapsing a waiting node releases its subtree as well.
  refreshAll(explorer);
  assert(a.awaiting && x.awaiting);
  collapse(a, explorer);
  assert(!a.awaiting && !x.awaiting);
  // A waiting node offers no next page.
  expand(explorer, a);
  refreshAll(explorer);
  assert(a.awaiting);
  a.nextOffset = 5;
  assertEquals(start(explorer, a, 5), null);
});

Deno.test("only one automatic refresh answers stale responses at a time", () => {
  assert(isStale({ code: "unavailable", details: { reason: "stale" } }));
  assert(!isStale({ code: "unavailable", details: { reason: "removed" } }));
  assert(!isStale({ code: "unavailable" }));
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  assert(beginStaleRecovery(explorer));
  refreshAll(explorer);
  const run = start(explorer, root, 0, { refresh: true, follow: true });
  // Another stale answer while that refresh runs is not recovered again.
  assert(!beginStaleRecovery(explorer));
  assertEquals(explorer.recovery, "exhausted");
  finishLoad(explorer, root, run, checkedPage("t1", 0, [entry("a")]));
  // Once nothing is in flight, a later stale answer may refresh again.
  assertEquals(explorer.recovery, "idle");
  assert(beginStaleRecovery(explorer));
  const again = start(explorer, root, 0, { refresh: true, follow: true });
  failLoad(explorer, root, again, "boom");
  assertEquals(explorer.recovery, "idle");
});

Deno.test("a first fetch retired by a refresh runs again with the fresh listing", () => {
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  checkedLoad(explorer, root, 0, checkedPage("t1", 0, [dir("a")]));
  const a = nodeFor(explorer, ["a"]);
  expand(explorer, a);
  checkedLoad(explorer, a, 0, checkedPage("a1", 0, [dir("b")]));
  const b = nodeFor(explorer, ["a", "b"]);
  // b is expanded and its first page is still in flight.
  expand(explorer, b);
  assert(start(explorer, b, 0));
  refreshAll(explorer);
  assert(a.awaiting && b.awaiting && !b.loaded);
  // a is folded and opened again before the root answers.
  collapse(a, explorer);
  assert(!b.awaiting && b.stale);
  const rootDone = checkedLoad(
    explorer,
    root,
    0,
    checkedPage("t2", 0, [dir("a")]),
  );
  assertEquals(rootDone.follow, []);
  assert(expand(explorer, a));
  const aDone = checkedLoad(explorer, a, 0, checkedPage("a2", 0, [dir("b")]));
  assertEquals(aDone.follow, [b]);
  assertEquals(start(explorer, b, 0, { follow: true }).params.token, "a2");
});

Deno.test("folding the last node of a recovery ends the recovery", () => {
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  checkedLoad(explorer, root, 0, checkedPage("t1", 0, [dir("a"), dir("b")]));
  const a = nodeFor(explorer, ["a"]);
  const b = nodeFor(explorer, ["b"]);
  expand(explorer, a);
  expand(explorer, b);
  checkedLoad(explorer, a, 0, checkedPage("a1", 0, [entry("x")]));
  checkedLoad(explorer, b, 0, checkedPage("b1", 0, [entry("y")]));
  assert(beginStaleRecovery(explorer));
  refreshAll(explorer);
  const done = checkedLoad(
    explorer,
    root,
    0,
    checkedPage("t2", 0, [dir("a"), dir("b")]),
  );
  assertEquals(done.follow, [a, b]);
  start(explorer, a, 0, { refresh: true, follow: true });
  start(explorer, b, 0, { refresh: true, follow: true });
  // A sibling is still in flight, so the recovery goes on.
  collapse(a, explorer);
  assertEquals(explorer.recovery, "running");
  collapse(b, explorer);
  assertEquals(explorer.recovery, "idle");
  assert(beginStaleRecovery(explorer));
});

Deno.test("a node expanded while its parent is read again waits for it", () => {
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  checkedLoad(explorer, root, 0, checkedPage("t1", 0, [dir("a")]));
  const a = nodeFor(explorer, ["a"]);
  refreshAll(explorer);
  const run = start(explorer, root, 0, { refresh: true, follow: true });
  assert(!expand(explorer, a), "The old token is not used.");
  assert(a.awaiting && isFetching(explorer));
  const done = finishLoad(
    explorer,
    root,
    run,
    checkedPage("t2", 0, [dir("a")]),
  );
  assertEquals(done.follow, [a]);
  assertEquals(
    start(explorer, a, 0, { refresh: true, follow: true }).params.token,
    "t2",
  );
  // When the parent fails instead, the node is fetched after a retry.
  refreshAll(explorer);
  collapse(a, explorer);
  const failing = start(explorer, root, 0, { refresh: true, follow: true });
  assert(!expand(explorer, a));
  failLoad(explorer, root, failing, "boom");
  assert(!a.awaiting && a.stale && !isFetching(explorer));
  const retried = checkedLoad(
    explorer,
    root,
    0,
    checkedPage("t3", 0, [dir("a")]),
  );
  assertEquals(retried.follow, [a]);
});

Deno.test("a retry cannot fetch a node that waits for its parent", () => {
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  checkedLoad(explorer, root, 0, checkedPage("t1", 0, [dir("a")]));
  const a = nodeFor(explorer, ["a"]);
  expand(explorer, a);
  // The first page of a failed, so it shows a Retry.
  const failed = start(explorer, a, 0);
  failLoad(explorer, a, failed, "boom");
  assertEquals(a.failedOffset, 0);
  refreshAll(explorer);
  assert(a.awaiting);
  const generation = a.generation;
  // Neither an ordinary retry nor a refresh request is sent for it.
  assertEquals(start(explorer, a, 0), null);
  assertEquals(start(explorer, a, 0, { refresh: true }), null);
  a.nextOffset = 5;
  assertEquals(start(explorer, a, 5, { follow: true }), null);
  assertEquals(a.generation, generation);
  assert(a.awaiting && !a.loading && a.requestId === null);
  // Only the follow-up of the parent's fresh listing fetches it.
  const done = checkedLoad(explorer, root, 0, checkedPage("t2", 0, [dir("a")]));
  assertEquals(done.follow, [a]);
  assertEquals(start(explorer, a, 0, { follow: true }).params.token, "t2");
});

// A producer that keeps only the last `keep` checked pages it issued, the way
// the R producer keeps a bounded number of them.
function boundedProducer(keep: number) {
  let serial = 0;
  const kept: string[] = [];
  const sent: Any[] = [];
  return {
    sent,
    issue() {
      const token = `p${++serial}`;
      kept.push(token);
      while (kept.length > keep) kept.shift();
      return token;
    },
    accepts(params: Any) {
      sent.push(params);
      return params.token === undefined || kept.includes(params.token);
    },
  };
}

// Reads `node` with the producer: three pages of two entries at the root.
function readPages(
  explorer: Any,
  producer: Any,
  node: Any,
  entries: Any[],
  options: Any = {},
) {
  let offset: number | null = 0;
  while (offset !== null) {
    const token = start(explorer, node, offset, options);
    assert(token && !token.stale);
    assert(producer.accepts(token.params), "The page should be accepted.");
    const next: number | null = offset + 2 < entries.length ? offset + 2 : null;
    const result = finishLoad(
      explorer,
      node,
      token,
      checkedPage(
        producer.issue(),
        offset,
        entries.slice(offset, offset + 2),
        next,
        entries.length,
      ),
    );
    offset = result.continueAt ?? (options.refresh ? null : next);
  }
}

Deno.test("a restart lets an entry of an expired early page open again", () => {
  const producer = boundedProducer(2);
  const explorer = createExplorer({ checked: true });
  const root = explorer.root;
  const entries = ["a", "b", "c", "d", "e", "f"].map((id) => dir(id));
  readPages(explorer, producer, root, entries);
  // The first page has been pushed out by the next two.
  assert(!producer.accepts(openParams(explorer, root, entries[0])));
  // A refresh reads all three pages again and pushes it out again.
  assert(beginStaleRecovery(explorer));
  refreshAll(explorer);
  readPages(explorer, producer, root, entries, { refresh: true });
  assertEquals(explorer.recovery, "idle");
  assert(!producer.accepts(openParams(explorer, root, entries[0])));
  // A restart reads only the first page, whose token is then the newest.
  const pending = start(explorer, root, 0, { refresh: true });
  const before = producer.sent.length;
  const { targets } = restartExplorer(explorer);
  const fresh = explorer.root;
  assert(fresh !== root);
  assertEquals(targets, [fresh]);
  // A late answer for the old root is dropped.
  assert(
    !finishLoad(explorer, root, pending, checkedPage("late", 0, [])).applied,
  );
  const first = start(explorer, fresh, 0);
  assertEquals(first.params.want_token, true);
  producer.accepts(first.params);
  finishLoad(
    explorer,
    fresh,
    first,
    checkedPage(producer.issue(), 0, entries.slice(0, 2), 2, 6),
  );
  assertEquals(producer.sent.length, before + 1);
  assertEquals(fresh.children.length, 2);
  assert(producer.accepts(openParams(explorer, fresh, entries[0])));
});

Deno.test("an expansion that stays stale stops and is resolved by a restart", () => {
  const producer = boundedProducer(2);
  const explorer = createExplorer({ checked: true });
  const entries = ["a", "b", "c", "d", "e", "f"].map((id) => dir(id));
  readPages(explorer, producer, explorer.root, entries);
  const a = nodeFor(explorer, ["a"]);
  expand(explorer, a);
  const expired = start(explorer, a, 0);
  assert(!producer.accepts(expired.params));
  // The stale answer starts one refresh, which expires the page again.
  assert(beginStaleRecovery(explorer));
  refreshAll(explorer);
  assert(a.awaiting);
  readPages(explorer, producer, explorer.root, entries, { refresh: true });
  const again = start(explorer, a, 0, { follow: true });
  assert(!producer.accepts(again.params));
  // A second stale answer during that refresh is not recovered again.
  assert(!beginStaleRecovery(explorer));
  failLoad(explorer, a, again, "stale", { stale: true });
  assert(a.errorStale && !isFetching(explorer));
  restartExplorer(explorer);
  readPages(explorer, producer, explorer.root, entries.slice(0, 2));
  const b = nodeFor(explorer, ["a"]);
  expand(explorer, b);
  assert(producer.accepts(start(explorer, b, 0).params));
});
