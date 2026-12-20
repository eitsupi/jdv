// Browser-side state for a session's Resource Tree explorer.
//
// Everything here is DOM-free so the bookkeeping can be unit tested. The
// explorer keeps one node record per path plus a root record. A path is the
// list of node ids from the root down to the node, so a node that the producer
// lists under two parents has two independent records (expansion state,
// children, paging). A record owns its listed children, the next offset the
// producer announced, and a local fetch generation. The fetch generation is
// private to the browser and is not a view generation: it only lets the
// explorer drop responses that a refresh, a collapse, or a newer fetch has
// made obsolete.
//
// A record is discarded only when the producer has shown that the node is gone:
// the parent's listing was fetched through its last page (`next_offset` null)
// and the node did not appear in it. A listing that is only partly fetched
// again never discards anything.
//
// When the session declared `resource_tokens`, every request is checked: the
// root starts with `want_token`, a child's first page and an Open carry the
// token of the parent page that listed the child, and a next page carries the
// token of the page before it. A record keeps the token of each child it lists
// and the token for its next page. A refresh then runs top-down: the root is
// read again first, and an expanded node is read again only after its parent's
// fresh listing has given it a fresh token. A stale answer starts one automatic
// refresh from the root; a second stale answer during that refresh stops and
// leaves the next step to the user.

export const RESOURCE_PAGE_SIZE = 200;

const KNOWN_KINDS = new Set([
  "container",
  "table",
  "object",
  "value",
  "function",
  "unknown",
]);

/** Returns true when the session hello declared the Resource Tree capability. */
export function declaresResources(helloParams) {
  return helloParams?.capabilities?.resources === true;
}

/** Maps a producer `kind` token to a recommended token; others are unknown. */
export function normalizeKind(kind) {
  return typeof kind === "string" && KNOWN_KINDS.has(kind) ? kind : "unknown";
}

/** Display label shared by the Object Tree and the Resource Tree. */
export function rowLabel(child) {
  return typeof child?.label === "string" ? child.label : "(unnamed)";
}

/** Class names and summary joined for display; empty when there are none. */
export function rowSummaryText(child) {
  const classes = Array.isArray(child?.class)
    ? child.class.filter((value) => typeof value === "string").join(", ")
    : "";
  return [classes, child?.summary]
    .filter((value) => typeof value === "string" && value.length > 0)
    .join(" · ");
}

function createNode(entry, path) {
  return {
    entry,
    path,
    sweep: null,
    loadedEnd: 0,
    expanded: false,
    children: [],
    seen: new Set(),
    nextOffset: null,
    total: null,
    loaded: false,
    stale: false,
    loading: false,
    error: null,
    errorStale: false,
    failedOffset: 0,
    generation: 0,
    requestId: null,
    // Checked listings: the token of the page that listed each child, by id,
    // and the token to send with the next page.
    pageTokens: new Map(),
    nextToken: null,
    // Waiting for a refresh of the parent to give it a fresh listing.
    awaiting: false,
  };
}

/**
 * Creates the explorer of one session. With `checked` (the session declared
 * `resource_tokens`) every request carries a listing token.
 */
export function createExplorer(options = {}) {
  return {
    checked: options.checked === true,
    // Automatic recovery from a stale answer: "idle", "running" while the
    // refresh it started is in flight, or "exhausted" when that refresh met
    // another stale answer. It is idle again once nothing is in flight.
    recovery: "idle",
    showHidden: false,
    root: createNode(null, []),
    nodes: new Map(),
    opening: new Set(),
    closed: false,
    // The producer announced a change that no fetch started since has covered.
    dirty: false,
  };
}

function pathKey(path) {
  return JSON.stringify(path);
}

/** The path of a child listed under `node`. */
export function childPath(node, id) {
  return [...node.path, id];
}

/**
 * Returns the record at a path (an array of node ids from the root),
 * creating it on first use; an empty or missing path is the root.
 */
export function nodeFor(explorer, path, entry = null) {
  if (!Array.isArray(path) || path.length === 0) return explorer.root;
  const key = pathKey(path);
  let node = explorer.nodes.get(key);
  if (!node) {
    node = createNode(entry, [...path]);
    explorer.nodes.set(key, node);
  } else if (entry) node.entry = entry;
  return node;
}

/** The record of the node that lists `node`, or null for the root. */
function parentOf(explorer, node) {
  if (node.path.length === 0) return null;
  return node.path.length === 1
    ? explorer.root
    : explorer.nodes.get(pathKey(node.path.slice(0, -1))) ?? null;
}

/** The existing record of a child listed under `node`, if any. */
export function existingChild(explorer, node, id) {
  return explorer.nodes.get(pathKey(childPath(node, id)));
}

/** A stable string for a node's path, usable as a DOM key. */
export function nodeKey(node) {
  return pathKey(node.path);
}

/** The node id sent in `resources/children`; `null` addresses the root. */
export function nodeIdOf(node) {
  return node.path.length === 0 ? null : node.path[node.path.length - 1];
}

function hasId(entry) {
  return typeof entry?.id === "string" && entry.id.length > 0;
}

/** Whether the viewer may offer an expand control for the entry. */
export function canExpand(entry) {
  return entry?.has_children === true && hasId(entry) &&
    typeof entry.unavailable !== "string";
}

/** Whether the viewer may offer an Open control for the entry. */
export function canOpen(entry) {
  return entry?.viewable === true && hasId(entry) &&
    typeof entry.unavailable !== "string";
}

/**
 * Children to show. Only the `hidden` field decides; labels are never
 * inspected.
 */
export function visibleChildren(node, showHidden) {
  return showHidden
    ? node.children
    : node.children.filter((entry) => entry?.hidden !== true);
}

export function hiddenCount(node) {
  return node.children.reduce(
    (count, entry) => count + (entry?.hidden === true ? 1 : 0),
    0,
  );
}

/** A next page is available whatever the hidden filter shows. */
export function hasMore(node) {
  return node.nextOffset !== null;
}

/**
 * Begins a fetch. Offset 0 supersedes any fetch in flight; a later page is
 * allowed only at the announced next offset while nothing else is loading.
 * With `refresh` an already loaded node is fetched again as a sweep: its
 * current listing stays in place while the pages are read again from offset 0
 * (see `finishLoad`), and the caller keeps requesting the offset the result
 * announces as `continueAt`. Returns null when the fetch must not be sent,
 * otherwise the token for `finishLoad` or `failLoad` and the id of the
 * superseded request, if any.
 */
export function startLoad(explorer, node, offset, options = {}) {
  if (explorer.closed) return null;
  // A node that waits for its parent's fresh listing is fetched only by the
  // refresh that follows that listing (`follow`), never by a retry or a next
  // page that would use a token of the old listing.
  if (node.awaiting && !(offset === 0 && options.follow)) return null;
  let listingToken = null;
  if (explorer.checked) {
    listingToken = offset === 0
      ? (node.path.length === 0
        ? null
        : parentOf(explorer, node)?.pageTokens.get(nodeIdOf(node)) ?? null)
      : (node.sweep ? node.sweep.nextToken : node.nextToken);
    // A checked listing never falls back to an unchecked request.
    if (listingToken === null && !(offset === 0 && node.path.length === 0)) {
      return { stale: true };
    }
  }
  let cancelId = null;
  if (offset === 0) {
    node.generation++;
    cancelId = node.requestId;
    node.stale = false;
    // A sweep left behind by a failed first page is retried as a sweep: only
    // a failure keeps `node.sweep` set when a fetch starts at offset 0.
    node.sweep = (options.refresh || node.sweep) && node.loaded
      ? {
        end: node.loadedEnd,
        children: [],
        seen: new Set(),
        pageTokens: new Map(),
        nextOffset: 0,
        nextToken: null,
      }
      : null;
    node.awaiting = false;
  } else if (node.sweep) {
    if (node.loading || node.sweep.nextOffset !== offset) return null;
  } else if (node.loading || node.nextOffset !== offset) {
    return null;
  }
  node.loading = true;
  node.error = null;
  node.errorStale = false;
  node.requestId = null;
  return {
    generation: node.generation,
    offset,
    cancelId,
    sweep: node.sweep !== null,
    params: childrenParams(explorer, node, offset, listingToken),
  };
}

function childrenParams(explorer, node, offset, listingToken) {
  const params = { node: nodeIdOf(node), offset, limit: RESOURCE_PAGE_SIZE };
  if (explorer.checked) {
    if (listingToken === null) params.want_token = true;
    else params.token = listingToken;
  }
  return params;
}

/**
 * The params of `resources/open` for a child listed under `parent`, or null
 * when a checked listing has no token for it (the listing must be read again).
 */
export function openParams(explorer, parent, child) {
  if (!explorer.checked) return { node: child.id };
  const token = parent.pageTokens.get(child.id);
  return typeof token === "string" ? { node: child.id, token } : null;
}

/** Whether a failed request was answered as stale. */
export function isStale(error) {
  return error?.code === "unavailable" && error?.details?.reason === "stale";
}

export function isCurrent(explorer, node, token) {
  return !explorer.closed && node.generation === token.generation;
}

function nextOffsetOf(result, offset) {
  return Number.isSafeInteger(result.next_offset) && result.next_offset > offset
    ? result.next_offset
    : null;
}

/** Whether a listed child of `node` is expanded but not in `seen`. */
function expandedMissing(explorer, node, seen) {
  const depth = node.path.length + 1;
  for (const record of explorer.nodes.values()) {
    if (
      record.expanded && record.path.length === depth &&
      !seen.has(record.path[depth - 1]) && isChildPath(node.path, record.path)
    ) return true;
  }
  return false;
}

function isChildPath(parent, path) {
  return path.length === parent.length + 1 &&
    parent.every((id, index) => path[index] === id);
}

/**
 * Applies a `resources/children` result. A stale token is ignored. Offset 0
 * replaces the listing; a later page appends the entries whose ids are new.
 * Entries without an id are never treated as duplicates.
 *
 * A node's record is discarded only when this result ends the listing
 * (`next_offset` null) and the node is not in it; a listing that is read only
 * in part, such as the first page after a refresh, keeps every record.
 *
 * A sweep (see `startLoad`) collects the fresh pages aside and swaps them in
 * when it is complete, so the listing the user sees does not shrink while
 * pages are in flight. It is complete once the fresh pages reach the end of
 * what was loaded before and every expanded child has been found again, or
 * the listing ends. Until then the result carries `continueAt`, the offset of
 * the next fetch.
 *
 * Returns the request ids of fetches that dropped nodes had in flight.
 */
export function finishLoad(explorer, node, token, result) {
  if (!isCurrent(explorer, node, token)) {
    return { applied: false, cancelIds: [], continueAt: null };
  }
  if (
    !result || typeof result !== "object" || result.offset !== token.offset ||
    !Array.isArray(result.children)
  ) {
    throw new Error("The producer returned an invalid resource children page.");
  }
  const pageToken = explorer.checked ? result.token : null;
  if (explorer.checked && typeof pageToken !== "string") {
    throw new Error("The producer returned a checked page without a token.");
  }
  const sweep = token.sweep && node.sweep ? node.sweep : null;
  let children = sweep ? sweep.children : node.children;
  let seen = sweep ? sweep.seen : node.seen;
  let pageTokens = sweep ? sweep.pageTokens : node.pageTokens;
  if (!sweep && token.offset === 0) {
    children = [];
    seen = new Set();
    pageTokens = new Map();
  }
  for (const entry of result.children) {
    if (!entry || typeof entry !== "object" || Array.isArray(entry)) continue;
    if (hasId(entry)) {
      if (seen.has(entry.id)) continue;
      seen.add(entry.id);
      if (pageToken !== null) pageTokens.set(entry.id, pageToken);
      const path = childPath(node, entry.id);
      if (entry.has_children === true || explorer.nodes.has(pathKey(path))) {
        nodeFor(explorer, path, entry);
      }
    }
    children.push(entry);
  }
  const next = nextOffsetOf(result, token.offset);
  node.total = Number.isSafeInteger(result.total_children) &&
      result.total_children >= 0
    ? result.total_children
    : null;
  node.loaded = true;
  node.loading = false;
  node.error = null;
  node.errorStale = false;
  node.requestId = null;
  if (
    sweep && next !== null &&
    (next < sweep.end || expandedMissing(explorer, node, seen))
  ) {
    sweep.nextOffset = next;
    sweep.nextToken = pageToken;
    return { applied: true, cancelIds: [], continueAt: next, follow: [] };
  }
  node.sweep = null;
  node.children = children;
  node.seen = seen;
  node.pageTokens = pageTokens;
  node.nextOffset = next;
  node.nextToken = next === null ? null : pageToken;
  node.loadedEnd = next ?? token.offset + result.children.length;
  const cancelIds = [];
  if (next === null) {
    // The whole listing is known: records of nodes that are not in it are gone.
    for (const record of [...explorer.nodes.values()]) {
      if (
        isChildPath(node.path, record.path) &&
        !seen.has(record.path[record.path.length - 1])
      ) {
        cancelIds.push(...dropSubtree(explorer, record.path));
      }
    }
  }
  const follow = followRefresh(explorer, node);
  settleRecovery(explorer);
  return { applied: true, cancelIds, continueAt: null, follow };
}

/**
 * After a node's listing is complete, the expanded children that wait for a
 * fresh listing (or were marked stale) and can still be expanded are returned
 * to be read again; the others stop waiting and are read again only when they
 * are next expanded.
 */
function followRefresh(explorer, node) {
  const follow = [];
  const listed = new Map();
  for (const entry of node.children) {
    if (hasId(entry)) listed.set(entry.id, entry);
  }
  for (const record of explorer.nodes.values()) {
    if (!isChildPath(node.path, record.path)) continue;
    const entry = listed.get(record.path[record.path.length - 1]);
    if (
      record.expanded && (record.awaiting || record.stale) && canExpand(entry)
    ) {
      record.awaiting = true;
      follow.push(record);
    } else if (record.awaiting) {
      retireWaiting(explorer, record.path);
    }
  }
  return follow;
}

/**
 * Stops the wait of the record at a path and of everything below it. Each one
 * is marked stale, whether or not it was ever loaded, so it is read again when
 * it is next expanded or when its parent's listing is next complete.
 */
function retireWaiting(explorer, path) {
  for (const record of explorer.nodes.values()) {
    if (
      record.awaiting && record.path.length >= path.length &&
      path.every((id, index) => record.path[index] === id)
    ) {
      record.awaiting = false;
      record.stale = true;
    }
  }
}

function settleRecovery(explorer) {
  if (explorer.recovery !== "idle" && !isFetching(explorer)) {
    explorer.recovery = "idle";
  }
}

/**
 * Records a failed fetch unless a newer one has replaced it. With `stale` the
 * failure is a stale answer that is not recovered automatically, which a
 * refresh rather than a retry of the same page can resolve.
 */
export function failLoad(explorer, node, token, message, options = {}) {
  if (!isCurrent(explorer, node, token)) return false;
  node.loading = false;
  node.requestId = null;
  node.error = message;
  node.errorStale = options.stale === true;
  node.failedOffset = token.offset;
  // The children that waited for this listing will not get it now.
  for (const record of explorer.nodes.values()) {
    if (record.awaiting && isChildPath(node.path, record.path)) {
      retireWaiting(explorer, record.path);
    }
  }
  settleRecovery(explorer);
  // A failure says nothing about change notices: `dirty` stays as it is, so a
  // notice that arrived while the sweep ran is not lost. After a failure the
  // caller checks whether a refresh is due, as after a completed fetch: a
  // notice still pending starts one, and with none pending nothing is
  // retried. `refreshAll` is the only place that clears the flag, so a
  // failing fetch cannot retry in a loop.
  return true;
}

/** Removes the record at a path and the records of everything below it. */
function dropSubtree(explorer, path) {
  const cancelIds = [];
  for (const [key, record] of [...explorer.nodes]) {
    if (
      record.path.length >= path.length &&
      path.every((id, index) => record.path[index] === id)
    ) {
      if (record.requestId) cancelIds.push(record.requestId);
      record.generation++;
      record.loading = false;
      explorer.nodes.delete(key);
    }
  }
  return cancelIds;
}

/**
 * Expands a node. Returns true when its children must be fetched: they were
 * never loaded, or a refresh passed while the node was out of sight. While the
 * parent's listing is being read again the node waits for it instead, so it is
 * fetched with a token from the fresh listing (see `finishLoad`).
 */
export function expand(explorer, node) {
  node.expanded = true;
  if (explorer.closed || node.loading) return false;
  const parent = parentOf(explorer, node);
  if (parent && (parent.awaiting || (parent.loading && parent.sweep))) {
    node.awaiting = true;
    return false;
  }
  return !node.loaded || node.stale;
}

/**
 * Collapses a node and retires any fetch in flight for it. Returns the id of
 * the request to cancel, or null.
 */
export function collapse(node, explorer = null) {
  node.expanded = false;
  if (explorer) retireWaiting(explorer, node.path);
  if (node.sweep) {
    node.sweep = null;
    if (node.loaded) node.stale = true;
  }
  node.generation++;
  const cancelId = node.requestId;
  node.requestId = null;
  node.loading = false;
  // The cancelled fetch may have been the last one of a recovery.
  if (explorer) settleRecovery(explorer);
  return cancelId;
}

/**
 * Prepares a refresh. Only the root is returned to be fetched again, as a
 * sweep from offset 0. The expanded nodes the user can currently see (those
 * reachable through expanded parents) wait for their parent's fresh listing:
 * `finishLoad` returns them in `follow` once it is complete, so each one is
 * read with a token from that listing. Every other loaded node is marked stale
 * so it is fetched again when it is next expanded. Every fetch in flight below
 * the root is retired.
 */
export function refreshAll(explorer) {
  // The change notices received so far are covered by the fetches this starts;
  // one that arrives while they run sets the flag again.
  explorer.dirty = false;
  const reached = new Set();
  const walk = (node) => {
    reached.add(node);
    for (const entry of node.children) {
      if (!hasId(entry)) continue;
      const child = existingChild(explorer, node, entry.id);
      if (child?.expanded && !reached.has(child)) walk(child);
    }
  };
  walk(explorer.root);
  const cancelIds = [];
  for (const node of explorer.nodes.values()) {
    if (node.requestId) cancelIds.push(node.requestId);
    node.requestId = null;
    node.generation++;
    node.loading = false;
    node.sweep = null;
    node.awaiting = reached.has(node);
    // A first fetch retired here must run again as well.
    if (!node.awaiting) node.stale = true;
  }
  return { targets: [explorer.root], cancelIds };
}

/**
 * Restarts the listing: every node is forgotten and every fetch in flight is
 * retired, and only the root is returned to be fetched from offset 0. Unlike a
 * refresh, nothing that was loaded or expanded is read again, so no page read
 * for the restart pushes out the token of a page the user acts on next. A
 * producer that keeps only a limited number of checked pages can otherwise
 * expire the early pages of a large listing during every refresh. The hidden
 * filter and the Opens in flight are kept.
 */
export function restartExplorer(explorer) {
  const cancelIds = [];
  for (const node of [explorer.root, ...explorer.nodes.values()]) {
    if (node.requestId) cancelIds.push(node.requestId);
    node.requestId = null;
    node.generation++;
    node.loading = false;
    node.awaiting = false;
  }
  explorer.nodes.clear();
  explorer.root = createNode(null, []);
  explorer.recovery = "idle";
  // The fetch this starts covers the change notices received so far.
  explorer.dirty = false;
  return { targets: [explorer.root], cancelIds };
}

/**
 * Starts the automatic refresh that answers a stale response. Returns true when
 * it should start; false when the refresh started for an earlier stale answer
 * is still in flight, so a listing that keeps changing is not read again and
 * again: the caller reports the failure and leaves the next step to the user.
 */
export function beginStaleRecovery(explorer) {
  if (explorer.closed) return false;
  if (explorer.recovery === "idle") {
    explorer.recovery = "running";
    return true;
  }
  explorer.recovery = "exhausted";
  return false;
}

/** Whether any record has a fetch in flight. */
export function isFetching(explorer) {
  if (explorer.root.loading) return true;
  for (const node of explorer.nodes.values()) {
    if (node.loading || node.awaiting) return true;
  }
  return false;
}

/**
 * Records that the producer announced a change (`resources/changed`). It only
 * raises a flag: nothing in flight is cancelled, so a run of notices cannot
 * keep a refresh from finishing.
 */
export function markChanged(explorer) {
  if (!explorer.closed) explorer.dirty = true;
}

/**
 * Whether an automatic refresh should start now: a change is pending and no
 * fetch is in flight. The caller checks this when a fetch completes and when a
 * hidden explorer becomes visible, and starts the refresh with `refreshAll`,
 * which clears the flag. While a refresh runs the flag stays up, which makes
 * the refresh that follows it (the trailing refresh) start from the check made
 * when its last fetch completes.
 */
export function refreshDue(explorer) {
  return explorer.dirty && !explorer.closed && !isFetching(explorer);
}

/** Marks an Open as sent; false when one is already in flight for the node. */
export function beginOpen(explorer, id) {
  if (explorer.closed || explorer.opening.has(id)) return false;
  explorer.opening.add(id);
  return true;
}

export function endOpen(explorer, id) {
  explorer.opening.delete(id);
}

/** Ends the explorer: late responses are dropped. */
export function closeExplorer(explorer) {
  explorer.closed = true;
  explorer.opening.clear();
  explorer.nodes.clear();
}

/**
 * Remembers which views were first announced with reason "resource", so the
 * viewer keeps treating them as resource views after a later generation
 * arrives with another reason such as "refresh" or "tracked".
 */
export function createResourceViewTracker() {
  const views = new Set();
  const key = (session, view) => JSON.stringify([session, view]);
  return {
    note(session, descriptor) {
      const id = key(session, descriptor?.view);
      if (descriptor?.reason === "resource") views.add(id);
    },
    has(session, view) {
      return views.has(key(session, view));
    },
    forget(session, view) {
      views.delete(key(session, view));
    },
    forgetSession(session) {
      for (const id of [...views]) {
        if (JSON.parse(id)[0] === session) views.delete(id);
      }
    },
  };
}
