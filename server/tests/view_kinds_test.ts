import { assert, assertEquals } from "./assert.ts";
import { acceptsViewKinds, HOST_VIEW_KINDS } from "../hub.ts";
import { startServer } from "../main.ts";

const encoder = new TextEncoder();
const decoder = new TextDecoder();
const DECLARED = "view_kinds=grid,tree,object";

Deno.test("browser view kind declarations must cover the hub's kinds", () => {
  const accepts = (query: string) =>
    acceptsViewKinds(new URLSearchParams(query));
  assertEquals(HOST_VIEW_KINDS, ["grid", "tree", "object"]);
  assert(accepts(DECLARED));
  assert(accepts("view_kinds=object,grid,tree"));
  assert(accepts("view_kinds=grid%2Ctree%2Cobject"));
  assert(accepts("view_kinds=grid,tree,object,future_kind"));
  assert(accepts(`token=x&${DECLARED}`));

  assert(!accepts(""));
  assert(!accepts("view_kinds="));
  assert(!accepts("view_kinds=grid,tree"));
  assert(!accepts("view_kinds=grid,,tree,object"));
  assert(!accepts("view_kinds=grid,tree,object,"));
  assert(!accepts("view_kinds=grid, tree,object"));
  assert(!accepts("view_kinds=Grid,tree,object"));
  assert(!accepts("view_kinds=grid,tree,object,grid"));
  assert(!accepts(`${DECLARED}&${DECLARED}`));
  assert(!accepts(`view_kinds=grid,tree,object,${"x".repeat(65)}`));
  assert(
    !accepts(
      `view_kinds=grid,tree,object,${
        Array.from({ length: 14 }, (_, i) => `k${i}`).join(",")
      }`,
    ),
  );
});

type SocketEvent =
  | { type: "message"; data: Record<string, unknown> }
  | { type: "close"; code: number; reason: string };

function openBrowser(
  url: string,
  query: string,
  onOpen?: (socket: WebSocket) => void,
): { events: SocketEvent[]; closed: Promise<void>; socket: WebSocket } {
  const parsed = new URL(url);
  const socket = new WebSocket(
    `ws://${parsed.host}/ws${query ? `?${query}` : ""}`,
    { headers: { origin: parsed.origin } } as unknown as string[],
  );
  const events: SocketEvent[] = [];
  const closed = new Promise<void>((resolve) => {
    socket.onopen = () => onOpen?.(socket);
    socket.onmessage = (event) =>
      events.push({ type: "message", data: JSON.parse(String(event.data)) });
    socket.onclose = (event) => {
      events.push({ type: "close", code: event.code, reason: event.reason });
      resolve();
    };
  });
  return { events, closed, socket };
}

async function nextMessage(
  events: SocketEvent[],
  type: string,
  timeoutMs = 5_000,
): Promise<Record<string, unknown>> {
  const deadline = Date.now() + timeoutMs;
  while (Date.now() < deadline) {
    const found = events.find((event) =>
      event.type === "message" && event.data.type === type
    );
    if (found?.type === "message") return found.data;
    await new Promise((resolve) => setTimeout(resolve, 10));
  }
  throw new Error(`No ${type} message arrived.`);
}

// Waits for the host to close a refused connection; a connection that stays
// open, as an attached one would, fails the test instead of hanging it.
async function closedWithin(
  browser: { closed: Promise<void>; socket: WebSocket },
  timeoutMs = 5_000,
): Promise<void> {
  let timer: ReturnType<typeof setTimeout> | undefined;
  try {
    await Promise.race([
      browser.closed,
      new Promise<never>((_, reject) => {
        timer = setTimeout(
          () => reject(new Error("The host did not close the connection.")),
          timeoutMs,
        );
      }),
    ]);
  } catch (error) {
    browser.socket.close();
    throw error;
  } finally {
    clearTimeout(timer);
  }
}

// Lines the producer receives from the hub.
function readLines(connection: Deno.Conn): string[] {
  const lines: string[] = [];
  let buffer = "";
  (async () => {
    try {
      for await (const chunk of connection.readable) {
        buffer += decoder.decode(chunk, { stream: true });
        let newline;
        while ((newline = buffer.indexOf("\n")) >= 0) {
          lines.push(buffer.slice(0, newline));
          buffer = buffer.slice(newline + 1);
        }
      }
    } catch {
      // The connection was closed by the test.
    }
  })();
  return lines;
}

async function writeLine(connection: Deno.Conn, value: unknown) {
  const bytes = encoder.encode(`${JSON.stringify(value)}\n`);
  let written = 0;
  while (written < bytes.length) {
    written += await connection.write(bytes.subarray(written));
  }
}

Deno.test({
  name:
    "the host declares its view kinds and refuses pages that cannot display them",
  sanitizeOps: false,
  sanitizeResources: false,
  async fn() {
    const cacheDir = await Deno.makeTempDir({ prefix: "jdv-view-kinds-" });
    const server = await startServer({ mode: "tcp", httpPort: 0, cacheDir });
    const sockets: WebSocket[] = [];
    let producer: Deno.Conn | undefined;
    try {
      const discovery = JSON.parse(
        await Deno.readTextFile(server.discoveryPath),
      );
      assertEquals(discovery.host, { view_kinds: ["grid", "tree", "object"] });
      assertEquals(discovery.socketPath, server.socketPath);

      const address = new URL(server.socketPath);
      producer = await Deno.connect({
        hostname: address.hostname,
        port: Number(address.port),
      });
      const received = readLines(producer);
      await writeLine(producer, {
        method: "hello",
        params: {
          protocol: 1,
          session: "r-1-1",
          producer: { name: "test", version: "1" },
          view_kinds: ["grid", "tree", "object"],
          limits: {
            max_unacked_frames: 128,
            max_unacked_bytes: 512 * 1024,
            queue_messages: 128,
            queue_bytes: 1024 * 1024,
            max_request_bytes: 1024 * 1024,
            max_message_bytes: 1024 * 1024,
          },
        },
      });
      await writeLine(producer, {
        method: "view/open",
        params: {
          view: "v-1",
          generation: 1,
          title: "f",
          reason: "register",
          kind: "object",
          access: "snapshot",
          encoding: "jdv-json",
          representations: [
            { type: "jdv.source", media_type: "text/plain", data: "f" },
          ],
        },
      });

      const request = {
        type: "request",
        id: "b-1",
        session: "r-1-1",
        method: "view/close",
        params: { view: "v-1", generation: 1 },
      };
      for (
        const query of [
          "",
          "view_kinds=grid,tree",
          "view_kinds=grid,tree,object,grid",
          `${DECLARED}&${DECLARED}`,
        ]
      ) {
        const refused = openBrowser(server.url, query, (socket) => {
          // A request sent at once is never forwarded to the producer.
          socket.send(JSON.stringify(request));
        });
        sockets.push(refused.socket);
        await closedWithin(refused);
        assertEquals({ query, events: refused.events }, {
          query,
          events: [
            {
              type: "message",
              data: {
                type: "error",
                code: "reload_required",
                message:
                  "This page is out of date. Reload the page to view data from this host.",
              },
            },
            { type: "close", code: 4000, reason: "reload_required" },
          ],
        });
      }

      // A page that declares the kinds attaches and receives the open view.
      const accepted = openBrowser(server.url, DECLARED);
      sockets.push(accepted.socket);
      const welcome = await nextMessage(accepted.events, "welcome");
      const sessions = welcome.sessions as {
        views: { params: { view: string; kind: string } }[];
      }[];
      assertEquals(sessions.length, 1);
      assertEquals(sessions[0].views.map((view) => view.params.kind), [
        "object",
      ]);
      assert(
        !received.some((line) => line.includes("view/close")),
        "A refused page's request reached the producer.",
      );
      // The same request from an attached page is forwarded.
      accepted.socket.send(JSON.stringify({ ...request, id: "b-2" }));
      const deadline = Date.now() + 5_000;
      while (
        !received.some((line) => line.includes("view/close")) &&
        Date.now() < deadline
      ) await new Promise((resolve) => setTimeout(resolve, 10));
      const forwarded = received.filter((line) => line.includes("view/close"));
      assertEquals(forwarded.length, 1);
    } finally {
      for (const socket of sockets) {
        if (socket.readyState === WebSocket.OPEN) socket.close();
      }
      producer?.close();
      await server.close();
      await Deno.remove(cacheDir, { recursive: true });
    }
  },
});

Deno.test({
  name: "Origin and token checks precede the view kind check",
  sanitizeOps: false,
  sanitizeResources: false,
  async fn() {
    const cacheDir = await Deno.makeTempDir({ prefix: "jdv-view-kinds-" });
    const token = "view-kinds-token-value";
    const server = await startServer({
      mode: "tcp",
      httpPort: 0,
      cacheDir,
      token,
    });
    try {
      const parsed = new URL(server.url);
      const upgrade = async (query: string, origin: string) => {
        const response = await fetch(`http://${parsed.host}/ws?${query}`, {
          headers: {
            origin,
            connection: "Upgrade",
            upgrade: "websocket",
            "sec-websocket-version": "13",
            "sec-websocket-key": btoa("0123456789abcdef"),
          },
        });
        await response.body?.cancel();
        return response.status;
      };
      // Without the token or with a foreign Origin, the request is refused
      // over HTTP whatever the page declares.
      assertEquals(await upgrade("view_kinds=grid", parsed.origin), 403);
      assertEquals(await upgrade(DECLARED, parsed.origin), 403);
      assertEquals(
        await upgrade(`token=${token}`, "http://attacker.invalid"),
        403,
      );
      const refused = openBrowser(server.url, `token=${token}`);
      await closedWithin(refused);
      assertEquals(refused.events.at(-1), {
        type: "close",
        code: 4000,
        reason: "reload_required",
      });
    } finally {
      await server.close();
      await Deno.remove(cacheDir, { recursive: true });
    }
  },
});
