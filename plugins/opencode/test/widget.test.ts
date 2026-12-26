import { expect, test } from "bun:test";
import type { Plugin as ServerPlugin } from "@opencode/plugin";
import type { Plugin as TuiPlugin } from "@opencode/plugin/tui";
import { ApiClient, Catalog } from "../src/api";
import serverPlugin from "../src/index";
import { GrootWidgetRpc, type WidgetStatePayload } from "../src/rpc";
import tuiPlugin, { createWidgetStore } from "../src/tui";
import { startWidgetSync } from "../src/widget-sync";
import { document } from "./fixture";

function widgetOpenApi() {
  const doc = document() as any;
  doc.paths["/widget/subscribe"] = {
    get: {
      operationId: "widget.subscribe",
      "x-expose-on": ["cli"],
      responses: {
        "200": {
          description: "SSE stream",
          content: {
            "text/event-stream": {
              schema: { type: "object" },
            },
          },
        },
      },
    },
  };
  return doc;
}

async function waitFor(predicate: () => boolean, timeoutMs = 2_000): Promise<void> {
  const deadline = Date.now() + timeoutMs;
  while (!predicate()) {
    if (Date.now() >= deadline) throw new Error("Timed out waiting for condition");
    await Bun.sleep(10);
  }
}

test("widget SSE syncs sorted snapshots, skips unchanged heartbeats, preserves offline state and reconnects", async () => {
  let activeController: ReadableStreamDefaultController<Uint8Array> | null = null;
  let connections = 0;
  const encoder = new TextEncoder();

  const srv = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    fetch(req) {
      const url = new URL(req.url);
      if (url.pathname === "/openapi.json") return Response.json(widgetOpenApi());
      if (url.pathname === "/widget/subscribe") {
        connections++;
        const connNo = connections;
        const stream = new ReadableStream<Uint8Array>({
          start(controller) {
            activeController = controller;
            if (connNo === 1) {
              const first = {
                revision: "1",
                serverTime: "2026-12-26T00:00:00Z",
                items: [
                  { key: "b", label: "Router", value: "OK", color: "green", order: 20, updatedAt: "t1" },
                  { key: "a", label: "CPU", value: "85%", color: "yellow", order: 10, updatedAt: "t1" },
                ],
              };
              controller.enqueue(encoder.encode(`data: ${JSON.stringify(first)}\n\n`));
            } else {
              const second = {
                revision: "2",
                serverTime: "2026-12-26T00:00:05Z",
                items: [
                  { key: "a", label: "CPU", value: "40%", color: "green", order: 10, updatedAt: "t2" },
                ],
              };
              controller.enqueue(encoder.encode(`data: ${JSON.stringify(second)}\n\n`));
            }
          },
        });
        return new Response(stream, {
          headers: { "Content-Type": "text/event-stream" },
        });
      }
      return new Response("not found", { status: 404 });
    },
  });

  try {
    const client = new ApiClient(new Catalog(widgetOpenApi()), {
      baseUrl: srv.url.toString().replace(/\/$/, ""),
    });
    const emitted: WidgetStatePayload[] = [];
    const sync = startWidgetSync({
      client,
      baseBackoffMs: 25,
      maxBackoffMs: 50,
      watchdogMs: 5_000,
      onUpdate: state => {
        emitted.push(state);
      },
    });

    try {
      await waitFor(() => emitted.length === 1);
      expect(sync.snapshot().connected).toBe(true);
      expect(sync.snapshot().revision).toBe("1");
      expect(sync.snapshot().items.map(i => i.key)).toEqual(["a", "b"]);

      // Heartbeat with identical revision updates serverTime without emitting a duplicate RPC event
      activeController!.enqueue(
        encoder.encode(
          `data: ${JSON.stringify({
            revision: "1",
            serverTime: "2026-12-26T00:00:15Z",
            items: sync.snapshot().items,
          })}\n\n`,
        ),
      );
      await waitFor(() => sync.snapshot().serverTime === "2026-12-26T00:00:15Z");
      expect(emitted).toHaveLength(1);

      // Disconnect stream: flips connected=false while keeping last items, then reconnects to revision 2
      activeController!.close();
      await waitFor(() => emitted.some(e => !e.connected && e.revision === "1" && e.items.length === 2));
      await waitFor(() => sync.snapshot().connected && sync.snapshot().revision === "2");
      expect(sync.snapshot().items.map(i => `${i.key}:${i.value}`)).toEqual(["a:40%"]);
    } finally {
      await sync.stop();
    }
  } finally {
    await srv.stop(true);
  }
});

test("server plugin registers GrootWidgetRpc and bridges SSE updates to RPC events", async () => {
  const encoder = new TextEncoder();
  const srv = Bun.serve({
    hostname: "127.0.0.1",
    port: 0,
    fetch(req) {
      const url = new URL(req.url);
      if (url.pathname === "/openapi.json") return Response.json(widgetOpenApi());
      if (url.pathname === "/widget/subscribe") {
        const stream = new ReadableStream<Uint8Array>({
          start(controller) {
            controller.enqueue(
              encoder.encode(
                `data: ${JSON.stringify({
                  revision: "7",
                  serverTime: "2026-12-26T01:00:00Z",
                  items: [{ key: "k8s", label: "K8S PODS", value: "19/19 HEALTHY", color: "green", order: 1, updatedAt: "t" }],
                })}\n\n`,
              ),
            );
          },
        });
        return new Response(stream, { headers: { "Content-Type": "text/event-stream" } });
      }
      return Response.json("ok");
    },
  });

  try {
    const events: Array<{ name: string; payload: unknown }> = [];
    let rpcHandlers: any;
    let rpcDisposed = false;
    const cleanup = await serverPlugin.setup({
      options: { baseUrl: srv.url.toString().replace(/\/$/, "") },
      tool: {
        transform: async (cb: any) => {
          cb({ add() {}, namespace() {}, list: () => [], get: () => undefined, update() {}, remove() {} });
          return { dispose: async () => {} };
        },
      },
      rpc: {
        register: async (def: any, handlers: any) => {
          expect(def.id).toBe(GrootWidgetRpc.id);
          rpcHandlers = handlers;
          return {
            events: {
              emit: async (name: string, payload: unknown) => {
                events.push({ name, payload });
              },
            },
            dispose: async () => {
              rpcDisposed = true;
            },
          };
        },
      },
    } as unknown as ServerPlugin.Context);

    await waitFor(() => events.length >= 1);
    expect(events[0]!.name).toBe("updated");
    const snap = await rpcHandlers.snapshot({});
    expect(snap).toMatchObject({
      connected: true,
      revision: "7",
      items: [{ key: "k8s", label: "K8S PODS", value: "19/19 HEALTHY", color: "green", order: 1 }],
    });
    await cleanup!();
    expect(rpcDisposed).toBe(true);
  } finally {
    await srv.stop(true);
  }
});

test("TUI plugin updates only changed row values in place and registers sidebar.content slot", async () => {
  const store = createWidgetStore();
  store.apply({
    connected: true,
    revision: "1",
    serverTime: "t1",
    items: [
      { key: "a", label: "COVID19", value: "6%/41C", color: "green", order: 1, updatedAt: "t1" },
      { key: "b", label: "K8S PODS", value: "19/19 HEALTHY", color: "green", order: 2, updatedAt: "t1" },
    ],
  });
  const keysRef = store.keys();
  const rowA = store.getRow("a")!;
  const rowB = store.getRow("b")!;
  expect(keysRef).toEqual(["a", "b"]);
  expect(rowA.value()).toBe("6%/41C");

  // Updating value of 'a' keeps the exact same keys array reference and row instances
  store.apply({
    connected: true,
    revision: "2",
    serverTime: "t2",
    items: [
      { key: "a", label: "COVID19", value: "12%/45C", color: "yellow", order: 1, updatedAt: "t2" },
      { key: "b", label: "K8S PODS", value: "19/19 HEALTHY", color: "green", order: 2, updatedAt: "t1" },
    ],
  });
  expect(store.keys()).toBe(keysRef);
  expect(store.getRow("a")).toBe(rowA);
  expect(store.getRow("b")).toBe(rowB);
  expect(rowA.value()).toBe("12%/45C");
  expect(rowA.color()).toBe("yellow");

  let slotClaim: any;
  let slotDisposed = false;
  let unsubscribed = false;
  let layerFactory: (() => any) | undefined;
  let eventListener: ((event: any) => void) | undefined;
  let snapshotCalls = 0;

  const rgba = "#ffffff" as any;
  const cleanup = tuiPlugin.setup({
    options: {},
    theme: {
      text: {
        base: rgba,
        muted: rgba,
        feedback: {
          success: { base: rgba, muted: rgba },
          warning: { base: rgba, muted: rgba },
          error: { base: rgba, muted: rgba },
          info: { base: rgba, muted: rgba },
        },
      },
    },
    keymap: {
      layer: (fn: () => any) => {
        layerFactory = fn;
      },
    },
    ui: {
      slot: (claim: any) => {
        slotClaim = claim;
        return () => {
          slotDisposed = true;
        };
      },
      toast: { show() {} },
    },
    client: {
      rpc: (def: any) => {
        expect(def.id).toBe("groot");
        return {
          snapshot: async () => {
            snapshotCalls++;
            return {
              connected: true,
              revision: "1",
              serverTime: "2026-12-26T00:00:00Z",
              items: [{ key: "sys", label: "COVID19", value: "6%/41C", color: "green", order: 1, updatedAt: "t" }],
            };
          },
          events: {
            on: (name: string, handler: (ev: any) => void) => {
              expect(name).toBe("updated");
              eventListener = handler;
              return () => {
                unsubscribed = true;
              };
            },
          },
        };
      },
    },
  } as unknown as TuiPlugin.Context);

  expect(slotClaim.append).toBe("sidebar.content");
  expect(typeof slotClaim.render).toBe("function");
  expect(layerFactory).toBeDefined();
  const layer = layerFactory!();
  expect(layer.commands.map((c: any) => c.id)).toEqual(["groot.widget.refresh"]);

  await layer.commands[0].run();
  expect(snapshotCalls).toBeGreaterThanOrEqual(2);

  expect(eventListener).toBeDefined();
  eventListener!({
    type: "rpc.groot.updated",
    data: { connected: false, revision: "2", serverTime: "2026-12-26T00:01:00Z", items: [] },
  });

  (cleanup as () => void)();
  expect(slotDisposed).toBe(true);
  expect(unsubscribed).toBe(true);
});
