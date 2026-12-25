import type { ApiClient } from "./api";
import type { WidgetColor, WidgetItem, WidgetStatePayload } from "./rpc";

export interface WidgetSyncOptions {
  readonly client: ApiClient;
  readonly onUpdate?: (state: WidgetStatePayload) => void | Promise<void>;
  readonly watchdogMs?: number;
  readonly baseBackoffMs?: number;
  readonly maxBackoffMs?: number;
}

export interface WidgetSyncHandle {
  snapshot(): WidgetStatePayload;
  stop(): Promise<void>;
}

const validColors = new Set<string>(["red", "yellow", "green"]);

function parseItem(raw: unknown): WidgetItem | null {
  if (!raw || typeof raw !== "object" || Array.isArray(raw)) return null;
  const record = raw as Record<string, unknown>;
  if (typeof record.key !== "string" || !record.key) return null;
  if (typeof record.label !== "string" || !record.label) return null;
  const color = typeof record.color === "string" && validColors.has(record.color)
    ? (record.color as WidgetColor)
    : "green";
  const order = typeof record.order === "number" && Number.isFinite(record.order)
    ? Math.trunc(record.order)
    : 0;
  const value = typeof record.value === "string" ? record.value : null;
  const updatedAt = typeof record.updatedAt === "string" ? record.updatedAt : "";
  return { key: record.key, label: record.label, value, color, order, updatedAt };
}

function parseSnapshot(raw: unknown): { revision: string; serverTime: string; items: WidgetItem[] } | null {
  if (!raw || typeof raw !== "object" || Array.isArray(raw)) return null;
  const record = raw as Record<string, unknown>;
  if (typeof record.revision !== "string" || !Array.isArray(record.items)) return null;
  const items: WidgetItem[] = [];
  for (const entry of record.items) {
    const parsed = parseItem(entry);
    if (parsed) items.push(parsed);
  }
  items.sort((a, b) => (a.order !== b.order ? a.order - b.order : a.key.localeCompare(b.key)));
  return {
    revision: record.revision,
    serverTime: typeof record.serverTime === "string" ? record.serverTime : "",
    items,
  };
}

function abortableSleep(ms: number, signal: AbortSignal): Promise<void> {
  if (signal.aborted) return Promise.resolve();
  return new Promise(resolve => {
    const onAbort = () => {
      clearTimeout(timer);
      resolve();
    };
    const timer = setTimeout(() => {
      signal.removeEventListener("abort", onAbort);
      resolve();
    }, ms);
    signal.addEventListener("abort", onAbort, { once: true });
  });
}

export function startWidgetSync(options: WidgetSyncOptions): WidgetSyncHandle {
  const {
    client,
    onUpdate,
    watchdogMs = 45_000,
    baseBackoffMs = 1_000,
    maxBackoffMs = 30_000,
  } = options;

  let current: WidgetStatePayload = {
    connected: false,
    revision: "0",
    serverTime: "",
    items: [],
  };

  if (!client.catalog.streams.has("widget.subscribe")) {
    return {
      snapshot: () => current,
      stop: async () => {},
    };
  }

  const lifecycle = new AbortController();
  const notify = async (next: WidgetStatePayload) => {
    current = next;
    if (!lifecycle.signal.aborted && onUpdate) {
      try {
        await onUpdate(next);
      } catch {
        // Ignore transient RPC event emission errors during server reload/shutdown.
      }
    }
  };

  const loop = (async () => {
    let attempt = 0;
    while (!lifecycle.signal.aborted) {
      const connection = new AbortController();
      const forwardAbort = () => connection.abort();
      lifecycle.signal.addEventListener("abort", forwardAbort, { once: true });
      let watchdog: ReturnType<typeof setTimeout> | undefined;
      const resetWatchdog = () => {
        if (watchdog !== undefined) clearTimeout(watchdog);
        watchdog = setTimeout(() => connection.abort(), watchdogMs);
      };

      try {
        resetWatchdog();
        for await (const raw of client.subscribe("widget.subscribe", undefined, connection.signal)) {
          resetWatchdog();
          if (lifecycle.signal.aborted) break;
          const parsed = parseSnapshot(raw);
          if (!parsed) continue;
          attempt = 0;
          const changed = !current.connected || current.revision !== parsed.revision;
          const next: WidgetStatePayload = {
            connected: true,
            revision: parsed.revision,
            serverTime: parsed.serverTime,
            items: parsed.items,
          };
          if (changed) await notify(next);
          else current = next;
        }
      } catch {
        // Stream disconnection or watchdog timeout triggers backoff reconnect below.
      } finally {
        if (watchdog !== undefined) clearTimeout(watchdog);
        lifecycle.signal.removeEventListener("abort", forwardAbort);
        connection.abort();
      }

      if (lifecycle.signal.aborted) break;
      if (current.connected) {
        await notify({ ...current, connected: false });
      }
      const delay = Math.min(maxBackoffMs, baseBackoffMs * 2 ** Math.min(attempt, 5));
      attempt++;
      await abortableSleep(delay, lifecycle.signal);
    }
  })();

  return {
    snapshot: () => current,
    async stop() {
      lifecycle.abort();
      await loop;
    },
  };
}
