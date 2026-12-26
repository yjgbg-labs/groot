/** @jsxImportSource @opentui/solid */
import { Plugin } from "@opencode/plugin/tui";
import type { JSX } from "@opentui/solid";
import { createMemo, createSignal, type Accessor, type Setter } from "solid-js";
import { GrootWidgetRpc, type WidgetColor, type WidgetItem, type WidgetStatePayload } from "./rpc";

interface RowSignals {
  readonly label: Accessor<string>;
  readonly setLabel: Setter<string>;
  readonly value: Accessor<string>;
  readonly setValue: Setter<string>;
  readonly color: Accessor<WidgetColor>;
  readonly setColor: Setter<WidgetColor>;
}

function createWidgetStore() {
  const rows = new Map<string, RowSignals>();
  const [keys, setKeys] = createSignal<readonly string[]>([]);
  const [connected, setConnected] = createSignal<boolean | null>(null);

  function apply(payload: WidgetStatePayload) {
    setConnected(payload.connected);
    const nextKeys: string[] = [];
    const seen = new Set<string>();

    for (const item of payload.items) {
      seen.add(item.key);
      nextKeys.push(item.key);
      const nextValue = item.value?.trim() || "";
      const existing = rows.get(item.key);
      if (existing) {
        if (existing.label() !== item.label) existing.setLabel(item.label);
        if (existing.value() !== nextValue) existing.setValue(nextValue);
        if (existing.color() !== item.color) existing.setColor(item.color);
      } else {
        const [label, setLabel] = createSignal(item.label);
        const [value, setValue] = createSignal(nextValue);
        const [color, setColor] = createSignal<WidgetColor>(item.color);
        rows.set(item.key, { label, setLabel, value, setValue, color, setColor });
      }
    }

    for (const key of rows.keys()) {
      if (!seen.has(key)) rows.delete(key);
    }

    const currentKeys = keys();
    const sameOrder =
      currentKeys.length === nextKeys.length &&
      currentKeys.every((key, idx) => key === nextKeys[idx]);
    if (!sameOrder) {
      setKeys(nextKeys);
    }
  }

  function markOffline() {
    if (connected() !== null) {
      setConnected(false);
    }
  }

  return {
    keys,
    connected,
    getRow: (key: string) => rows.get(key),
    apply,
    markOffline,
  };
}

function isStatePayload(raw: unknown): raw is WidgetStatePayload {
  if (!raw || typeof raw !== "object" || Array.isArray(raw)) return false;
  const record = raw as Record<string, unknown>;
  return typeof record.connected === "boolean" && typeof record.revision === "string" && Array.isArray(record.items);
}

function GrootSidebarRow(props: { context: Plugin.Context; row: RowSignals }) {
  const theme = props.context.theme;

  const itemFg = (color: WidgetColor) => {
    if (color === "red") return theme.text.feedback.error.base;
    if (color === "yellow") return theme.text.feedback.warning.base;
    return theme.text.feedback.success.base;
  };

  const labelNode = createMemo(() => (
    <text fg={theme.text.base} wrapMode="none" flexShrink={0}>
      {props.row.label()}
    </text>
  ));

  const valueNode = createMemo(() => {
    const val = props.row.value();
    const fg = itemFg(props.row.color());
    return (
      <text fg={fg} wrapMode="none" truncate flexShrink={1} minWidth={0}>
        {val || "●"}
      </text>
    );
  });

  return (
    <box flexDirection="row" justifyContent="space-between" gap={1} minWidth={0}>
      {labelNode as unknown as JSX.Element}
      {valueNode as unknown as JSX.Element}
    </box>
  );
}

function GrootSidebarSection(props: {
  context: Plugin.Context;
  store: ReturnType<typeof createWidgetStore>;
}) {
  const theme = props.context.theme;

  const offlineNode = createMemo(() => {
    const status = props.store.connected();
    if (status !== false) return null;
    return (
      <box flexDirection="row" justifyContent="space-between" gap={1} minWidth={0}>
        <text fg={theme.text.base} wrapMode="none" flexShrink={0}>
          GROOT
        </text>
        <text fg={theme.text.feedback.warning.base} wrapMode="none" truncate flexShrink={1} minWidth={0}>
          offline
        </text>
      </box>
    );
  });

  const rowsNode = createMemo(() => {
    const status = props.store.connected();
    const orderedKeys = props.store.keys();
    if (status === null) return null;
    if (status && orderedKeys.length === 0) return null;

    return (
      <box flexDirection="column" minWidth={0}>
        {offlineNode as unknown as JSX.Element}
        {orderedKeys.map((key: string) => {
          const row = props.store.getRow(key);
          return row ? <GrootSidebarRow context={props.context} row={row} /> : null;
        })}
      </box>
    );
  });

  return <box flexDirection="column" minWidth={0}>{rowsNode as unknown as JSX.Element}</box>;
}

export { createWidgetStore };
export type { WidgetItem };

export default Plugin.define({
  id: "groot",
  setup(context) {
    const store = createWidgetStore();
    const rpc = context.client.rpc(GrootWidgetRpc);
    let disposed = false;
    let initRetryTimer: ReturnType<typeof setTimeout> | undefined;

    const syncSnapshot = async (notifyOnError = false, retryAttempt = 0) => {
      try {
        const result = await rpc.snapshot({});
        if (!disposed && isStatePayload(result)) {
          store.apply(result);
        }
      } catch (error) {
        if (!disposed) {
          store.markOffline();
          if (store.connected() === null && retryAttempt < 3) {
            initRetryTimer = setTimeout(() => {
              void syncSnapshot(false, retryAttempt + 1);
            }, 400 * (retryAttempt + 1));
          }
          if (notifyOnError) {
            context.ui.toast.show({
              title: "Groot",
              message: error instanceof Error ? error.message : "Failed to refresh Groot status",
              variant: "warning",
            });
          }
        }
      }
    };

    context.keymap.layer(() => ({
      mode: "global",
      commands: [
        {
          id: "groot.widget.refresh",
          title: "Refresh Groot sidebar status",
          group: "Groot",
          palette: true,
          run: async () => {
            await syncSnapshot(true);
          },
        },
      ],
    }));

    const disposeSlot = context.ui.slot({
      append: "sidebar.content",
      render: () => <GrootSidebarSection context={context} store={store} />,
    });

    void syncSnapshot();
    const unsubscribe = rpc.events.on("updated", event => {
      if (!disposed && isStatePayload(event?.data)) {
        store.apply(event.data);
      }
    });
    const timer = setInterval(() => {
      void syncSnapshot();
    }, 15_000);

    return () => {
      disposed = true;
      if (initRetryTimer !== undefined) clearTimeout(initRetryTimer);
      clearInterval(timer);
      unsubscribe();
      disposeSlot();
    };
  },
});
