/** @jsxImportSource @opentui/solid */
import { Plugin } from "@opencode/plugin/tui";
import type { JSX } from "@opentui/solid";
import { createMemo, createSignal } from "solid-js";
import { GrootWidgetRpc, type WidgetColor, type WidgetItem, type WidgetStatePayload } from "./rpc";

const DEFAULT_SIDEBAR_WIDTH = 37;

function codePointWidth(code: number): number {
  if (code < 0x20 || (code >= 0x7f && code < 0xa0)) return 0;
  // Zero-width joiner and variation selectors
  if (code === 0x200d || (code >= 0xfe00 && code <= 0xfe0f)) return 0;
  // Regional indicator flag symbols: pair of 2 code points renders as 2 cells total
  if (code >= 0x1f1e6 && code <= 0x1f1ff) return 1;
  // CJK, Hangul, fullwidth forms and common emoji blocks
  if (
    (code >= 0x1100 && code <= 0x115f) ||
    (code >= 0x2e80 && code <= 0x303e) ||
    (code >= 0x3040 && code <= 0x33bf) ||
    (code >= 0x3400 && code <= 0x4dbf) ||
    (code >= 0x4e00 && code <= 0xa4cf) ||
    (code >= 0xac00 && code <= 0xd7a3) ||
    (code >= 0xf900 && code <= 0xfaff) ||
    (code >= 0xfe10 && code <= 0xfe6b) ||
    (code >= 0xff01 && code <= 0xff60) ||
    (code >= 0xffe0 && code <= 0xffe6) ||
    (code >= 0x1f300 && code <= 0x1faff)
  ) {
    return 2;
  }
  return 1;
}

export function cellWidth(text: string): number {
  let width = 0;
  for (const ch of text) {
    const code = ch.codePointAt(0);
    if (code !== undefined) width += codePointWidth(code);
  }
  return width;
}

function isStatePayload(raw: unknown): raw is WidgetStatePayload {
  if (!raw || typeof raw !== "object" || Array.isArray(raw)) return false;
  const record = raw as Record<string, unknown>;
  return typeof record.connected === "boolean" && typeof record.revision === "string" && Array.isArray(record.items);
}

function GrootSidebarSection(props: {
  context: Plugin.Context;
  state: () => WidgetStatePayload | null;
  view: { readonly open: boolean };
  toggle: () => void;
}) {
  const [width, setWidth] = createSignal(DEFAULT_SIDEBAR_WIDTH);
  const theme = props.context.theme;

  const dotFg = (color: WidgetColor) => {
    if (color === "red") return theme.text.feedback.error.base;
    if (color === "yellow") return theme.text.feedback.warning.base;
    return theme.text.feedback.success.base;
  };

  const valueFg = (color: WidgetColor) => {
    if (color === "red") return theme.text.feedback.error.base;
    if (color === "yellow") return theme.text.feedback.warning.base;
    return theme.text.muted;
  };

  const renderLamps = (active: WidgetColor) => (
    <box flexDirection="row" gap={1} flexShrink={0}>
      <text fg={active === "red" ? theme.text.feedback.error.base : theme.text.muted}>
        {active === "red" ? "●" : "○"}
      </text>
      <text fg={active === "yellow" ? theme.text.feedback.warning.base : theme.text.muted}>
        {active === "yellow" ? "●" : "○"}
      </text>
      <text fg={active === "green" ? theme.text.feedback.success.base : theme.text.muted}>
        {active === "green" ? "●" : "○"}
      </text>
    </box>
  );

  const renderRow = (item: WidgetItem, availableWidth: number) => {
    const textValue = item.value?.trim() || "";
    if (!textValue) {
      return (
        <box flexDirection="row" justifyContent="space-between" gap={1} minWidth={0}>
          <box flexDirection="row" gap={1} minWidth={0} flexShrink={1}>
            <text fg={dotFg(item.color)} flexShrink={0}>
              •
            </text>
            <text fg={theme.text.base} wrapMode="none" truncate minWidth={0}>
              <b>{item.label}</b>
            </text>
          </box>
          {renderLamps(item.color)}
        </box>
      );
    }

    const singleLineCells = 2 + cellWidth(item.label) + 1 + cellWidth(textValue);
    if (singleLineCells <= availableWidth) {
      return (
        <box flexDirection="row" justifyContent="space-between" gap={1} minWidth={0}>
          <box flexDirection="row" gap={1} flexShrink={0}>
            <text fg={dotFg(item.color)} flexShrink={0}>
              •
            </text>
            <text fg={theme.text.base} wrapMode="none">
              <b>{item.label}</b>
            </text>
          </box>
          <text fg={valueFg(item.color)} wrapMode="none" flexShrink={0}>
            {textValue}
          </text>
        </box>
      );
    }

    return (
      <box flexDirection="column" minWidth={0}>
        <box flexDirection="row" gap={1} minWidth={0}>
          <text fg={dotFg(item.color)} flexShrink={0}>
            •
          </text>
          <text fg={theme.text.base} wrapMode="none" truncate minWidth={0}>
            <b>{item.label}</b>
          </text>
        </box>
        <box paddingLeft={2} minWidth={0}>
          <text fg={valueFg(item.color)} wrapMode="none" truncate minWidth={0}>
            {textValue}
          </text>
        </box>
      </box>
    );
  };

  const content = createMemo(() => {
    const snapshot = props.state();
    if (!snapshot) return null;
    if (snapshot.connected && snapshot.items.length === 0) return null;

    const isOpen = props.view.open;
    const availableWidth = width();
    const reds = snapshot.items.filter(i => i.color === "red").length;
    const yellows = snapshot.items.filter(i => i.color === "yellow").length;
    const greens = snapshot.items.length - reds - yellows;
    const summaryParts: string[] = [];
    if (greens > 0) summaryParts.push(`${greens} ok`);
    if (yellows > 0) summaryParts.push(`${yellows} warn`);
    if (reds > 0) summaryParts.push(`${reds} err`);
    const summaryText = summaryParts.join(", ") || "0";
    const summaryColor =
      reds > 0
        ? theme.text.feedback.error.base
        : yellows > 0
          ? theme.text.feedback.warning.base
          : theme.text.muted;

    return (
      <box flexDirection="column">
        <box
          flexDirection="row"
          justifyContent="space-between"
          gap={1}
          onMouseDown={() => props.toggle()}
        >
          <box flexDirection="row" gap={1} minWidth={0}>
            <text fg={theme.text.base} flexShrink={0}>
              {isOpen ? "▼" : "▶"}
            </text>
            <text fg={theme.text.base} flexShrink={0}>
              <b>Groot</b>
            </text>
            {!isOpen && snapshot.items.length > 0 ? (
              <text fg={summaryColor} wrapMode="none" truncate>
                {`(${summaryText})`}
              </text>
            ) : null}
          </box>
          {!snapshot.connected ? (
            <text fg={theme.text.feedback.warning.base} flexShrink={0}>
              offline
            </text>
          ) : null}
        </box>
        {isOpen && snapshot.items.length > 0 ? (
          <box flexDirection="column">
            {snapshot.items.map(item => renderRow(item, availableWidth))}
          </box>
        ) : null}
      </box>
    );
  });

  return (
    <box
      flexDirection="column"
      onSizeChange={function (this: { width: number }) {
        if (this.width > 0 && this.width !== width()) setWidth(this.width);
      }}
    >
      {content as unknown as JSX.Element}
    </box>
  );
}

export default Plugin.define({
  id: "groot",
  setup(context) {
    const [view, updateView] = context.storage.store("widget", {
      initial: { open: true },
    });
    const [state, setState] = createSignal<WidgetStatePayload | null>(null);
    const rpc = context.client.rpc(GrootWidgetRpc);
    let disposed = false;

    const toggle = () => {
      void updateView(draft => {
        draft.open = !draft.open;
      }).catch(() => {});
    };

    let initRetryTimer: ReturnType<typeof setTimeout> | undefined;

    const syncSnapshot = async (notifyOnError = false, retryAttempt = 0) => {
      try {
        const result = await rpc.snapshot({});
        if (!disposed && isStatePayload(result)) {
          setState(result);
        }
      } catch (error) {
        if (!disposed) {
          setState(prev => (prev ? { ...prev, connected: false } : null));
          if (state() === null && retryAttempt < 3) {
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
          id: "groot.widget.toggle",
          title: "Toggle Groot sidebar status",
          group: "Groot",
          palette: true,
          slash: { name: "groot" },
          run: () => toggle(),
        },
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
      prepend: "sidebar.content",
      render: () => (
        <GrootSidebarSection
          context={context}
          state={state}
          view={view}
          toggle={toggle}
        />
      ),
    });

    void syncSnapshot();
    const unsubscribe = rpc.events.on("updated", event => {
      if (!disposed && isStatePayload(event?.data)) {
        setState(event.data);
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
