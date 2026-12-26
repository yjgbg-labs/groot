import type { Rpc } from "@opencode/plugin/rpc";

export type WidgetColor = "red" | "yellow" | "green";

export interface WidgetItem {
  readonly key: string;
  readonly label: string;
  readonly value?: string | null;
  readonly color: WidgetColor;
  readonly order: number;
  readonly updatedAt: string;
}

export interface WidgetStatePayload {
  readonly connected: boolean;
  readonly revision: string;
  readonly serverTime: string;
  readonly items: readonly WidgetItem[];
}

const itemSchema = {
  type: "object",
  properties: {
    key: { type: "string" },
    label: { type: "string" },
    value: { type: ["string", "null"] },
    color: { type: "string", enum: ["red", "yellow", "green"] },
    order: { type: "integer" },
    updatedAt: { type: "string" },
  },
  required: ["key", "label", "color", "order", "updatedAt"],
  additionalProperties: false,
};

const stateSchema = {
  type: "object" as const,
  properties: {
    connected: { type: "boolean" },
    revision: { type: "string" },
    serverTime: { type: "string" },
    items: { type: "array", items: itemSchema },
  },
  required: ["connected", "revision", "serverTime", "items"],
  additionalProperties: false,
};

export const GrootWidgetRpc = {
  id: "groot",
  methods: {
    snapshot: {
      input: { type: "object", additionalProperties: false },
      output: stateSchema,
    },
  },
  events: {
    updated: {
      schema: stateSchema,
    },
  },
} satisfies Rpc.PortableDefinition;
