import { expect, test } from "bun:test";
import { exists, mkdtemp, rm, writeFile } from "node:fs/promises";
import { pathToFileURL } from "node:url";
import { fixture } from "./fixture";

test("the installed plugin package directory loads outside the repository, cleans legacy groot.ts, and executes tools", async () => {
  const directory = await mkdtemp("/tmp/opencode/plugin-bundle-");
  const api = fixture();
  try {
    await writeFile(`${directory}/groot.ts`, "// Managed by groot-http deployment\nexport default {};\n");
    const root = new URL("../../../", import.meta.url).pathname;
    const config = Bun.TOML.parse(await Bun.file(`${root}/mise.toml`).text()) as { tasks: Record<string, { run: string }> };
    const child = Bun.spawn(["sh", "-e", "-c", config.tasks["opencode-deploy"]!.run], {
      cwd: root, stdout: "pipe", stderr: "pipe",
      env: { ...process.env, INSTALL_ONLY: "1", CHECK_ONLY: "0", OPENCODE_PLUGIN_DIR: directory },
    });
    const [code, stdout, stderr] = await Promise.all([child.exited, new Response(child.stdout).text(), new Response(child.stderr).text()]);
    expect(code, stdout + stderr).toBe(0);
    expect(await exists(`${directory}/groot.ts`)).toBe(false);

    const pkg = await Bun.file(`${directory}/groot/package.json`).json();
    expect(pkg.exports).toEqual({
      ".": "./index.js",
      "./tui": "./tui.tsx",
      "./rpc": "./rpc.ts",
    });
    expect(await exists(`${directory}/groot/tui.tsx`)).toBe(true);

    const { GrootWidgetRpc } = await import(pathToFileURL(`${directory}/groot/rpc.ts`).href);
    expect(GrootWidgetRpc.id).toBe("groot");

    const { default: plugin } = await import(pathToFileURL(`${directory}/groot/index.js`).href);
    const tools: any[] = [];
    let disposed = false;
    let rpcDisposed = false;
    let registeredHandlers: any;
    const cleanup = await plugin.setup({
      options: { baseUrl: api.baseUrl },
      tool: {
        transform(callback: (editor: any) => void) {
          callback({ namespace() {}, add(tool: any) { tools.push(tool); } });
          return { dispose() { disposed = true; } };
        },
      },
      rpc: {
        async register(_def: any, handlers: any) {
          registeredHandlers = handlers;
          return {
            events: { async emit() {} },
            async dispose() { rpcDisposed = true; },
          };
        },
      },
    });
    expect(tools).toHaveLength(5);
    expect((await tools.find(tool => tool.name === "health").execute({}, {})).output.body).toBe("ok");
    expect((await tools.find(tool => tool.name === "create").execute({ name: "Ada" }, {})).output.body).toEqual({ name: "Ada" });
    expect(await registeredHandlers.snapshot({})).toEqual({
      connected: false,
      revision: "0",
      serverTime: "",
      items: [],
    });
    await cleanup();
    expect(disposed).toBe(true);
    expect(rpcDisposed).toBe(true);
  } finally {
    await api.server.stop(true);
    await rm(directory, { recursive: true, force: true });
  }
});
