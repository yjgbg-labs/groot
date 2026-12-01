#!/usr/bin/env bun
import assert from "node:assert/strict";
import { mkdtemp, rm } from "node:fs/promises";
import { basename, resolve } from "node:path";

// Deliberately unrelated to Groot's business API. The very same binary is also
// tested after changing the live contract without rebuilding.
const binary = resolve(process.argv[2] ?? "cli/dist/groot-cli");
const directory = await mkdtemp("/tmp/opencode/native-cli-");
const string = { type: "string" };
const responses = { "200": { description: "Result", content: { "application/json": { schema: {} } } } };
const parameter = (name: string, location: string, schema: object = string, required = false) => ({ name, in: location, schema, required });
const document = {
  openapi: "3.1.0", info: { title: "Inventory fixture", version: "1" },
  "x-rpc": { commands: [{ name: "inventory", description: "Inventory commands" }, { name: "inventory.parts", description: "Manage parts" }] },
  components: {
    parameters: { Part: parameter("part", "path", string, true) },
    schemas: {
      Tag: string,
      Update: {
        type: "object", required: ["serial", "note"], additionalProperties: false,
        properties: { serial: { type: "integer", format: "int64" }, note: { type: ["string", "null"] } },
      },
    },
    requestBodies: { Update: { required: true, content: { "application/json": { schema: { $ref: "#/components/schemas/Update" } } } } },
  },
  paths: {
    "/v2/parts/{part}": {
      parameters: [{ $ref: "#/components/parameters/Part" }, parameter("limit", "query", { type: "string" })],
      patch: {
        operationId: "inventory.parts.revise", summary: "Revise a part", responses,
        parameters: [
          parameter("tag", "query", { type: "array", items: { $ref: "#/components/schemas/Tag" } }),
          { ...parameter("code", "query", { type: "array", items: { type: "integer" } }), explode: false },
          parameter("limit", "query", { type: "integer", minimum: 1, default: 5 }),
          parameter("enabled", "query", { type: "boolean" }),
          parameter("token", "query"), parameter("token", "header", string, true),
          parameter("session", "cookie"), parameter("help", "query"), parameter("name", "query"), parameter("key;name", "query"),
        ],
        requestBody: { $ref: "#/components/requestBodies/Update" },
      },
      delete: { operationId: "inventory.parts.remove", responses: { "204": { description: "Removed" } } },
    },
    "/message": { get: { operationId: "greeting", summary: "Say hello", responses } },
    "/note": { post: {
      operationId: "inventory.notes.save", responses,
      requestBody: { required: true, content: { "text/plain": { schema: { type: "string", minLength: 1 } } } },
    } },
    "/missing": { get: { operationId: "inventory.missing", responses } },
    "/exact": { get: { operationId: "numbers", responses } },
    "/context/{cwd}": { get: { operationId: "context", responses, parameters: [
      parameter("cwd", "path", string, true), parameter("cwd", "query", { ...string, default: "/server/default" }),
      parameter("cwd", "header", string, true), parameter("cwd", "cookie"),
    ] } },
  },
};
let served: unknown = document;
let discoveryStatus = 200;
let discoveryCount = 0;
const requests: Array<{ method: string; url: string; path: string; query: string[][]; token: string | null; cookie: string | null; contentType: string | null; body: string }> = [];
const handler = async (request: Request) => {
  const url = new URL(request.url);
  // Exercise base URLs with and without a path prefix.
  const path = url.pathname.replace(/^\/gateway/, "");
  if (path === "/openapi.json") {
    discoveryCount++;
    return Response.json(served, { status: discoveryStatus });
  }
  const received = {
    method: request.method, url: request.url, path, query: [...url.searchParams], token: request.headers.get("token"),
    cookie: request.headers.get("cookie"), contentType: request.headers.get("content-type"), body: await request.text(),
  };
  requests.push(received);
  if (path.startsWith("/v2/parts/")) return request.method === "DELETE" ? new Response(null, { status: 204 }) : Response.json(received);
  if (path === "/message") return Response.json("hello from an unrelated API");
  if (path === "/note") return Response.json(received);
  if (path === "/missing") return Response.json({ error: "fixture missing" }, { status: 404 });
  if (path === "/exact") return new Response('{"serial":9223372036854775807}', { headers: { "Content-Type": "application/problem+json" } });
  if (path.startsWith("/context/")) return Response.json({ ...received, cwdHeader: request.headers.get("cwd") });
  if (path === "/new-endpoint") return new Response("discovered after compilation", { headers: { "Content-Type": "text/plain" } });
  return new Response("unknown", { status: 404 });
};
const tcp = Bun.serve({ hostname: "127.0.0.1", port: 0, fetch: handler });
try {
  for (const baseUrl of ["", `http://127.0.0.1:${tcp.port}/gateway`]) {
    served = document;
    discoveryStatus = 200;
    async function run(args: string[], stdin?: string) {
      const previousDiscoveries = discoveryCount;
      const child = Bun.spawn([binary, ...args], {
        cwd: directory,
        env: { ...process.env, GROOT_BASE_URL: baseUrl, GROOT_PORT: String(tcp.port) },
        stdin: stdin === undefined ? "ignore" : new Blob([stdin]), stdout: "pipe", stderr: "pipe",
      });
      const [stdout, stderr, code] = await Promise.all([new Response(child.stdout).text(), new Response(child.stderr).text(), child.exited]);
      assert.equal(discoveryCount, previousDiscoveries + 1, `Must discover the live schema: ${args.join(" ")}`);
      return { stdout, stderr, code };
    }
    async function ok(args: string[], stdin?: string) {
      const result = await run(args, stdin);
      assert.equal(result.code, 0, `${args.join(" ")}\n${result.stderr}`);
      assert.equal(result.stderr, "");
      return result.stdout;
    }
    async function invalid(args: string[], message: RegExp) {
      const before = requests.length;
      const result = await run(args);
      assert.equal(result.code, 1, args.join(" "));
      assert.equal(result.stdout, "");
      assert.match(result.stderr, message);
      assert.equal(requests.length, before, "Invalid input must not invoke the operation");
    }
    const initialRequests = requests.length;
    const rootHelp = await ok(["--help"]);
    assert.match(rootHelp, /^  greeting   Say hello$/m);
    assert.match(rootHelp, /^  inventory  Inventory commands$/m);
    assert.match(rootHelp, /^  numbers$/m);
    assert.equal(await ok([]), rootHelp);
    const inventoryHelp = await ok(["inventory"]);
    assert.match(inventoryHelp, /^  missing$/m);
    assert.match(inventoryHelp, /^  parts    Manage parts$/m);
    assert.match(await ok(["inventory", "parts"]), /Manage parts/);
    const help = await ok(["inventory", "parts", "revise", "--help"]);
    assert.ok(help.startsWith(`Usage: ${basename(binary)} inventory parts revise`));
    assert.match(help, /PATCH \/v2\/parts\/\{part\}/);
    assert.match(help, /--limit <integer>.*default 5/);
    assert.match(help, /--header.token <string>/);
    assert.match(help, /--query.help <string>/);
    assert.doesNotMatch(help, /--input\b/);
    assert.equal(requests.length, initialRequests, "Help must only fetch the contract");

    const command = ["inventory", "parts", "revise"];
    const body = '{"serial":9223372036854775807,"note":null}';
    const required = ["--header.token", "secret", "--body", body];
    const result = JSON.parse(await ok([...command, "a /空+", ...required, "--tag", "first", "--tag", '["空","last"]', "--code", "[1,2]", "--enabled=false", "--limit", "3", "--query.token", "query", "--session", "x /+", "--query.help", "literal", "--name", "-h"]));
    assert.equal(result.method, "PATCH");
    assert.equal(decodeURIComponent(result.path), "/v2/parts/a /空+");
    assert.equal(result.path.split("/").length, 4, "The slash inside the path parameter must remain encoded");
    assert.deepEqual(result.query, [["limit", "3"], ["tag", "first"], ["tag", "空"], ["tag", "last"], ["code", "1,2"], ["enabled", "false"], ["token", "query"], ["help", "literal"], ["name", "-h"]]);
    assert.equal(result.token, "secret");
    assert.equal(result.cookie, "session=x%20%2F%2B");
    assert.equal(result.contentType, "application/json");
    assert.equal(result.body, body, "64-bit JSON must survive without rounding");
    const literal = JSON.parse(await ok([...command, "--path.part=--help", ...required, "--name=--help"]));
    assert.equal(literal.path, "/v2/parts/--help");
    assert.deepEqual(literal.query, [["name", "--help"]], "Optional defaults must not be sent");

    const shell = "printf '空🙂 + & = # %3B';\nprintf second";
    const encoded = JSON.parse(await ok([...command, "encoded", ...required,
      "--name", shell, "--tag", "first;tag", "--tag", "last&tag=+", "--query.key;name", ";%3B"]));
    assert.deepEqual(encoded.query, [["tag", "first;tag"], ["tag", "last&tag=+"], ["name", shell], ["key;name", ";%3B"]]);
    // Bun accepts raw semicolons, but http4s treats them as query separators.
    const rawQuery = new URL(encoded.url).search;
    assert.doesNotMatch(rawQuery, /;/, "Query names and values must keep semicolons percent-encoded on the wire");
    assert.match(rawQuery, /tag=first%3Btag/);
    assert.match(rawQuery, /key%3Bname=%3B%253B/);

    await Bun.write(`${directory}/body.json`, body);
    for (const source of [`@${directory}/body.json`, "-"]) {
      assert.equal(JSON.parse(await ok([...command, "body", "--header.token", "secret", "--body", source], body)).body, body);
    }
    const note = ["inventory", "notes", "save"];
    const text = "  const message = '中文🙂';\r\nconsole.log(\"quoted\\n\", message);\n";
    assert.match(await ok([...note, "--help"]), /--body <text\|@file\|->.*UTF-8 text body; required/);
    await Bun.write(`${directory}/note.txt`, text);
    for (const source of [text, `@${directory}/note.txt`, "-"]) {
      const received = JSON.parse(await ok([...note, "--body", source], text));
      assert.equal(received.method, "POST");
      assert.equal(received.contentType, "text/plain");
      assert.equal(received.body, text);
      assert.deepEqual(received.query, []);
    }
    assert.equal(JSON.parse(await ok([...note, "--body", '"literal quotes"'])).body, '"literal quotes"');
    await invalid(note, /Missing required argument.*--body/);
    await invalid([...note, "--body", ""], /minLength/);
    const noteOperation = document.paths["/note"].post;
    served = { ...document, paths: { "/note": { post: { ...noteOperation,
      requestBody: { required: true, content: {
        "text/plain": { schema: string }, "application/json": { schema: string },
      } },
    } } } };
    const preferred = JSON.parse(await ok([...note, "--body", JSON.stringify(text)]));
    assert.equal(preferred.contentType, "application/json");
    assert.equal(preferred.body, JSON.stringify(text));
    served = { ...document, paths: { "/note": { post: { ...noteOperation,
      requestBody: { required: true, content: { "text/plain": { schema: { type: "object" } } } },
    } } } };
    await invalid([...note, "--body", text], /text\/plain body must have a string schema/);
    served = document;
    const context = JSON.parse(await ok(["context"]));
    assert.equal(decodeURIComponent(context.path), `/context/${directory}`);
    assert.equal(context.path.split("/").length, 3);
    assert.deepEqual(context.query, [["cwd", directory]]);
    assert.equal(context.cwdHeader, directory);
    assert.equal(context.cookie, `cwd=${encodeURIComponent(directory)}`);
    assert.equal(context.body, "");
    assert.doesNotMatch(await ok(["context", "--help"]), /--(?:(?:query|path|header|cookie)\.)?cwd|<cwd>|--body\b/);
    await invalid(["context", "--body", '"override"'], /has no body/);
    for (const flag of ["cwd", "query.cwd", "path.cwd", "header.cwd", "cookie.cwd"]) {
      await invalid(["context", `--${flag}`, "/override"], /cwd is supplied automatically/);
    }
    for (const value of ["{}", "@missing.json", "-"]) {
      await invalid(["context", "--input", value], /Unknown option --input/);
    }
    await invalid([...command, ...required], /Missing required argument.*path.part/);
    await invalid([...command, "part", "--body", body], /Missing required argument.*header.token/);
    await invalid([...command, "part", "--header.token", "secret"], /Missing required argument.*--body/);
    await invalid([...command, "part", ...required, "--token", "ambiguous"], /Unknown option --token/);
    await invalid([...command, "part", ...required, "--enabled", "maybe"], /Expected true or false/);
    await invalid([...command, "part", ...required, "--limit", "0"], /minimum/);
    await invalid([...command, "part", ...required, "--limit", "1.5"], /expected integer/);
    await invalid([...command, "part", ...required, "--name", "one", "--name", "two"], /Duplicate/);
    await invalid([...command, "part", "--header.token", "secret", "--body", '{"serial":1}'], /missing required field/);
    await invalid([...command, "part", ...required, "--query.unknown", "1"], /Unknown option --query.unknown/);
    await invalid(["inventory", "no-such-command"], /Unknown command/);
    assert.equal(await ok(["inventory", "parts", "remove", "part"]), "");
    assert.equal(requests.at(-1)!.method, "DELETE");
    assert.equal(await ok(["greeting"]), "hello from an unrelated API\n");
    assert.match(await ok(["numbers"]), /9223372036854775807/);
    const failure = await run(["inventory", "missing"]);
    assert.equal(failure.code, 1);
    assert.match(failure.stderr, /HTTP 404.*fixture missing/);

    served = { ...document, info: { title: "Fresh HTTP API", version: "2" }, paths: { "/new-endpoint": { put: {
      operationId: "fresh.deep.command", parameters: [parameter("cwd", "query", string, true), parameter("input", "query")], responses,
    } } } };
    const refreshed = await ok(["--help"]);
    assert.match(refreshed, /fresh/);
    assert.doesNotMatch(refreshed, /inventory|greeting/);
    assert.equal(await ok(["fresh", "deep", "command"]), "discovered after compilation\n");
    assert.equal(requests.at(-1)!.method, "PUT");
    assert.deepEqual(requests.at(-1)!.query, [["cwd", directory]]);
    // A schema-declared input is now an ordinary parameter, not a reserved envelope flag.
    assert.match(await ok(["fresh", "deep", "command", "--help"]), /--input <string>.*query/);
    assert.equal(await ok(["fresh", "deep", "command", "--input", "@literal"]), "discovered after compilation\n");
    assert.deepEqual(requests.at(-1)!.query, [["cwd", directory], ["input", "@literal"]]);
    await invalid(["inventory", "parts"], /Unknown command/);

    served = { ...document, paths: {
      "/message": { get: { operationId: "terminal", "x-expose-on": ["cli"], responses } },
      "/new-endpoint": { get: { operationId: "mixed.read", "x-expose-on": ["cli", "graaljs"], responses } },
      "/mixed": { get: { operationId: "mixed", "x-expose-on": ["codemode"], responses } },
      "/private": { post: { operationId: "private.read", "x-expose-on": ["graaljs"], responses,
        requestBody: { content: { "application/octet-stream": { schema: { type: "string" } } } },
      } },
      "/empty": { get: { operationId: "empty", "x-expose-on": [], responses } },
      "/future": { get: { operationId: "future", "x-expose-on": ["future-client"], responses } },
    } };
    const exposedHelp = await ok(["--help"]);
    assert.match(exposedHelp, /terminal/);
    assert.match(exposedHelp, /mixed/);
    assert.doesNotMatch(exposedHelp, /private|empty|future|inventory/);
    assert.equal(await ok(["terminal"]), "hello from an unrelated API\n");
    assert.equal(await ok(["mixed", "read"]), "discovered after compilation\n");
    assert.match(await ok(["mixed"]), /<command>/);
    for (const name of ["private", "empty", "future"]) await invalid([name], /Unknown command/);
    for (const clients of [null, "cli", {}, [1], ["cli", null]]) {
      served = { ...document, paths: { "/message": { get: { operationId: "terminal", "x-expose-on": clients, responses } } } };
      await invalid(["terminal"], /x-expose-on/);
    }

    served = { error: "discovery unavailable" };
    discoveryStatus = 503;
    await invalid(["--help"], /HTTP 503.*discovery unavailable/);
    discoveryStatus = 200;
    await invalid(["--help"], /Missing string: openapi/);
  }
  console.log("Dynamic Native CLI passed: live OpenAPI replacement, client exposure, nested commands, parameters, JSON/text/file/stdin, exact int64, errors, TCP defaults and URL overrides");
} finally {
  await tcp.stop(true);
  await rm(directory, { recursive: true, force: true });
}
