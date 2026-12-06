# Groot Code Mode

Groot capabilities are discovered dynamically from live `/openapi.json` (summarized at session start) and exposed via the `groot_codemode` MCP server using **two tools**:

1. **`search`**: Discover Groot GraalJS SDK TypeScript signatures from live `/openapi.json`.
   - Arguments: `{"namespace"?: string, "keyword"?: string}`
   - Pass `namespace` and/or `keyword` to inspect matching signatures, or `{}` to view the compact full index.
2. **`execute`**: Run an isolated GraalJS async script on Groot Server with `tools.*` bound.
   - Arguments: `{"code": string, "timeout"?: string}` (default timeout `"30s"`, e.g. `"10s"`, `"2m"`)

## Usage Guidelines

- **Search before calling unfamiliar commands**: Always inspect exact TypeScript signatures with `search` before guessing parameter names or `{body}` wrapping.
- **Batch related operations in one `execute` script**: Use top-level `await`, loops, and filtering inside a single GraalJS script to minimize round trips and keep context concise. When running multiple concurrent `tools.*` calls, prefer `Promise.allSettled` over `Promise.all` so individual call failures do not abort and discard the remaining results.
- **Keep `execute` output compact (< 8 KB)**: AGY automatically spills MCP tool outputs exceeding ~10 KB to a file, forcing an extra `read_file` round trip. Always filter, aggregate, project only needed fields, and summarize data inside the GraalJS script before returning instead of dumping raw logs or full objects.
- **Output (`return` mode)**: Only the top-level `return value` (JSON-serializable) is returned to you. Built-in `console` is disabled (`js.console=false`); use `await tools.log.info(...)` / `warn` / `error` / `debug` when structured server stdout logging is needed.
- **SDK Contract**:
  - Every `tools.<ns>.<cmd>(...)` returns `Promise<{ status, headers, body }>` and rejects with `ApiError` on non-2xx responses.
  - Body-only commands take the payload directly; commands with path/query/header parameters plus a body pass `{ ...params, body }`.
- **Implicit Context (`sessionId`, `cwd`, `taskId`)**: The active conversation's `sessionId`, `cwd`, and the running task's `taskId` are automatically bound on the runtime and hidden from `tools.*` signatures — never pass them manually.
- **Sandbox Limits**: Isolated GraalJS context (4 MiB JS heap, no Node/Bun modules). Use the discovered `tools.*` commands for external I/O.
