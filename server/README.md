# Framework DSL

`framework.httpDsl` describes HTTP methods, paths, input locations and responses.
`framework.rpcDsl` builds on it to describe commands. Both use Scala 3 context
functions and compile into the same HTTP contracts and OpenAPI document.

Each DSL has its own `httpApp` entry point. `httpDsl.httpApp` accepts
`AppScope ?=> Unit`; `rpcDsl.httpApp` wraps it and accepts
`(AppScope, CommandsScope) ?=> Unit`. Importing `framework.rpcDsl.*` selects the RPC
entry point. The HTTP layer does not depend on RPC scope types.

## Package structure

```text
framework/
├── Client.scala
├── httpDsl.scala
├── rpcDsl.scala
├── model/
│   ├── JsonModel.scala
│   ├── Schema.scala
│   └── ModelMacros.scala
├── http/
│   ├── Scopes.scala
│   ├── Declarations.scala
│   ├── Contract.scala
│   ├── Exchange.scala
│   ├── Compiler.scala
│   ├── ParamCodec.scala
│   └── OpenApi.scala
├── rpc/
│   ├── Scopes.scala
│   ├── Metadata.scala
│   ├── PlainText.scala
│   ├── Shell.scala
│   ├── SSE.scala
│   └── SuccessResponse.scala
└── runtime/
    ├── AccessLog.scala
    ├── Application.scala
    ├── Cors.scala
    ├── DynamicServer.scala
    ├── Endpoint.scala
    └── Logging.scala
```

- `model` owns JSON codecs, schema definitions and derivation, independently of
  HTTP, RPC and the runtime.
- `Client` defines the `cli`, `codemode` and `graaljs` exposure targets shared by
  declarations and the runtime.
- `http` owns configuration scopes, flat frozen declarations, endpoint contracts,
  parameter validation, middleware binding and OpenAPI generation.
  `Exchange.scala` contains the public input/output and handler types, including
  `ErrorBody` and `FieldError`; settings live in `Declarations.scala`.
- `rpc` contains command scopes and HTTP 200 result conventions, using the HTTP
  and model packages. The RPC DSL turns command nesting into complete HTTP paths,
  operation IDs and shared declaration scopes before the HTTP compiler runs.
  `Metadata.scala` owns RPC group descriptions. HTTP and
  runtime carry generic OpenAPI extensions without depending on the RPC model.
- `runtime` executes HTTP contracts and manages TCP listeners. It depends
  on `http` and `model`, rather than the DSL entry points.

The two root DSL objects compose these packages. For explicit type imports use
`framework.model.JsonModel`, `framework.http.ErrorBody`,
`framework.rpc.CommandsScope` and `framework.runtime.Application`.

## HTTP

```scala
import cats.effect.IO
import framework.httpDsl.*

val app = httpApp {
  server { port(18080) }
  routes {
    get("/users/{id}") {
      operationId("users.get")
      description("Get a user ID")
      val id = path[Long]("id") { minimum(1L) }
      val ok = response.json[Long](200) {}
      handle { IO.pure(ok(id.value)) }
    }
  }
}
```

`get`, `post`, `put`, `patch`, `delete`, `head` and `options` declare explicit
methods and complete absolute paths. `get()` defaults to `/`.
`operationId("users.get")` sets the OpenAPI operation ID independently of the
path. When omitted, an ID is derived from the HTTP method and path.

`routes` is a flat collection: inputs, responses, tags and middleware declared
there apply to all of its endpoints, including declarations made after an
endpoint. Multiple `routes` blocks have independent shared declarations.
Inputs use `path`, `query`, `header`, `cookie`, `body.json` and `body.text`; responses use
`response.json`, `response.text` and `response.empty`. HTTP handlers return
`IO[EndpointResult]`.

### Global CORS

Both DSLs accept a single `cors` block inside `server`. It wraps the public HTTP
application, including all routes, OpenAPI, errors, HEAD and streaming responses:

```scala
import scala.concurrent.duration.*

val app = httpApp {
  server {
    cors {
      allowOrigins("*")
      allowMethods("GET", "HEAD", "POST", "PUT", "PATCH", "DELETE", "OPTIONS")
      allowHeaders("*")
      exposeHeaders("ETag", "Allow")
      allowCredentials(false)
      maxAge(1.hour)
    }
  }
  // HTTP routes or RPC commands
}
```

Omitting `cors` disables CORS. An empty `cors {}` enables all origins, the methods
listed above and all request headers, with no exposed response headers, no
credentials and a one-hour preflight cache. Groot's `Main` uses the configuration
shown above, so frontend pages can call Chrome and the other public APIs.

- `allowOrigins` accepts `"*"` or exact origins such as
  `allowOrigins("http://localhost:5173", "https://htpc.example")`. Origins include
  the scheme and optional port, but no path, trailing slash, query, fragment or
  user information. The literal `"null"` is also accepted.
- `allowMethods` accepts HTTP method names, or `"*"` for any method.
- `allowHeaders("*")` reflects the preflight's requested header names, including
  `Authorization`; a named list is matched case-insensitively.
- `exposeHeaders` lists additional response headers readable by JavaScript;
  `"*"` exposes all response headers when credentials are disabled.
- `allowCredentials(true)` requires explicit origins, methods and exposed header
  names (or no exposed headers). Wildcard request headers still work by reflection.
- `maxAge` takes a nonnegative `FiniteDuration` and is sent in whole seconds.
  Use `0.seconds` to avoid caching. Each setter replaces its corresponding list;
  a wildcard cannot be mixed with named values. Configuration freezes with the app.

The http4s CORS policy handles `OPTIONS` with `Origin` and
`Access-Control-Request-Method` before routing or reading a body. Accepted
preflights return an empty 200 with CORS headers without invoking handlers or
endpoint middleware. Disallowed preflights receive no CORS permission headers.
Ordinary OPTIONS requests still use the router. CORS headers also accompany
actual allowed-origin responses, including errors and conditional OpenAPI 304s;
origin-specific policies add `Vary: Origin` for shared caches.

CORS controls browser response sharing, not API authentication or route
registration: actual requests still use the normal router, and in-process GraalJS
calls bypass this HTTP-only policy. HTTPS/mixed-content and browser local-network
permissions are separate from server CORS configuration.

### Access logs

Groot's `ServerConfig` (`server.accessLog` in `application.conf`) enables access
logging by default (`true`) and hot-reloads it across both HTTP (`httpAppWith`)
and in-process GraalJS calls (`endpointsWith`). Standalone DSL applications opt
in explicitly with `server { accessLog() }`. Records are single-line JSON
written directly to **standard output**, collected by systemd/journald when the
server runs as a service:

```sh
journalctl --user -u groot-http.service -f -o cat
```

```scala
import cats.effect.IO
import framework.rpcDsl.*

val app = httpApp {
  server { accessLog() }
  commands("internal") {
    logSkip() // This declaration block and all descendant commands.
    command[String]("read") { handle { IO.pure("ok") } }
  }
  command[String]("health") {
    logSkip() // This command, including failed requests.
    handle { IO.pure("ok") }
  }
  command[String]("login") {
    val username = param[String]("username", "Username")
    val password = param[String]("password", "Password") { logSkip() }
    handle { IO.pure(username.value) }
  }
}
```

- `logSkip()` in the root RPC scope, `commands`, or `command` suppresses access
  records for the affected commands. Ancestors and local declarations combine
  with OR: a child cannot re-enable logging. Declarations made after a child still
  apply. Reopened groups have independent declaration scopes.
- `param[A](...) { logSkip() }` omits only that input. The parameter's
  `InputScope[A]` takes precedence over the surrounding command scope.
  `body[A](...) { logSkip() }` and `body.text(...) { logSkip() }` omit the whole body.
- The HTTP DSL supports the same policy in `routes`, endpoints and input blocks
  (`path`, `query`, `header`, `cookie`, `body.json` and `body.text`).
- Configuration freezes with the application. Repeated `accessLog()` or
  `logSkip()` calls are idempotent.

Both DSLs use the same `logSkip()(using framework.http.LogScope)` implementation;
the RPC DSL re-exports it directly. HTTP declarations, inputs and RPC command
scopes implement this interface, so shared helpers can accept `using LogScope`.
RPC command wrappers delegate to the underlying HTTP scope's configuration and
freeze gate; command groups use their own declaration state.

Example record (shown without its timestamp and request ID):

```json
{"type":"access","event":"request","source":"http","command":"users.get","method":"GET","path":"/users/get","status":200,"durationMs":12,"outcome":"completed","params":{"query.id":"7"},"paramsTruncated":false}
```

Each record includes `time` (UTC) and a generated `requestId`. `source` is `http`
for the public application or `in_process` for endpoint/GraalJS calls. Inputs in
`params` use location-qualified keys (`query.id`, `path.id`, `header.x-token`,
`cookie.session`, `body`) to avoid collisions. Non-body values are the submitted
strings (arrays for repeated inputs), or declared defaults when absent; bodies
are parsed JSON or text. Invalid or unreadable bodies are omitted.

Only declared, unskipped inputs are captured. Matched paths use the route template,
so skipped path values cannot reappear there; raw query strings, undeclared
headers/cookies, response payloads and exception messages are not part of access
records. For an unknown route, the path is recorded without its query string.
Input values over 2 KiB become a marked preview; entire lines are limited to
8 KiB by dropping trailing inputs and setting `paramsTruncated`.

Logging surrounds validation, error handling and CORS, covering 400/413/415,
404/405/500, OpenAPI, HEAD and preflight responses. A preflight uses its requested
method's logging policy. For a 405 with several methods at the same path, it is
skipped only if all those endpoints skip logging. Access logging does not change
the separate application error logs.

Ordinary requests emit `event: "request"` when the response is ready;
`durationMs` measures time to that response, excluding its subsequent transmission.
Cancellation before a response emits `outcome: "canceled"` with `status: null`.
Streaming responses emit `stream_open` when ready and `stream_close` when consumed,
failed or canceled, sharing the request ID. Close duration measures the entire
lifetime, and `outcome` distinguishes `completed`, `error` and `canceled`.
Logging observes the stream's finalizer without reading or buffering its contents.

## RPC

```scala
import cats.effect.IO
import framework.rpcDsl.*

case class User(id: Long, name: String) derives JsonModel
case class CreateUser(name: String) derives JsonModel

val app = httpApp {
  commands("users") {
    description("User management")

    command[User]("get") {
      description("Get a user")
      val id = param[Long]("id", "User ID") { minimum(1L) }
      handle { IO.pure(User(id.value, "Ada")) }
    }

    command[User]("create") {
      description("Create a user")
      val id = param[Long]("id", "User ID") { minimum(1L) }
      val input = body[CreateUser]("User payload") {
        constraint[CreateUser]("Name must not be blank")(_.name.trim.nonEmpty)
      }
      handle { IO.pure(User(id.value, input.value.name)) }
    }
  }
}
```

- `rpcDsl.httpApp` provides both `AppScope` and the root `CommandsScope`.
  Declare commands, shared inputs and middleware directly in its body, alongside
  server and OpenAPI configuration.
- `commands("users")` creates a namespace and path prefix. Nested namespaces
  produce IDs such as `users.admin.list` and paths such as `/users/admin/list`.
- Both `commands` and `command` take one name matching `[A-Za-z][A-Za-z0-9_-]*`.
  The nesting determines the path and operationId; names cannot contain dots
  or slashes. For example, `commands("users") { command[String]("get") { ... } }`
  produces `/users/get` and `users.get`. A root `command[PlainText]("health")`
  produces `/health` and `health`. Commands are leaves and cannot contain groups
  or other commands.
- Commands exposed to Code Mode and GraalJS use lowerCamelCase names. For example,
  `commands("graaljs") { command[SSE[PlainText]]("logsFollow") { ... } }` produces
  `/graaljs/logsFollow`, operationId `graaljs.logsFollow`, CLI `graaljs logsFollow`,
  and SDK method `tools.graaljs.logsFollow({id})`.
- `command[A]` declares the HTTP 200 result type. Its handler returns `IO[A]`.
  `PlainText` produces `text/plain`, `Shell` an `application/x-sh` script,
  `Unit` an empty body, `SSE[A]` an event stream, and `JsonModel` types
  (including ordinary `String`) JSON.
- `param[A]("name", "description") { ... }` declares a query parameter.
  `default`, numeric/string constraints, optional values and repeated query
  values work as in the HTTP DSL. The configuration block is optional.
- `body[A]("description") { ... }` declares a JSON body with the same defaults
  and validation. The configuration block is optional.
- `body.text("description") { ... }` declares a UTF-8 `text/plain` body as
  `Input[String]`, with the same string constraints and defaults.
- A command with a body uses POST; a command without one uses GET. This is based
  on the complete declaration, including inherited bodies declared after child
  commands. An optional/defaulted body still selects POST.
- `CommandScope[A] extends CommandsScope`: reusable parameter and middleware
  declarations accept `CommandsScope`; only `CommandScope[A]` permits `handle`.

### Client exposure

`exposeOn(cli, codemode, graaljs)` is available in `httpApp`, `commands` and
`command` scopes via `framework.rpcDsl.*`. Its arguments are typed `Client` values:

```scala
val app = httpApp {
  commands("reports") {
    exposeOn(cli, codemode, graaljs)
    command[String]("list") { handle { IO.pure("all clients") } }
    command[String]("internal") {
      exposeOn(graaljs)
      handle { IO.pure("GraalJS only") }
    }
  }
  command[String]("terminal") {
    exposeOn(cli)
    handle { IO.pure("CLI only") }
  }
}
```

- The default is all three clients, preserving existing declarations.
- A group's declaration applies to every descendant in that declaration scope,
  including children declared before `exposeOn`. The root scope works the same way.
- Effective exposure is the **intersection** of all ancestor and local sets.
  Children may narrow a parent's set; listing additional clients cannot widen it.
  Disjoint sets fail application construction with the command's operation ID.
- At least one client is required. Repeated arguments are deduplicated; multiple
  `exposeOn` declarations in one scope fail. Frozen declarations cannot be changed.
- Reopened groups retain independent declaration scopes, just like their shared
  parameters and middleware. A restriction in one block does not affect a sibling
  block with the same group name.

Every OpenAPI operation publishes its resolved set, in stable order:

```json
"x-expose-on": ["cli", "codemode", "graaljs"]
```

CLI and Code Mode independently filter their catalogs using this extension,
before interpreting an operation's input/output contract. Filtered operations
cannot be invoked through those clients; groups with no visible descendants do
not appear in CLI help or Code Mode namespaces. Missing metadata means all
clients for compatibility with ordinary OpenAPI services; an empty array exposes
the operation to none. Malformed metadata is rejected, and unknown client names
do not grant exposure to known clients. `x-rpc.commands` remains group
documentation; the effective policy is on each operation.

The GraalJS SDK is built directly from the frozen declarations and contains only
operations exposed to `graaljs`. In-process calls still share HTTP input validation,
middleware and response handling. The public HTTP router contains only operations
exposed to `cli` or `codemode`: GraalJS-only routes return 404 over the network,
regardless of request headers. The complete OpenAPI document remains available
for documentation, including the GraalJS-only operations.

CLI versus Code Mode is a client-surface selection, not authenticated caller
identity: their HTTP routes are shared when either client is enabled.

### Plain text and JSON strings

For request bodies, HTTP uses `body.text` and RPC uses `body.text("description")`:

```scala
command[PlainText]("echo") {
  val input = body.text("Text to echo") { minLength(1) }
  handle { IO.pure(PlainText(input.value)) }
}
```

This accepts raw UTF-8 bytes with `Content-Type: text/plain` (optionally with
`charset=utf-8`) and publishes a string schema under that media type in OpenAPI.
Quotes and whitespace are preserved. An explicitly typed empty text body is the
empty string; an empty body without a content type is missing and uses a declared
default or fails required validation. Invalid UTF-8 returns 400, oversized bodies
return 413, and nonempty bodies with another media type return 415. The server's
`maxBodyBytes` limit applies to JSON and text bodies alike.

`body[String](...)` / `body.json[String]` continue to require a JSON-encoded string.
Dynamic clients use `--body 'text'` or `{ body: "text" }` for text requests and
serialize the string directly on the wire.

`PlainText` is an opaque `String` subtype (`opaque type PlainText <: String = String`).
Construct it explicitly with `PlainText(value)`; it can be used wherever a `String`
is expected, but a `String` does not implicitly become a `PlainText`.

```scala
command[PlainText]("health") { handle { IO.pure(PlainText("ok")) } }
command[String]("label") { handle { IO.pure("ok") } }
```

`health` returns the bytes `ok` as `text/plain`; `label` returns `"ok"` as
`application/json`. The health and scheduler log endpoints use `PlainText`.

### Client-side shell scripts

The CLI automatically supplies any declared string parameter named `cwd` from
its current working directory, without exposing a user-editable CLI argument:

```scala
val cwd = param[String]("cwd", "Caller working directory")
```

This uses ordinary OpenAPI parameters. File discovery and parsing belong to the
server-side command handler.

`Shell` is an explicitly constructed opaque `String` subtype:
`opaque type Shell <: String = String`. It is exported by `framework.rpcDsl.*`.

```scala
command[Shell]("local-info") {
  handle { IO.pure(Shell("printf 'Client directory: '; pwd")) }
}
```

The server returns the script unchanged with `Content-Type: application/x-sh`;
OpenAPI describes it as a string. Running `groot local-info` executes the
complete successful response locally with `/bin/sh -c`, inheriting the CLI's
working directory, environment and standard input/output/error. Output appears
as the script runs, and the CLI exits with the script's exit status.

Execution is selected from the actual response media type, including headers
with charset parameters. The HTTP response must finish successfully before
execution starts. Plain text, JSON, SSE events, HTTP errors and OpenAPI discovery
responses are never interpreted as executable scripts.

### Server-sent events

`SSE[A]` wraps `fs2.Stream[IO, A]`. A `SuccessResponse[SSE[A]]` is available when
`A` has a non-streaming `SuccessResponse`; nested SSE streams are rejected.

```scala
import cats.effect.IO
import fs2.Stream
import framework.rpcDsl.*
import scala.concurrent.duration.*

case class Tick(value: Long) derives JsonModel

val app = httpApp {
  command[SSE[Tick]]("ticks") {
    handle { IO.pure(SSE(Stream.awakeEvery[IO](1.second).zipWithIndex.map { case (_, n) => Tick(n) })) }
  }
  command[SSE[PlainText]]("messages") {
    handle { IO.pure(SSE(Stream.emits(List[PlainText](PlainText("hello"), PlainText("world"))).covary[IO])) }
  }
}
```

When building plaintext collections or streams, retain the element type explicitly
(for example, `List[PlainText](...)` or `.map[PlainText](PlainText(_))`) so Scala
does not widen it to `String`.

Responses use `text/event-stream` with `Cache-Control: no-cache`. Every element
becomes one standard SSE event, terminated by a blank line:

```text
data: {"value":0}

data: {"value":1}

```

JSON values use compact JSON; ordinary `String` values are quoted JSON strings.
`PlainText` is unquoted, and embedded CR/LF line endings are normalized into
multiple `data:` lines within the same event. Empty text or `Unit` produces an
empty data event. OpenAPI 3.1 describes the wire body as a string under
`text/event-stream`, not a JSON array.

The stream is consumed lazily with backpressure, without collecting it into
memory. Put resource acquisition/finalizers inside the stream so cancellation
and client disconnect release them. Handler errors before the response is
returned can be recovered normally. Once body streaming starts, failures
terminate the stream; handle them in the source stream if an error event is needed.

## Dynamic JSON values

`framework.model.JsonModel` supports `io.circe.Json` directly, including inside
derived models and collections. Its OpenAPI schema is `{}` (any JSON value), and
its codec preserves the original JSON shape. This is useful for SQL result cells
whose types depend on the executed query; typed fields around those cells still
retain their normal schemas.

## Documentation text

Use `description("...")` consistently for documentation text, including named
`commands` groups, individual commands, HTTP endpoints, inputs and responses.
It maps to the corresponding `description` field; group descriptions are
published in the `x-rpc` extension described below.
`param` and `body` accept their description directly as an argument.

The RPC DSL exposes neither `summary` nor `tag`. Named `commands` groups publish
their descriptions through the `x-rpc` extension. The HTTP DSL provides `summary`
and `tag` for standard HTTP/OpenAPI metadata. Business declarations and examples
use `description` only.

## RPC group descriptions

`operationId` is the dot-separated command path: `users.admin.get` means
`users admin get`. The top-level `x-rpc` extension supplies descriptions for
the groups in that hierarchy:

```json
{
  "x-rpc": {
      "commands": [
      { "name": "users", "description": "User management" },
      { "name": "users.admin", "description": "Administrative operations" }
    ]
  }
}
```

- `commands` corresponds to DSL `commands(...)` declarations: an array of unique
  dot-separated group names and optional
  descriptions. Reopened DSL groups merge consistent descriptions, including
  descriptions declared after their commands.
- CLI group help and plugin namespace descriptions read `x-rpc.commands`.
  OpenAPI tags are independent HTTP classifications.
- Command discovery and tool names are derived from `operationId`. The extension
  only supplies group documentation; it contains no command-to-operation mapping.
- Without `x-rpc`, commands remain available with no group descriptions.

Code Mode tools use the command path directly: `schedule.config.read` becomes
`tools.schedule.config.read()`, and a root command such as `health` becomes
`tools.health()`. The plugin preserves dotted namespaces and their descriptions,
with no additional prefix or namespace override.

GraalJS and Code Mode flatten all non-body parameters into the input object,
using the declaration to serialize each value to its HTTP location. Parameter
names must be unique across locations. For mixed inputs, `body` is reserved for
the request body: `tools.schedule.new({name: "example", body: {...}})`.
If the operation declares only a request body, pass that value directly:
`tools.schedule.config.write(config)`. This also applies to text and other JSON
body types. Body-only detection uses the declaration, not the fields present in
a call; optional or inherited parameters still require the mixed-input shape.
SDK/catalog construction rejects ambiguous names. CLI arguments and the
HTTP/OpenAPI contract retain their original formats.

### In-process clients

`app.endpoints` is an immutable vector of endpoint declarations. Each endpoint
exposes its operation ID, method, path, inputs, `exposedOn`, and an `HttpApp[IO]`
bound to that endpoint. Handlers, input slots and codecs remain private to the
framework. Requests use ordinary HTTP locations and raw HTTP responses, with the
same validation, middleware and error recovery. A bound entry point checks its
own method/path and cannot dispatch to a different endpoint or the OpenAPI route.

`groot.graaljs.GraalCommandSdk(app)` filters this list by `exposedOn` itself and
invokes the selected endpoint directly, avoiding competing HTTP routes. Flattened
arguments, direct body inputs, SDK name checks, response envelopes and the 1 MiB
SDK limits belong to `groot/graaljs`. The framework has no dependency on that SDK.

## Middleware and errors

Both DSLs retain `middleware(Handler => Handler)`, shared declarations and
`Output.raise`. Inputs are decoded and validated before middleware. Middleware
nests from root to endpoint, with the first declaration outermost. A declared
response can short-circuit a typed command using `response.raise(payload)`.

The RPC DSL also provides
`recover(handler: RequestContext ?=> PartialFunction[Throwable, EndpointResult])(using CommandsScope)`:

```scala
commands("users") {
  val missing = response.json[framework.http.ErrorBody](404) {}
  recover {
    case error: NoSuchElementException =>
      missing(framework.http.ErrorBody("not_found", error.getMessage))
  }
  command[Int]("get") { handle { IO.raiseError(new NoSuchElementException("missing user")) } }
}
```

Recovery inherits the same scope, ordering and request context as middleware,
including access to parameter `.value`. The partial function returns a declared
response value (not an `IO`); unmatched exceptions propagate to outer recovery
and ultimately the framework's HTTP 500 response. Deliberately raised responses
are already successful results when they reach recovery.

### Non-200 responses

Declare additional responses with `response.json[A](status)`,
`response.text(status)` or `response.empty(status)`, then use the returned
output's `raise` method to return that response from a typed command:

```scala
import cats.effect.IO
import framework.http.ErrorBody
import framework.rpcDsl.*

val app = httpApp {
  commands("users") {
    val missing = response.json[ErrorBody](404) {
      description("User not found")
    }

    command[String]("name") {
      val id = param[Int]("id", "User ID")
      handle {
        if id.value == 1 then IO.pure("Ada")
        else missing.raise(ErrorBody("not_found", "User not found"))
      }
    }
  }
}
```

`command[String]` still defines only the HTTP 200 result. `missing.raise(...)`
short-circuits it with HTTP 404 and the declared JSON payload. Its return type
is `IO[Nothing]`, so it fits any command result type. For a text response use
`output.raise("message")`; for an empty response use `output.raise(())`.
The same mechanism supports other statuses, including 201 and 204.

Responses declared in `commands` are inherited by its child commands and can
also be used in middleware. Each declared response appears in OpenAPI with its
status, description and body schema where applicable.

Use `app.serve` to run, `app.resource` to manage the listener, `app.httpApp` for
in-process requests and `app.openApiJson` for the generated contract.

## Migration

Replace legacy application DSL imports with `framework.httpDsl.*` or
`framework.rpcDsl.*`, and import types from the packages above. HTTP routes
retain their explicit method and path APIs. For RPC, remove the outer `routes`
or `commands()` container; `httpApp` supplies the root command context. Rename
`group/operation` to `commands/command`, and use `param` and `body` for inputs.
Replace dotted shorthand such as `command[A]("users.get")` with
`commands("users") { command[A]("get") { ... } }`.
Clients should read `x-rpc.commands` instead of OpenAPI tags for group descriptions.
The TypeScript catalog exposes these through `groupDescriptions`; command paths
continue to come from `operationId.split(".")`.

For HTTP, flatten former `group` path prefixes into each endpoint's full path:
`group("/users") { get("/{id}") { ... } }` becomes
`get("/users/{id}") { operationId("users.get"); ... }`. Put shared declarations
in a `routes` block containing the relevant endpoints. Nested grouping belongs
to RPC `commands`.

Scheduled job names now use `?name=...` instead of a path segment. Consequently,
CLI calls use `groot schedule log --name example`, and Code Mode/client inputs
use `{ name: "example" }`. The health endpoint is now `GET /health`.

Run server checks from the repository root with `mise run server-test` and
deploy with `mise run server-deploy`. See [the project README](../README.md)
for the independent Native CLI and OpenCode plugin workflows.
