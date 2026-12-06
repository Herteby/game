# Lamdera reference

Condensed from https://dashboard.lamdera.app/docs (all pages, read 2026-12-06, compiler 1.5.1)
plus the installed `lamdera/core` 1.0.0 source (`~/.elm/0.19.3/packages/lamdera/core/1.0.0/src`).

## Concepts

- Full-stack Elm. Frontend and backend are both Elm. Values are sent between them directly, with no JSON or HTTP code ("Wire").
- **The BackendModel is the database.** It persists across restarts and deploys and is migrated by Evergreen.
- Required files:
  - `src/Frontend.elm`: `app = Lamdera.frontend {...}`.
  - `src/Backend.elm`: `app = Lamdera.backend {...}`.
  - `src/Types.elm`: must define `FrontendModel`, `BackendModel`, `FrontendMsg`, `ToBackend`, `BackendMsg` and `ToFrontend`.
  - `src/Env.elm`: environment config.
- The entry points are named `app`, not `main`. Neither accepts flags.

## `Lamdera` module (lamdera/core)

```elm
type alias SessionId = String   -- per browser; Secure+HttpOnly cookie, lasts 30 days, shared by all tabs. Never show it to the user.
type alias ClientId  = String   -- per connection; changes on every reconnect, including a page refresh

frontend :
    { init : Url -> Key -> ( model, Cmd frontendMsg )
    , view : model -> Document frontendMsg
    , update : frontendMsg -> model -> ( model, Cmd frontendMsg )
    , updateFromBackend : toFrontend -> model -> ( model, Cmd frontendMsg )
    , subscriptions : model -> Sub frontendMsg
    , onUrlRequest : UrlRequest -> frontendMsg
    , onUrlChange : Url -> frontendMsg
    }

backend :
    { init : ( backendModel, Cmd backendMsg )
    , update : backendMsg -> backendModel -> ( backendModel, Cmd backendMsg )
    , updateFromFrontend : SessionId -> ClientId -> toBackend -> backendModel -> ( backendModel, Cmd backendMsg )
    , subscriptions : backendModel -> Sub backendMsg
    }

sendToBackend  : toBackend -> Cmd frontendMsg
sendToFrontend : ClientId -> toFrontend -> Cmd backendMsg
broadcast      : toFrontend -> Cmd backendMsg           -- to all connected clients
onConnect      : (SessionId -> ClientId -> backendMsg) -> Sub backendMsg
onDisconnect   : (SessionId -> ClientId -> backendMsg) -> Sub backendMsg
log            : String -> a -> a
```

- `sendToFrontend` also accepts a SessionId, because both types are `String`. It then sends to every tab of that browser.
- Other exposed modules:
  - `Lamdera.Json`: a minimal JSON subset.
  - `Lamdera.Debug`: `debugS` and similar, `browserReload`, plus Http/Time helpers.
- There is no request/response primitive. Build it from `sendToBackend` and `sendToFrontend`.

### Session-based login pattern

- Store `Dict SessionId UserId` in the BackendModel. Optionally also keep a set of connected `(SessionId, ClientId)` pairs.
- On login: map the sessionId to the user.
- On `onConnect sessionId clientId`:
  - If the session is known, `sendToFrontend clientId (LoggedIn ...)`, which is an auto-login.
  - Otherwise send something like `NotLoggedIn`.
- On logout: remove the sessionId from the dict, and optionally send `LoggedOut` to the sessionId so every tab updates.
- Track presence per ClientId and remove it on `onDisconnect`.
- A user can have several tabs or clients per session, so don't assume one client per session.

## Wire-compatible types

- ✅ Supported:
  - Core types from Basics, Array, Char, Dict, List, Maybe, Result, Set, String, Bytes and Time.
  - Custom types and records built from those.
- 🚫 Not supported:
  - Functions.
  - Kernel values: `Task`, `Cmd`, `Sub`, `Json.Decode.Value` / `Json.Encode.Value`, and `Never`.
- ⚠️ Opaque types whose definition sits in a hidden module of a package encode fine, but they break Evergreen migrations. The fix is to vendor the package.
- Validation: define `w3_validate_<TypeName> : <TypeName> -> Result String ()` in the same module as a **custom type** (not a type alias). The generated decoder then rejects any value for which it returns `Err`. Use it to protect against tampered clients.
- ToFrontend and ToBackend messages are logged in the JS console during `lamdera live`.

## `lamdera live` (local dev)

- Serves on port 8000 by default. Options:
  - `--port=N`
  - `--open`
  - `--bind=0.0.0.0` (LAN access, e.g. a phone)
  - `--memory` (keep elm-stuff in RAM)
  - `--cores=N`
- Any change in `src/` triggers a reload. Changes under `.git`, `elm-stuff`, `node_modules` and `tests` are ignored. List more paths to ignore in `.lamdera-ignore`, one substring per line; it is read at startup.
- Compile errors appear in the browser. Clicking one opens your editor.
- Devbar:
  - Toggle `Env.mode` (Development/Production).
  - Reset the backend, which re-runs `Backend.init`.
  - Freeze mode: keeps the frontend model across reloads and hot-reloads code. In this mode frontend `init` does **not** run.
  - Network Delay: adds 500ms to every message.
  - Toggle logging.
- Normal mode: the backend persists across refreshes, and the frontend model resets on refresh (same as production).
- Multiple windows share one backend. The "leader" tab (green dot in the devbar) runs it and shows the backend logs. Avoid background tabs, because browsers throttle them.
- The backend runs **in the browser** during `lamdera live`.
  - Backend HTTP requests go through a CORS proxy at `localhost:8001`. Detection fails for chained Tasks (`Time.now |> Task.andThen http...`).
  - To work around that, prefix the URL with `http://localhost:8001/` in Development mode.
- Interactive UI source map: hover an element and press ctrl+alt+x to jump to the view code. Configure the editor with an executable `openEditor.sh` that receives `$1` file, `$2` line, `$3` column.
- `lamdera backend --eval='...' [--import='import Dict'] [--repl] [--port=N]` evaluates against the live or last-saved backend `model` from the CLI. Needs node.
- The REPL in the devbar ("Show Repl") has these functions:
  - Any tab: `fem`, `setFem`, `updateFE`, `sendToBE`, `capture`.
  - Leader tab only: `bem`, `setBem`, `updateBE`, `sendToFE`, `broadcast`.
  - `fem` and `bem` are *live*. Use `capture fem` to take a snapshot.

## Environment (`src/Env.elm`)

- `Env.mode : Env.Mode` with values `Env.Production | Env.Development`. It is injected at compile time and can be used in both frontend and backend.
- Every top-level `String` in Env.elm becomes a config item. Its value in the file is the local or dev default. The production value is set on the dashboard app page.
  - `lamdera check` refuses to deploy if a used item has no production value.
  - Items marked secret (the lock icon) can't be used in frontend code; the compiler enforces this.
  - Changing a value triggers a redeploy.
- Production config values are **not** injected locally, even when `Env.mode = Production`.
- Put other helpers in `Config.elm` rather than Env.elm.

## Static files

- `public/foo.png` is served at `/foo.png`. Only `public/` is served.
- Unmatched paths go to the app.
- `public/favicon.ico` overrides the default icon.

## Deploying

- Create the app on the dashboard, then `git remote add lamdera git@apps.lamdera.com:<app>.git`.
- `lamdera check` handles Evergreen migrations, checks env config, and prepares the next version.
- `lamdera deploy` runs the check again and pushes main or master to the `lamdera` remote. The server re-checks and builds. You can also deploy with `git push lamdera main`.
- On a non-main branch, `lamdera deploy` creates or updates a preview app named `<app>-<branch>.lamdera.app`.
  - It copies the env config, always deploys as v1, and ignores Evergreen.
  - It tries to keep backend state; if the types changed, the backend resets.
- Rollout:
  - The old app freezes, the new one loads, and state is migrated.
  - In-flight messages are upgraded through the msg migrations.
  - If a migration fails, the deploy is aborted and the old version keeps running.
  - The frontend hot-reloads and keeps its state.
- Free "Play" tier: the app sleeps 8h a day (start time is configurable). Hobby tier and up stay awake 24/7.

## Evergreen migrations

- Snapshots of the core types live in `src/Evergreen/V<n>/*.elm`, with namespaced modules such as `Evergreen.V7.Types`.
- Migration files are `src/Evergreen/Migrate/V<n>.elm`, one per version with type changes. Commit both.
- Each migration file has 6 functions: `frontendModel`, `backendModel`, `frontendMsg`, `toBackend`, `backendMsg`, `toFrontend`.
  ```elm
  type ModelMigration model msg = ModelUnchanged | ModelReset | ModelMigrated ( model, Cmd msg )
  type MsgMigration msg cmdMsg   = MsgUnchanged | MsgMigrated ( msg, Cmd cmdMsg ) | MsgOldValueIgnored
  ```
- `lamdera check` auto-generates what it can. Wherever it couldn't, it leaves `Unimplemented {- comment -}`, which must be filled in before a deploy.
- `lamdera check --destructive-migration`: reset everything and drop in-flight messages. This overwrites any existing migration file for the version.
- `lamdera check --destructive-migration-except-backend`: proper BackendModel migration, everything else resets. It only works when no migration file exists yet.
- Package types are **not** tracked. If a package upgrade changes a type stored in the BackendModel:
  1. Vendor the old type into the previous snapshot.
  2. Upgrade the package.
  3. Migrate from the vendored type.

## Testing and tooling

- Tests: `elm-test-rs --compiler $(which lamdera)` (or `elm-test --compiler ...`).
- For IDE and tools, set the Elm path to `lamdera`. It is backward compatible with plain Elm projects.
- Errors like corrupt caches or "does not expose w3_encode_…" are fixed with `lamdera reset`, then `lamdera check`.
- `elm-json` breaks because lamdera/core isn't on package.elm-lang.org. Use `npx elm-json-lamdera`.
- Install packages with `lamdera install`. `elm publish`, `elm diff` and `elm bump` are disabled.
- Compiler extras:
  - Any `0.19.x` elm-version is accepted.
  - `Bytes` can be used in ports (needs lamdera/codecs).
  - Safe virtual DOM.
  - `lamdera make --optimize-legible`, `--no-wire`, `--esm`.

## Labs (may change)

- **HTTP POST RPC**:
  - Add `src/RPC.elm` with `lamdera_handleEndpoints : Json.Value -> HttpRequest -> BackendModel -> ( RPCResult, BackendModel, Cmd BackendMsg )`. Endpoints are served at `/_r/<endpoint>` and accept POST only.
  - Helpers: `LamderaRPC.handleEndpointJson`, `handleEndpoint` (Wire), `handleEndpointString`. Copy `LamderaRPC.elm` into src for local dev.
  - Useful for webhooks such as Stripe. `Set-Cookie` in the response is blocked.
- **head.html** in the project root is injected into `<head>` in production builds only. There is one HTML file for all routes.
- **elm-pkg-js**:
  - Every `elm-pkg-js/*.js` file must export `init(app)`. Locally they are auto-included, but `lamdera live` must be restarted to pick up changes.
  - Production also needs `elm-pkg-js-includes.js` in the project root, which requires each file and calls its init.
  - `init` may run more than once on the same page after a hot deploy.

## Example apps

- Counter: https://static.lamdera.com/alpha/lamdera-counter.zip
- Chat: https://static.lamdera.com/alpha/lamdera-chat.zip
- Realworld (lamdera/realworld) and https://elm-kitchen-sink.lamdera.app
- Related GitHub repos:
  - lamdera/program-test: end-to-end tests of a Lamdera app.
  - lamdera/auth: OAuth/email login.
  - lamdera/websocket
  - lamdera/containers
