# hive-vessel

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-vessel.svg)](https://clojars.org/io.github.hive-agi/hive-vessel)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-vessel)](https://cljdoc.org/d/io.github.hive-agi/hive-vessel/CURRENT)
[![release](https://github.com/hive-agi/hive-vessel/actions/workflows/release.yml/badge.svg)](https://github.com/hive-agi/hive-vessel/actions/workflows/release.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)

<!-- /hive-badges -->

One action vocabulary for every place hive can show something: Emacs, Vim,
VS Code, a custom web harness, a terminal. An addon says *what* should happen
once; each vessel decides *how*.

Leaf library, cljc, depends on Clojure and malli only. MIT.

## The model

```text
addon intent     {:op :carto-flow/frame :frame {...}}
   │  translator shipped by the addon (plain data, no dependency on this lib)
   ▼
primitives       {:op :ui/show-panel :panel/id "carto-flow" :doc {...}}
   │  dialect translator (standard, or one a vessel registers)
   ▼
native ops       {:op :vessel/native :native/dialect :elisp :native/payload "(...)"}
   │  (:vessel/execute! target)
   ▼
the editor
```

Everything is an **op**, a map with a qualified `:op`. A **translator** is data:

```clojure
{:translator/id        :my-addon/frame->panel
 :translator/op        :my-addon/frame
 :translator/when      {:vessel/dialect :elisp :vessel/features #{:my-addon/native-ui}} ; optional
 :translator/priority  0                                                                ; optional
 :translator/accepts   [:map [:frame map?]]                                             ; optional malli
 :translator/translate (fn [op target] [{:op :ui/show-panel ...}])}
```

`hive-vessel.plan/plan` rewrites ops until only natives in the target's dialect
remain. Candidates are tried best-first (priority, then guard specificity, then
registration order); a translator that throws, returns junk, or produces
something unlowerable falls through to the next, so a vessel-specific
translator degrades to the generic one. Cycles and runaway depth are refused.

A **target** is the translation-relevant part of a vessel descriptor:

```clojure
{:vessel/id :emacs :vessel/dialect :elisp :vessel/features #{...} :vessel/execute! f}
```

## Standard primitives

| op                    | fields                                  |
|-----------------------|-----------------------------------------|
| `:ui/notify`          | `:message`, `:level` (info/warn/error)  |
| `:ui/show-panel`      | `:panel/id`, `:doc`                     |
| `:ui/close-panel`     | `:panel/id`                             |
| `:ui/open-file`       | `:file`, `:line`, `:column`             |
| `:ui/send-to-terminal`| `:terminal`, `:text`                    |
| `:ui/prompt`          | `:prompt/id`, `:prompt/text`, `:prompt/reply-op`, `:prompt/initial`, `:prompt/trigger` `{:panel/id :key}` |
| `:ui/cancel-prompt`   | `:prompt/id`                            |
| `:ui/take-replies`    | none                                    |

### Asking the human for a line

`:ui/prompt` asks for one line of text; `:ui/take-replies` drains the answers.
The three input primitives are lowered by every dialect that can ask
(`:elisp`, `:vim-channel`, `:nvim-rpc`, `:json`); a `:text` vessel cannot, and
planning one there answers `{:error {:failure/reason :unsupported}}`, so a host
can test `supports?` and fall back.

The ask never blocks the executor. A prompt opened inside an `emacsclient
--eval` blocks emacsclient until the human answers, so the Elisp lowering asks
from a zero-delay timer, after the eval has returned; Vim and Neovim ask from
`timer_start(0, ...)`. With `:prompt/trigger {:panel/id p :key k}` nothing is
asked until the human presses `k` in panel `p`, as often as they press it: the
key is bound in that panel's buffer. An empty answer (or `C-g`) is a cancel.

Answers come back on the executor's own return path, so no new listener or
process is needed: the vessel queues `[prompt-id answer]`, and the host
dispatches `{:op :ui/take-replies}`, whose executor result is the queue
(printed base64 JSON from an Elisp eval, a list from a Vim channel call or a
Neovim request). A JSON client posts each answer on `POST /vessel/reply` as
`{"op":"ui/reply","prompt/id":id,"answer":text}`. Emacs also runs
`hive-vessel-reply-functions` with `(id answer)` for every answer, for a host
that has a push route.

`hive-vessel.prompt` is the host side. `:prompt/reply-op` never crosses the
wire: the host keeps `prompt-id -> reply-op` in a table, and an answer only
becomes an op when it names a prompt the host asked, so a vessel cannot inject
an arbitrary op.

```clojure
(require '[hive-vessel.prompt :as p])

(def ask {:op :ui/prompt :prompt/id "say" :prompt/text "Say: "
          :prompt/reply-op {:op :olympus/say :agent-id "ling-1"}
          :prompt/trigger {:panel/id "olympus/flow" :key "s"}})

(v/dispatch! reg emacs ask)
(def table (p/ask p/empty-table ask))

;; later, on the host's own clock
(let [{:keys [ops table unknown]} (p/take-replies! reg emacs table)]
  ;; ops: [{:op :olympus/say :agent-id "ling-1" :prompt/id "say" :prompt/answer "..."}]
  ...)
```

A `:doc` is a title plus blocks: `:heading`, `:para` (with `:tone`), `:fields`,
`:list`, `:code`, `:diff` (unified text or classified lines), `:link` (file and
line). `hive-vessel.doc/render-lines` projects a doc to face-tagged lines once;
every character-cell vessel paints those same lines.

## Standard dialects

| dialect        | vessels                     | payload                                  | escape hatch       |
|----------------|-----------------------------|------------------------------------------|--------------------|
| `:elisp`       | Emacs                       | self-contained Elisp source              | `:elisp/call`      |
| `:vim-channel` | Vim 8.2+/9                  | channel command `["call" fn args]`       | `:vim/call`, `:vim/ex` |
| `:nvim-rpc`    | Neovim                      | API call `{:nvim/method m :nvim/params p}` (msgpack-rpc framed by the executor); the same autoload paints | `:nvim/call`, `:nvim/lua`, `:nvim/command` |
| `:json`        | VS Code, web harnesses      | JSON-able message, doc + rendered lines  | `:json/event`      |
| `:text`        | tmux, CLI, logs             | `{:text/lines [...]}`                    | none               |

### Repainting a panel is keyed, not unconditional

A live panel is re-sent on every refresh tick, so `:ui/show-panel` must be cheap
to repeat and must not cost the reader their place. In `:elisp` each panel buffer
carries a buffer-local `hive-vessel--panel-key` derived from the rendered lines
(text, face and link target all count). A repaint whose key is unchanged does
nothing at all. When the key does change, the buffer is rewritten under
`inhibit-redisplay`, and point, `window-start` and `window-point` are captured
and restored for every window showing it, so a scrolled-back observer stays where
they were. A reader parked at `point-max` follows the new end instead, the way a
log should. `special-mode` is entered only when the buffer is not already in it,
and `display-buffer` runs only when no window already shows the buffer, so a
refresh never steals or rearranges windows. Setting the Elisp variable
`hive-vessel-suppress-popup` (to `t`, a buffer-name regexp string, or a
predicate function receiving the buffer) skips `display-buffer` entirely while
still updating buffer contents in the background.

The Vim and Neovim autoload follows the same discipline through the one buffer
variable it already kept: `b:hive_vessel_lines` is the content key, so a render
equal to the last one returns without touching the buffer (`b:changedtick` does
not move). When the lines do differ, the cursor and `winsaveview()` of every
window showing the panel are captured and restored, a window parked at the last
line follows the new end, and the split is only created when no window shows the
buffer yet.

Note for anyone running the plugin from a checkout: a hive plugin installed
under `~/.vim/pack` may ship its own copy of `autoload/hive_vessel.vim`, and an
installed copy answers the call instead of the one being tested. The integration
suite starts Vim with `--clean` for exactly that reason.

Dialect calls quote their arguments as data (maps become alists in Elisp,
JSON values in Vim), so an addon can drive its own editor code without
building source strings.

A new vessel is one translator per primitive for its dialect. Overriding a
standard lowering for one vessel is a translator guarded by `:vessel/id`.

## Executors

- `hive-vessel.executor.emacsclient`: `(target {:socket-name "..."})`
- `hive-vessel.editor-wire.executor`: `(target server-or-hub)` over the
  editor wire below. Vim finds hive through the discovery file, authenticates,
  reconnects when hive restarts, and any number of Vims may attach; natives
  go to the active session and their replies come back through the session's
  own correlation table, interleaved with `HiveOp` calls on the same socket.
  The bundled plugin connects on its own, so nothing is typed in Vim.
- `hive-vessel.executor.vim-channel`: `(start!)`, then in Vim
  `:HiveVesselConnect 127.0.0.1:<port>`, `(await-vim! server ms)`,
  `(target server)`. One attached Vim on a port the user types, no discovery
  and no hello: the manual fallback, served by the same plugin.
  `hive-vim.vessel/vessel-target` is a third target for this dialect, over
  hive-vim's own transport.
- `hive-vessel.executor.tmux`: the `:text` executor for a tmux server through the
  tmux CLI (`(target {:session "hive" :socket-name ...})`): a panel is a window
  named `hive:<panel>` respawned with the rendered lines, close kills it, keys go
  to the named pane, a notify to `display-message`, open-file to `$EDITOR` in a
  new window. The tmux port (`:run!`) is injectable.
- `hive-vessel.executor.sse`: the shared transport for `:json` vessels (a
  DeepSeek Harness page, a VS Code extension host, a web harness).
  `(start! {:port p :token t})`, then `(executor bridge)` as `:vessel/execute!`.
  Clients read `GET /vessel/events` (`event: vessel`, one JSON line per op),
  answer on `POST /vessel/reply`, and poll `GET /vessel/health`. A browser
  must come from an allowed Origin (loopback by default); a non-browser
  client sends no Origin and is gated by the token alone. The latest
  `ui/show-panel` per panel id is replayed to clients that connect late.

A host with its own bridge (hive-emacs's eval port, a VS Code JSON-lines pipe,
a websocket) injects its own `:vessel/execute!`.

`hive-vessel.wire` carries the JSON both ways without a dependency:
`write-json` for every payload that crosses a process boundary, `read-json`
for what comes back.

## Editor wire

`hive-vessel.editor-wire.*` is the session protocol a remote editor speaks to
hive, merged from the former `hive-editor-wire` library with wire v1
unchanged. The editor connects OUT to a loopback TCP server its hive addon
owns, finds it through a private discovery file
(`${XDG_RUNTIME_DIR:-/tmp}/hive-editor-wire/<editor>.json`, mode 0600),
authenticates with a token, and answers `HiveOp` calls whose names are the
hive-spi editor port verbs (`find-file`, `list-buffers`, `terminal-spawn`,
...). One JSON array per line, in Vim's JSON channel format, so a Vim client
needs no framing code and VS Code adopts the same format at no cost.

| namespace                                   | stratum                                                                     |
|---------------------------------------------|-----------------------------------------------------------------------------|
| `editor-wire.ops`                           | op vocabulary, Result envelope, Result -> MCP (cljc)                        |
| `editor-wire.codec`                         | frame classification and builders (cljc)                                    |
| `editor-wire.schema`                        | malli value objects (cljc)                                                  |
| `editor-wire.pending`, `editor-wire.session`| pure session machine: handshake, correlation, expiry, effects as data (cljc)|
| `editor-wire.transport`                     | `ITransport` and `ICaller` ports, recording fake (cljc)                     |
| `editor-wire.hub`                           | every session of one editor kind; `ICaller` over the active one, `native!` |
| `editor-wire.server`                        | loopback TCP boundary plus discovery file                                   |
| `editor-wire.executor`                      | `:vessel/execute!` and `target` sending `:vim-channel` natives via the hub  |
| `editor-wire.port`, `.terminal`, `.vessel`  | `RemoteEditorPort` (hive-spi), `RemoteTerminal` (hive-addon), `IVessel`     |

```clojure
(require '[hive-vessel.editor-wire.server :as server]
         '[hive-vessel.editor-wire.port :as port])

(def srv (server/start! {:editor "vim"}))          ; writes the discovery file
(def editor (port/remote-editor-port (:hub srv)))  ; IEditorPort over the active Vim
(def vim (executor/target srv))                    ; hive-vessel target, same session
(v/dispatch! (v/standard-registry) vim {:op :ui/notify :message "hi"})
(server/stop! srv)                                 ; closes sessions, removes the file
```

The session machine carries two kinds of outbound call under one id space:
`[:call op params]` is a `HiveOp` call answered with a Result, and
`[:native payload]` is a raw Vim channel command answered with whatever Vim
returns (`ex`, `normal` and `redraw` never reply and resolve at once). Both
expire under the same pending table, so a silent editor times out the same
way for either.

The three adapter namespaces (`port`, `terminal`, `vessel`) need
`io.github.hive-agi/hive-spi` and `io.github.hive-agi/hive-addon` on the
consumer's classpath. This library does not declare them (provided scope), so
its runtime dependencies stay Clojure and malli; every other `editor-wire`
namespace loads without them.

### The Vim plugin

One plugin, `resources/hive-vessel/vim`, serves both directions (Vim 9,
`+channel`):

- `plugin/hive_vessel.vim`: `:HiveVesselConnect` (discovery, token, hello;
  automatic at startup, retries while hive is down), `:HiveVesselConnect
  host:port` (manual fallback: a raw channel, for the `vim-channel` executor),
  `:HiveVesselDisconnect`, `:HiveVesselStatus`, `:HiveVesselShowTerminal`,
  and `g:HiveOp`.
- `autoload/hive_vessel.vim`: what the `:vim-channel` and `:nvim-rpc` dialects call to paint
  panels, notify, open files and drive terminals.
- `autoload/hive_vessel/ops.vim`: every op of the wire vocabulary.
- `autoload/hive_vessel/wire.vim`: discovery, handshake, reconnection, events.

Options: `g:hive_vessel_autoconnect`, `g:hive_vessel_retry_ms`,
`g:hive_vessel_discovery_dir`, `g:hive_vessel_headless`, `g:hive_vessel_faces`.

## Addons

An addon exposes translators under the IAddon hook `:vessel/translators` (a
collection or a zero-arg fn). `hive-vessel.core/registry-from-hooks` builds the
standard registry extended with them. Because translators are data, an addon
does not need this library on its classpath to contribute them.

```clojure
(require '[hive-vessel.core :as v])

(def reg (v/standard-registry my-addon/translators))

(v/dispatch! reg emacs-target {:op :my-addon/frame :frame f})
(v/broadcast! reg [emacs-target vim-target web-target] {:op :my-addon/frame :frame f})

;; any consumer that takes a delivery fn; presenter envelopes
;; {:type T :payload P} become {:op T :payload P}
(v/sink reg vim-target v/envelope->op)
```

## Tests

```bash
clojure -M:test          # unit, property and mutation
clojure -M:integration   # real editors: emacs --batch, an Emacs daemon, headless Vim
```

The integration suite evaluates generated panels in Emacs and Vim and checks
that both paint exactly `render-lines`, reads generated Elisp and JSON literals
back, and drives a daemon and a connected Vim through the executors.
