---
system: middleware-static
test-system: middleware-static/tests
brief: ../lane-cl-stack-static-files-9b2c/docs/capabilities/middleware.md
---

# Static files (`static-files-handler`, `static-files-app`): middleware-static 0.1.0

Queue item: [middleware-protocol#6](https://github.com/egao1980/middleware-protocol/issues/6). Brief section: "Static files (`static-files-handler`, middleware-static)" in the brief above.

## The slice

A URL prefix served from a cl-stack-pathlib directory (local, memory, zip), as a middleware-protocol mixin for Clack requests and as a plain Clack app. Media types from mime-protocol, ETag and Last-Modified, conditional GET, one byte range, HEAD, index files, a policy-protocol policy for what is hidden, and nothing served from outside the root.

**The specification is the header of `src/static.lisp`** (rules 1 to 8, the functions, the conditions). The brief section says the same in short and records who decided what. Where the two differ the file header wins; say so in your report.

## Given (do not change the shape)

- `middleware-static.asd`: both systems, their dependencies and version floors.
- `src/package.lisp`: the package, its nickname and every export.
- `src/static.lisp`:
  - the conditions `static-option-error` (a `type-error`; its report names the option) and `static-request-refused` (a plain `condition`), with their readers and reports;
  - the class `static-decision` and its readers;
  - the class `static-files-handler`: slots, initargs, defaults, readers;
  - the generic functions `static-files-answer`, `static-files-content-type`, `static-files-policy` with their docstrings;
  - the lambda lists and docstrings of `static-files-app`, `static-files-decision`, `explain-static-files`.

## Your work

Every body that calls `%contract-pending` signals `middleware-static 0.1.0 contract: <name> is not implemented`. Replace each, then delete `%contract-pending`:

- `initialize-instance :after` on `static-files-handler`: the option checks, `store-value`, the normal forms;
- `static-files-app`;
- `static-files-answer` on `(static-files-handler clack-request)`;
- `static-files-content-type` (default method);
- `static-files-policy` (default method);
- `static-files-decision`, `explain-static-files`;
- `handle :around` on `(static-files-handler clack-request)`.

Internal functions and files are yours to add under `src/` (add them to the `.asd` components). Done is `middleware-static/tests` green, all 584 tests, and a clean load with no warnings.

## Rules

- **`tests/` is sealed.** Do not edit, add, skip or reorder anything under `tests/`, and do not change the exports, the class's initargs or the conditions. A test you believe is wrong: stop and report it with the reason; do not work around it.
- **Lisp source through `lisp-code` only.** `.lisp` and `.asd` files are read and written with the `lisp-code` MCP server (`source-find-*`, `source-outline`, `source-read`, `edit` with batched ops). No Edit / Write / sed on them, no grep or shell search over Lisp source.
- **One live image.** One named `lisp-image` connection for the whole run: load the checkout, reproduce one case, edit, `repl-compile` the changed forms, rerun the case. `repl-eval` for experiments; no temporary scripts, no new process per change. A fresh process (`cl-repo.cmd test --system middleware-static`) is the final check only.
- **Public API only**, in `src/` as everywhere: no `pkg::name`, no `find-symbol` into another system. A missing export is an issue on the owning repository, not a workaround.
- **Own stack first.** pathlib for files, mime-protocol for types, policy-protocol for the hide / allow decision, encoding-protocol for percent-decoding, datetime-protocol for HTTP dates. No third-party library the stack has an equivalent for (no lack-middleware-static, no lack-app-file), no private type table, no private date or percent codec. A defect or gap in a stack library is reported (title, minimal reproduction, proposed fix), not patched around.
- **The decision is a policy.** What may be served (hidden names, `:static-policy`) goes through `policy-protocol`, the options' layer outside and `:static-policy` inside, with `explain-static-files` giving the policy's own explanation. Path syntax (rule 3) and header parsing are plain Lisp.
- **Security first.** Refuse, never normalise: a path is not repaired into a servable one. Nothing outside the root, under any spelling, on any OS. The filesystem is reached only through pathlib's beneath operations (`stat-beneath` for every stat) and every segment must be the directory entry's own name.
- **Conditions.** Option errors at `make-instance` with `store-value`; a refused request is signalled, never an error; a filesystem error that is not "no such file" propagates.
- **Shell.** Every command through the wrapper, from the workspace root, in PowerShell: `pwsh scripts/run_cmd.ps1 -- <cmd>` (`-C <dir>` for git). It prints a ten-line tail and the log path; read the log with the file reader.
- **Commits.** Implementation in its own commit(s), after the contract commit; never amend the contract commit. No session ids or URLs in messages; attribution is the `Co-Authored-By:` line only. No push unless your brief says so.
- A failed assertion prints the values it names. Keep that in mind before printing megabytes: the large-file tests compare hashes for that reason.

## Fixed in another repository

`media-types-that-need-mime-protocol/0` (`.map` → `application/json; charset=utf-8`) and `/1` (`.otf` → `font/otf`) needed mime-protocol 0.6.1 ([mime-protocol#39](https://github.com/egao1980/mime-protocol/issues/39)), which is published and is the `.asd` floor. They pass with that version and are part of "done". No type table in this system may make them pass.

Known defects of other libraries the specification already works around by design (do not patch them here): cl-stack-pathlib#157, http-server-protocol#107, http-protocol#116.

## Platform notes

- Windows: `a-file-link-out-of-the-root-is-not-followed` is skipped with its reason (pathlib cannot make a file symlink there); the junction test covers links. The alias table (other case, 8.3 names, trailing dot, `::$DATA`) runs where the filesystem opens such names, and elsewhere asserts the 404 and skips the reason check with a message.
- The socket tests run on the default (Hunchentoot) backend of `http-server-protocol:serve`, on a port the system picks. Not run: http-server-backend-async, Woo, HTTP/2.
