# middleware-static

Static files for [middleware-protocol](https://github.com/egao1980/middleware-protocol) handlers: a URL prefix served from a [cl-stack-pathlib](https://github.com/egao1980/cl-stack-pathlib) directory (local, memory, `zip://`), as a mixin for `make-handler` stacks (`static-files-handler`) and as a plain Clack app (`static-files-app`) for any [http-server-protocol](https://github.com/egao1980/http-server-protocol) backend.

- Media types from [mime-protocol](https://github.com/egao1980/mime-protocol) `guess-type` (no table here); `X-Content-Type-Options: nosniff` always.
- `ETag` (strong SHA-256 of the content by default, `:stat` for a cheap weak one), `Last-Modified`, `If-None-Match`, `If-Modified-Since`, one byte range (206, 416), `If-Range`, HEAD.
- Index files (`index.html` by default), never a directory listing; a directory without its trailing `/` answers 308.
- **Nothing outside the root is served.** The path is the raw request target, split at `/` and decoded once. `.`, `..`, an empty segment, a decoded `/`, `\` or `:`, a trailing dot or space, a bad escape or control character are refused on every OS before any filesystem call; nothing is normalised into a servable name. The filesystem is reached only through pathlib's beneath operations, and each segment must be the directory entry's own name (no other case, no 8.3 short name, no device name).
- Names that start with `.` are hidden unless `:static-hidden`. The decision is a [policy-protocol](https://github.com/egao1980/policy-protocol) policy (action `"serve"`, fact `(hidden)`); `:static-policy` adds an inner layer that can only tighten; `explain-static-files` gives the policy's explanation.
- A refused request signals `static-request-refused` (a plain condition, for logging) and is then treated as a missing file: the mixin passes it to the inner layers, the app form answers 404 (405 with `Allow` for other methods).
- `static-request-refused-reason` says what was wrong, see [Refusal reasons](#refusal-reasons).
- Package `middleware-static`, nickname `stack-middleware-static`. The file header of `src/static.lisp` is the specification. Brief: [cl-stack middleware.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/middleware.md).

```lisp
(asdf:load-system "middleware-static")
(asdf:load-system "http-server-backend-hunchentoot")

;; a plain Clack app
(stack-http-server:serve (stack-middleware-static:static-files-app #p"/srv/www/") :port 8080)

;; a mixin in a stack: files under /static, the app for everything else
(stack-middleware-clack:clack-app
 (stack-middleware:make-handler '(stack-middleware-static:static-files-handler
                                  stack-middleware-clack:clack-handler)
                                :app #'api-app
                                :static-root #p"/srv/www/"
                                :static-prefix "/static"))

;; long-lived fingerprinted assets, everything else revalidated
(stack-middleware-static:static-files-app
 #p"/srv/www/"
 :cache-control (lambda (name)
                  (if (uiop:string-prefix-p "assets/" name)
                      "public, max-age=31536000, immutable"
                      "no-cache")))
```

Options (initargs of `static-files-handler`; `static-files-app` takes them without the `static-` part): `:static-root` (required), `:static-prefix` (`"/"`), `:static-index` (`("index.html")`), `:static-hidden` (NIL), `:static-policy` (NIL), `:static-cache-control` (`"no-cache"`; a string, NIL or a function of the served name), `:static-etag` (`:content`, `:stat` or NIL), `:static-chunk-size` (65536). A bad option is a `static-option-error` (a `type-error`) with the `store-value` restart.

## Refusal reasons

`static-request-refused-reason` of the signalled condition. The HTTP answer is the same for all of them: the one a missing file gets.

| Reason | The request path | Decided by |
|--------|------------------|------------|
| `:malformed` | does not decode, or holds a control character | the text, on every OS |
| `:traversal` | has `.`, `..`, an empty segment, a decoded `/`, `\` or `:`, a trailing dot or space | the text, on every OS |
| `:policy` | names something hidden, or `:static-policy` refuses it | the policy |
| `:alias` | has a segment that is not the directory entry's own name: another case, an 8.3 short name; on Windows also a device name (`CON`, `nul.txt`) or one of `* ? " < > \|` | pathlib's answer |
| `:escape` | leads out of the root through a link; on Windows, any link or junction | pathlib's answer |

A `path-escape` of cl-stack-pathlib is told apart by its `path-escape-reason`: `:alias`, `:device`, `:character`, `:trailing`, `:colon`, `:separator` and `:nul` are about the name and give `:alias`; `:link`, `:parent`, `:absolute`, `:outside` and any other give `:escape`. A name that the filesystem gives no special meaning (`/CON` on Linux or in a zip) is a missing file, and nothing is signalled.

## Good to know

- The `:content` ETag hashes the file for each response that needs a validator. For large files use `:static-etag :stat`.
- On Windows (SBCL) the entry names are checked against the names on disk that pathlib answers with. Elsewhere, and in memory and zip trees, each request lists the directories on its path for that check, so a directory with tens of thousands of entries is slower to serve from.
- A file that shrinks while it is streamed ends in an error, so the server closes the connection; a file that changes between the stat and the read is read again once, then not served.
- A hard link inside the root to a file outside it is served: it cannot be told from a file.
- `static-request-refused` is signalled, not an error: a host that wraps handlers in `(handler-case … (condition …))` unwinds on it.
- Tested on real sockets on the Hunchentoot backend (SBCL, Windows). Not run: http-server-backend-async, Woo, HTTP/2; Linux and macOS.

```sh
cl-repo test --system middleware-static
```

## Changes

- 0.2.2: `ETag` lists and byte ranges are read by http-protocol 0.14.0 ([#7](https://github.com/egao1980/middleware-static/issues/7)), the private parsers are gone. A malformed member of `If-None-Match` is dropped and the rest still counts (before: the list ended there); white space around a range is allowed. Several ranges are still ignored.
- 0.2.1: security fix ([#5](https://github.com/egao1980/middleware-static/issues/5)). A link that stays in the root no longer serves a file that is hidden or refused by `:static-policy`: the policy must permit the target's own name too. 0.1.0 and 0.2.0 asked about the requested name only.
- 0.2.0: needs cl-stack-pathlib 0.27.0 ([#2](https://github.com/egao1980/middleware-static/issues/2)). `path-escape-reason` decides between `:alias` and `:escape`, so an 8.3 short name stays `:alias`. New on Windows: a device name or a character no name may hold signals `static-request-refused` with `:alias` (before: 404 with nothing signalled). No directory is listed there any more. The HTTP answers are unchanged.
- 0.1.0: first release ([middleware-protocol#6](https://github.com/egao1980/middleware-protocol/issues/6)).

## License

MIT, see [LICENSE](LICENSE).
