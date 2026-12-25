# middleware-static

Static files for [middleware-protocol](https://github.com/egao1980/middleware-protocol) handlers: a URL prefix served from a [cl-stack-pathlib](https://github.com/egao1980/cl-stack-pathlib) directory ([middleware-protocol#6](https://github.com/egao1980/middleware-protocol/issues/6)).

**Status:** contract. The API (package, conditions, classes, generic functions) and the tests are here; the functions are stubs that signal "not implemented", so the tests fail. Nothing is published yet. The specification is the header of [src/static.lisp](src/static.lisp); the solver's task is [.team-solve/task.md](.team-solve/task.md).

```lisp
;; a mixin in a handler
(stack-middleware:make-handler
 '(stack-middleware-static:static-files-handler stack-middleware-clack:clack-handler)
 :app #'api-app :static-root #p"/srv/www/" :static-prefix "/static")

;; or a plain Clack app
(stack-middleware-static:static-files-app #p"/srv/www/" :prefix "/static")
```

Brief: [cl-stack middleware.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/middleware.md).

## License

MIT, see [LICENSE](LICENSE).
