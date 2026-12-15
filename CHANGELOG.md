[Cherry](https://github.com/squint-cljs/cherry): Experimental ClojureScript to ES6 module compiler

## Unreleased

- Bump squint to 0.16.219

## 0.6.39 (2026-11-30)

- Depend on squint by Maven version and bump it to 0.16.215
- Let a local shadow a core macro in call position, e.g. `(let [str inc] (str 1))`
- Fix [squint#1094](https://github.com/squint-cljs/squint/issues/1094): `new` with a call as its class, e.g. `(new (klass) 0)`
- Fix [squint#1092](https://github.com/squint-cljs/squint/issues/1092): a `defclass` that implements a protocol compiling to invalid JavaScript
- Fix `satisfies?` returning `false` for a `reify` of the protocol
- Add `implements?`

## 0.6.38 (2026-08-10)

- Fix [squint#985](https://github.com/squint-cljs/squint/issues/985): munge JS reserved words on the JVM compiler path; bump squint
- Fix emitting function called `delete`

## 0.6.37 (2026-08-08)

- Add `cljs.core/*e` holding the last repl exception; bump squint

## 0.6.36 (2026-08-08)

- Fix nested macro expansion: a macro expanding to a fully qualified call of
  another macro namespace's macro was emitted as a runtime call, like squint
- Share the macro scan and macro lookup with squint. Namespaces flagged
  `{:squint/compile-time true}` load only their compile-time part into the
  macro environment, like squint
- Fix core var references in macro expansions on the JVM compiler path
- Fix let rename collisions in REPL output
- Fix "invalid form" error for expanded call forms on the JVM compiler path
- Bump squint: repeated REPL `require` no longer throws

## 0.6.35 (2026-07-18)

- Fix `deftype` implementing cljs.core protocols such as `Inst`, `IIterable`
  and `IAtom`: their marker properties were Closure-renamed in the precompiled
  core and missing from the emitter's core protocol set. The externs list and
  the set are now generated from cljs.core's protocols (`bb gen-externs`) and
  the build fails on drift
- Fix [#190](https://github.com/squint-cljs/cherry/issues/190): share
  `PROTOCOL_SENTINEL` with coexisting CLJS runtimes in the same JS realm
- Bump squint compiler-common, picking up `:as-alias` support among other
  compiler fixes
- Fix named variadic fn emitting an invalid self-reference for munged names
  like `dispatch!`
- Fix variadic fn emission on the JVM compiler path referencing a
  nonexistent `array` var
- CLI: `--help`/`-h`, argument validation and error messages via
  babashka.cli's `dispatch`, like squint
- CLI: report the file, line and column of a compile error and exit
  non-zero
- CLI: shell tab completion via babashka.cli's
  `org.babashka.cli/completions` command
- CLI: read options from `cherry.edn` instead of `squint.edn`
- CLI: add `nrepl-server` command, sharing squint's nREPL server
  implementation: eval, load-file, lookup/eldoc and completions
- Fix emitted import specifiers on Windows: backslashes are normalized via
  the path resolution now shared with squint
- Add a vite plugin with browser REPL over nREPL and `^:dev/after-load` /
  `^:dev/before-load` hot-reload hooks, sharing squint's implementation:
  `import cherry from 'cherry-cljs/vite.js'`
- Bump the `squint-cljs` npm dependency to 0.14.206. `#html` renders a nil
  child as empty instead of `undefined`
- nREPL server: no request/response logging by default, enable with
  `--debug` or `:debug` in `cherry.edn`
- Dynamic vars compile to squint's box scheme, so `set!` and `binding` work
  across ESM modules. cljs.core dynamic vars are exported as accessor boxes
  proxying the real var, so `(binding [*print-length* ..] ..)` works in user
  code
- Add `reify`, `defmulti`/`defmethod` and the `vswap!` macro. `#'foo` emits
  foo's value, like squint
- `defonce` (and so `defmulti`) survives REPL and vite HMR module reloads:
  the guard checks the ns-qualified var, so a hot-swapped module keeps its
  state and registered methods, like CLJS
- `defprotocol` `:extend-via-metadata` impls resolve under the fully
  qualified method symbol, so replicant's mutation-log renderer works:
  replicant's own test suite passes under cherry
- Export cljs.core types such as `Atom`, `Keyword` and `PersistentVector`,
  so `(instance? cljs.core/Atom x)` and friends work
- `cherry.test/report` is a multimethod dispatching on
  `[*current-reporter* type]` like cljs.test, so reporting can be extended
  with `defmethod`; `test-var` reports `:begin-test-var`/`:end-test-var`;
  reporters print via `*print-fn*`; custom `assert-expr` defmethods register
  via the macro loader; `run-tests` accepts quoted namespace symbols
- `#jsx` with `:jsx-runtime` emits props as a plain JS object with a JS
  children array, so preact and react runtimes work. A literal `:style` map
  on a DOM tag emits a plain JS object too; dynamic values and component
  props stay cljs data
- Fix local ns requires to resolve to their compiled output (`:resolve-ns`
  was never consulted for cherry)
- Macro loading: a regular `:require` of a `.cljc` containing `defmacro`
  loads its macros, bare symbol libspecs work, dep `:paths` from `:deps` are
  visible, macro namespaces reload when their file changes, and macro
  namespaces can require JS libraries
- Record `:arglists` in var metadata so nREPL `info`/`eldoc` report them
- Bump SCI to 0.15.56
- Add `examples/browser-repl` and `examples/replicant`, and a browser REPL
  e2e test (`bb test:e2e`)
- CLI: add `watch` command, like squint
- CLI: share the command implementations with squint
  (`squint.internal.cli-common`)
- Accept plain `await` as a special form, in anticipation of CLJS next.
  The legacy `js-await` and `js/await` spellings continue to work as
  aliases for now and may be deprecated in a future version.
- Multiple `:require-macros` clauses with `:refer` now properly accumulate instead of overwriting each other
- Add `cherry.test` with `clojure.test`-compatible testing API, requirable
  as `cljs.test` or `clojure.test`: `deftest`,
  `is`, `testing`, `are`, `use-fixtures`, `async`, `run-tests`
  (no-args defaults to current ns; also accepts quoted ns symbols). Macros
  are compiler built-ins (shared with squint) — no `:require-macros`
  plumbing needed in user code. Per-namespace fixtures, counter isolation
  per `run-tests` call, `^:async` test support, and `(async done body)`
  form for tests that resolve when `done` is called.

## 0.5.34 (2025-12-18)

- Fix `cherry compile` CLI command not receiving file arguments
- Bump shadow-cljs to `3.3.4`

## 0.5.33 (2025-11-27)

- Fix [#163](https://github.com/squint-cljs/cherry/issues/163): Add assert to macros ([@willcohen](https://github.com/willcohen))
- Fix [#165](https://github.com/squint-cljs/cherry/issues/165): Fix ClojureScript protocol dispatch functions ([@willcohen](https://github.com/willcohen))
- Fix [#167](https://github.com/squint-cljs/cherry/issues/167): Protocol dispatch functions inside IIFEs; bump squint [accordingly](https://github.com/squint-cljs/squint/commit/db0e3c7b831568a3766e9ade0e2a05490446bfe5)
- Fix [#169](https://github.com/squint-cljs/cherry/issues/169): fix `extend-type` on `Object`
- Fix [#171](https://github.com/squint-cljs/cherry/issues/171): Add `satisfies?` macro ([@willcohen](https://github.com/willcohen))

## 0.4.32 (2025-10-21)

- Bump squint compiler common component and standard library
- Bump other deps
- Optimize `=`, `str`, `not=`

## 0.4.31 (2025-10-20)

- Support `:macros` option + `:refer` so you can use unqualified macros using compiler state (see `macro-state-test`)

## 0.4.30 (2025-07-15)

- Bump squint common compiler code, fixes bugs

## 0.4.29 (2025-07-11)

- Fix [#156](https://github.com/squint-cljs/cherry/issues/156): `not=`, used incorrectly inlined version of squint

## 0.4.28 (2025-05-12)

- Fix [#154](https://github.com/squint-cljs/cherry/issues/154): `cherry.embed/eval-form`

## 0.4.27 (2025-05-09)

- [#151](https://github.com/squint-cljs/cherry/issues/151): Bump squint compiler common which fixes several issues, among which pragma support

## 0.4.26 (2025-03-18)

- Add `cljs.pprint/pprint`

## 0.4.25 (2025-03-17)

- Add `add-tap`

## 0.4.24 (2025-03-13)

- Bump squint compiler common which brings in new `#html` id and class shortcuts + additional features and optimizations, such as an optimization for `aset`

## 0.3.23 (2024-10-05)

- Fix referring to vars in other namespaces globally

## 0.3.22 (2024-09-13)

- Allow `defclass` to be referenced through other macros, e.g. as `cherry.core/defclass`

## 0.3.21 (2024-09-12)

- Fix emitting keyword in HTML

## 0.3.20 (2024-09-12)

- [#138](https://github.com/squint-cljs/cherry/issues/138): Support `#html` literals, ported from squint

## 0.2.19 (2024-07-04)

- [#135](https://github.com/squint-cljs/cherry/issues/135): Fix UMD build

## 0.2.18 (2024-06-02)

- Fix [#130](https://github.com/squint-cljs/cherry/issues/130): fix predefined `:aliases` for cherry.embed
- Support `IDeref`, `ISwap`, `IReset` in `deftype`

## 0.1.17 (2024-04-16)

- [#127](https://github.com/squint-cljs/cherry/issues/127): fix duplicate `cherry-cljs` property in `package.json` which caused issues with some bundlers
- Bump squint common compiler code

## 0.1.16 (2023-12-07)

- Support `clojure.set`
- Support `bit-shift-left` and more
- [#119](https://github.com/squint-cljs/cherry/issues/119): Add a `bb` task for serving the playground

## 0.1.15 (2023-12-05)

- Support `coercive-boolean` etc

## 0.1.14

- Playground improvements

## 0.1.13 (2023-12-03)

- Fix varargs, allow `Math` to be used unqualified

## 0.1.12 (2023-11-30)

- Alas, the previous build didn't pick up the added vars

## 0.1.11 (2023-11-30)

- Add Clojure 1.11 functions like `parse-long`, etc (notice how the version numbers align!)

## 0.1.10 (2023-11-30)

- Catch up with newest squint common compiler enhancements
- Support `js-await` (rather than `js/await`)
- [Update playground](https://squint-cljs.github.io/cherry/?src=https://gist.githubusercontent.com/borkdude/ca3af924dc2526f00361f28dcf5d0bfb/raw/09cd9e17bf0d6fa3655d0e7cbf2c878e19cb894f/pinball.cljs)!

## 0.1.9 (2023-10-04)

- Fix reading `:cljs` branches from `.cljc` files

## 0.1.8 (2023-09-18)

- Bump shared compiler code with squint, optimizes truthiness checks and fixes `and` and `or` wrt/ truthiness

## 0.1.7 (2023-08-18)

- Fix overriding core vars

## 0.1.6 (2023-08-18)

- Add `clojure.string` and `clojure.walk`

## 0.1.5 (2023-08-15)

- Support `defclass` and `js-template`, same as squint. See [squint docs](https://github.com/squint-cljs/squint/blob/main/doc/defclass.md).

## 0.0.4 (2023-06-03)

- [#101](https://github.com/squint-cljs/cherry/issues/101): include `lib/cherry.umd.js` fallback for Firefox web worker

## 0.0.3 (2023-05-13)

- Adjust core package in standard import

## 0.0.2 (2023-05-13)

- [#93](https://github.com/squint-cljs/cherry/issues/93): optimize `if` + `zero?`
- [#98](https://github.com/squint-cljs/cherry/issues/98): fix `$default` import

## 0.0.1

- Support `cherry.embed` namespace to embed cherry into a CLJS/shadow app. See [docs](doc/embed.md).
- Many other small fixes

## 0.0.0-alpha.60

- [#78](https://github.com/squint-cljs/cherry/issues/78): fix macro call with more than 20 arguments
- [#79](https://github.com/squint-cljs/cherry/issues/79): fix issue with advanced compilation and `_EQ_` symbol

## 0.0.0-alpha.59

- [#78](https://github.com/squint-cljs/cherry/issues/78): fix macro call with more than 20 arguments
- [#79](https://github.com/squint-cljs/cherry/issues/79): fix (workaround) issue with advanced compilation and `_EQ_` symbol

## 0.0.0-alpha.58

- [#71](https://github.com/squint-cljs/cherry/issues/71): support alias with dashes
- [#77](https://github.com/squint-cljs/cherry/issues/77): support async/await in variadic function
s
- [#67](https://github.com/squint-cljs/cherry/issues/67): support namespaced components in JSX

## 0.0.0-alpha.57

- Fix rendering of number attributes in JSX
