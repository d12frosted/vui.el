# vui.el

A declarative, component-based UI library for Emacs, close to React in spirit. It needs Emacs 29.1 or newer.

## Commands

The project uses [Eldev](https://emacs-eldev.github.io/eldev/).

```bash
eldev prepare                          # install dependencies
eldev lint
eldev compile --warnings-as-errors
eldev test                             # all tests
eldev test -f test/vui-hooks-test.el   # one test file
```

Compile before running the tests. Some specs start a separate Emacs that loads the compiled files, so old
ones on disk make those specs fail for no real reason.

## Layout

- `vui.el`: the core (components, hooks, reconciliation, rendering)
- `vui-layout.el`: layout calculations, with no buffer access
- `vui-components.el`: ready-made components
- `docs/guide`: the user guide, `docs/reference/api.org`: the API reference, `docs/01-design-doc.org`: the design
- `docs/examples`: examples. The tests load them, but they are not compiled as part of the package.
- `test`: the tests, with shared helpers in `vui-test-helpers.el`
- `benchmarks`: benchmarks. Run them compiled.

## Conventions

- Write the test first. Every fix and feature comes with one.
- To react to a changed value in a component, use `vui-use-effect` with that value as a dependency. `:on-update`
  gets only the previous props and state, so comparing a context value there never matches and can loop forever.
- A variable that users set is a `defcustom`.
- User-visible changes go to `CHANGELOG.org` under Unreleased, and to the guide and API reference when they
  change what those describe.
- Commit messages are semantic: `feat:`, `fix:`, `docs:`, `refactor:`, `perf:`, `test:`, `chore:`.
