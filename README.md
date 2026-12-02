# Blindly4

Stateless native accessibility CLI for AI agents on macOS (Apple silicon and
Intel), Windows 10/11 and Linux X11. Written in Haskell with no dependencies
beyond the packages shipped with GHC.

## Build

Requires GHC 9.10+ and cabal (via [ghcup](https://www.haskell.org/ghcup/)).

```sh
cabal build exe:blindly4
cabal list-bin exe:blindly4
```

To install, replace `DIR` with a directory on your `PATH`.

```sh
cabal install exe:blindly4 --install-method=copy --installdir=DIR
```

- macOS: grant the hosting app/terminal Accessibility access:
  `blindly4 request-permission`.
- Linux: X11 session only (Wayland is refused). Install `libatspi2.0-dev`,
  `libglib2.0-dev`, `libx11-dev`, `libxtst-dev`, `pkg-config`.
  `blindly4 request-permission` enables the accessibility bus.
- Windows: no setup. Targets running with higher privileges are refused.
  On Windows 11 ARM64, use the x64 build through emulation.
  Windows 10 on ARM is unsupported.

## Use

`blindly4 schema` lists commands, options and risks. A command without valid
options prints its usage line. Find the app PID with `apps`, read the UI with
`tree` or `find`, then act on an element by its path.

```sh
blindly4 apps
blindly4 find --pid PID --role textfield
blindly4 input --pid PID --path DRAFT --text TEXT
blindly4 input --pid PID --path DRAFT --text-file FILE
blindly4 press --pid PID --path SEND --expect-description Send --require-value-path DRAFT --require-value TEXT
```

`input` and `type` take exactly one of `--text` or `--text-file`;
`--require-value-file` replaces `--require-value`. Files are read as UTF-8, so
text survives launchers that re-encode arguments.

Observation prints a compact outline, one element per line:
`<path> <role> "<title>" desc= value= id= [flags] {actions} @x,y,w,h`.
Actions print one JSON line. Errors print `{"code","error","next"}`.

## Safe operation

- Serialize desktop workflows. Focus, keyboard and clipboard are shared.
- Rediscover targets before mutations. Paths are indexes and go stale.
- `press` and `key` can commit external actions. With `--require-value` they act
  only if the draft is exact, the field is focused and the window is in front.
- Stop on code `77`; inspect before retrying. A timeout is not a rollback.
- Password values are never read. Clipboard is restored only if untouched.
- `input` verifies the field value, not message delivery.
- `type` sends keystrokes without verifying the result; use `input` when the exact text matters.

Exit codes: `0` success, `64` usage, `77` refused or uncertain, `1` unexpected failure.

[Tests](spec/README.md) · [License](license/LICENSE.md)
