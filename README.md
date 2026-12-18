# Felmacs

An Emacs that runs inside World of Warcraft, written in [Fennel](https://fennel-lang.org).

Felmacs has buffers, modes, keymaps, a minibuffer, windows, search, dired and a Fennel REPL. The editor is Fennel source you can change and reload while the game runs. You can write your own addons on it as Fennel packages, which reload the same way.

Built for WoW Forever (Interface 16001).

## Install

Unzip `felmacs-<version>.zip` into `World of Warcraft/_<client>_/Interface/AddOns` and restart the game.

## Use

- `/fe` opens the editor.
- `/fnl (+ 1 2)` evaluates Fennel from chat.
- Click the window to type; Esc gives the keys back to the game.

The keys are Emacs's. Some to start with:

- `C-x C-f` opens a file and `C-x C-s` saves it.
- `M-x` runs a command by name.
- `C-x C-e` evaluates the form before the cursor.
- `C-c C-r` reloads the module in the current file.

`C-h ?` lists the help commands, which describe every command, key and mode.

When code breaks, `*Backtrace*` shows the stack, each frame with its file, line and locals. `(debug)` is a breakpoint, `M-x inspect` (or `C-c C-i`) looks inside any value, and `advice-add` wraps any function or command. Fennel code also gets `unwind-protect`, `binding` and Lisp-style conditions with restarts, all from `fe.macros`.

Your files live in the game's saved data. `/init.fnl` runs at login. The editor's own source is at `/lisp/fe/`: change it, press `C-c C-r`, and it runs your version. Delete your copy to go back to the shipped one.

## Packages

A package is a directory with a `package.fnl` manifest and Fennel modules. It builds into its own addon, `Felmacs-<name>`. See `packages/hello`.

`M-x list-packages` turns packages on and off, reloads them and shows what each one registered.

## Build

Use `guix shell -m manifest.scm`, or have Fennel, Lua 5.1, make, zip and DejaVu Sans Mono installed.

- `make run` runs Felmacs in your terminal, with no game (`ARGS="--keys 'C-x 3' --screen"` prints a screen instead).
- `make test` runs the checks.
- `make dev` installs into your game; set `WOW=` to the client's directory.
- `make dist` builds the zip.
- `make pull` copies what you wrote in the game back into the repo.

## License

GPL-3.0. Felmacs bundles Fennel (MIT) and DejaVu Sans Mono; their licenses ship in the addon's `licenses/` directory.
