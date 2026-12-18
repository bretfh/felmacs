# Felmacs

An Emacs that runs inside World of Warcraft, written in [Fennel](https://fennel-lang.org).

Felmacs is a WoW addon with buffers, major and minor modes, keymaps, a minibuffer, windows and a Fennel REPL. The editor is Fennel source that you can open, change and reload while the game runs, with no `/reload`. On top of it you write your own addons as Fennel *packages*, and reload them the same way.

Version 0.4.0. Built for WoW Forever (Interface 16001); for another client, see [Other clients](#other-clients).

## Install

Unzip `felmacs-0.4.0.zip` into `World of Warcraft/_<client>_/Interface/AddOns`, then restart the game. You get two addons:

- `Felmacs`, the editor;
- `Felmacs-hello`, an example package. You can turn it off in the AddOns list.

## Use

`/fe` opens and closes the editor. `/fe /path/file.fnl` opens a file. `/fnl (+ 1 2)` evaluates Fennel from chat.

Click the window to type into it. Esc hands the keyboard back to the game.

The keys are Emacs's:

| | |
|---|---|
| `C-x C-f` / `C-x C-s` / `C-x b` / `C-x k` | find file, save, switch buffer, close buffer |
| `C-a C-e C-f C-b C-n C-p`, `M-f M-b`, `M-< M->` | moving |
| `C-SPC`, `C-w` `M-w` `C-y` `M-y`, `C-k` | mark, kill, copy, yank, kill line |
| `C-/` | undo (undo after another command redoes) |
| `C-s` `C-r`, `M-%`, `M-s o` | search, query replace, occur |
| `C-x 2` `C-x 3` `C-x o` `C-x 1` | windows |
| `M-x` | any command, by name |
| `C-u` | a count for the next command |
| `C-h ?` | help: `C-h k` a key, `C-h f` a command, `C-h m` the modes, `C-h o` a symbol |

`C-v` pastes from your clipboard, since that's the only way text gets in from outside the game; scroll with PageDown and `M-v`.

In Fennel buffers:

| | |
|---|---|
| `C-x C-e`, `C-M-x`, `M-:` | evaluate the form before point, the top-level form, an expression |
| `C-c C-r` | save and reload this file as a module |
| `C-c C-z` | a REPL buffer |
| `M-TAB` | complete |
| `M-.` / `M-,` | go to a definition and back |

The echo line shows the arglist of the call you're in.

## Your files

Felmacs has its own file system, saved with the game (in SavedVariables):

- `/init.fnl` runs at every login, like an Emacs init file.
- `C-x d` browses the files.
- Modules load with `(require :dir.name)` from `/dir/name.fnl`, and `C-c C-r` reloads one.

The editor's own source is at `/lisp/fe/`.

- Open `/lisp/fe/simple.fnl`, change a command, `C-c C-r`, and the editor runs your version.
- Saving makes your own copy, which also wins at the next login.
- Delete your copy (in dired) to go back to the shipped one.
- A copy that fails to load falls back to the shipped one.

Reloading follows Emacs's rules:

- Functions are replaced.
- Module state survives a reload, because each module keeps its table (`defmodule`).
- `defvar` keeps its value; `defcustom` options are saved across logins (`M-x set-variable`).

## Packages

A package is a directory with a `package.fnl` manifest and Fennel modules named after the package:

```fennel
;; package.fnl
{:name "hello" :version "0.1.0"
 :description "An example package."
 :requires [["fe" "0.4"]]
 :main "hello.init"}
```

```fennel
;; init.fnl
(import-macros {: defmodule : defcommand} :fe.macros)
(local pkg ((. (require :fe.package) :context) :hello))
(defmodule hello :hello.init {:greeted 0})

(pkg:slash "/hello" (fn [msg] (print (.. "Hello, " msg))))
(pkg:on :PLAYER_TARGET_CHANGED (fn [] (print (UnitName :target))))
(defcommand hello-echo [b] "Say hello in the echo line."
  ((. (require :fe.editor) :message) "hello"))
(pkg:bind (. (require :fe.editor) :global) "C-c b" :hello-echo)

hello
```

The context `pkg` records what a package registers:

- `pkg:on` (events)
- `pkg:slash` (slash commands)
- `pkg:timer`
- `pkg:hook`
- `pkg:frame` (frames, reused across reloads)
- `pkg:bind` (editor keys)

Reloading or deactivating a package undoes all of it, along with the commands it defined.

`M-x list-packages` shows your packages:

- `i` activates one, `d` deactivates it, `r` reloads it;
- `RET` describes one: what it registered, and its files;
- `f` opens its files;
- `D` drops your edits to it.

A package's files are at `/pkg/<name>/` and work like `/lisp/fe/`: edit one in the game and reload.

The game has no network, so installing is outside it. A package ships as an ordinary addon, `Felmacs-<name>`, that depends on Felmacs. See `packages/hello` for a whole one.

## Building

You need Fennel, Lua 5.1, make, zip and the DejaVu Sans Mono font. With Guix, `guix shell -m manifest.scm` provides all of them; otherwise set `FENNEL_LUA`, `MONO_FONT`, `FENNEL_LICENSE` and `FONT_LICENSE` on the `make` line.

| | |
|---|---|
| `make` | build `addons/` and `packages/` into `build/` |
| `make test` | run the checks, in a Lua 5.1 made to look like WoW's |
| `make dev` | install the build into your game (`WOW=/path/to/_client_`) |
| `make dist` | zip it for sharing |
| `make pull` | copy what you wrote in the game back into the repo: edits to `/lisp/` into `addons/Felmacs/lisp/`, to `/pkg/<name>/` into that package's directory, and everything else into `fs/` |

## Limits

- WoW reads addon files only at `/reload` or login. Code you change on disk needs a `/reload`; code you change in the game doesn't.
- Search patterns are Lua patterns, not regexps.
- Keys with Shift assume a US keyboard layout.

## Other clients

The build targets Interface 16001 (WoW Forever). For another client, change `INTERFACE` in the Makefile and the `## Interface` line in `addons/Felmacs/Felmacs.toc`.

## License

Felmacs is licensed under the GNU General Public License, version 3 (see `LICENSE`). It bundles:

- Fennel (MIT license);
- DejaVu Sans Mono (the Bitstream Vera / DejaVu font license).

Their licenses are in `Felmacs/licenses/` in the built addon.
