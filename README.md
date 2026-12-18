# Felmacs

An Emacs that runs inside World of Warcraft, written in [Fennel](https://fennel-lang.org).

Felmacs has buffers, modes, keymaps, a minibuffer, windows, search, dired and a Fennel REPL. The editor is Fennel source you can change and reload while the game runs. You can write your own addons on it as Fennel packages, which reload the same way.

Built for WoW Forever (Interface 16001).

## Install

Unzip `felmacs-<version>.zip` into `World of Warcraft/_<client>_/Interface/AddOns` and restart the game.

## Use

- Click the green **λ** on the lower-left rim of the minimap or type `/fe` to toggle the editor.
- Drag the λ around the rim to move it. Felmacs remembers its position.
- Click **−** beside the bottom-right resize grip to minimize. Reopening brings you back to the same buffer and prompt.
- `/fnl (+ 1 2)` evaluates Fennel from chat.
- Click text to move point and focus that pane. Drag the WoW window to move it. Esc gives the keys back to the game.
- The arrow keys move point. Ctrl with Left or Right moves by word.

The keys are Emacs's. Some to start with:

- `C-x C-f` opens a file or directory. `RET` opens directories in Dired and `TAB` descends into them. `C-x C-s` saves a file.
- `M-x` runs a command by name.
- `C-x C-e` evaluates the form before the cursor.
- `C-c C-r` reloads the module in the current file.

`C-h ?` lists the help commands, which describe every command, key and mode.

When code breaks, `*Backtrace*` shows the stack, each frame with its file, line and locals. `(debug)` is a breakpoint, `M-x inspect` (or `C-c C-i`) looks inside any value, and `advice-add` wraps any function or command. Fennel code also gets `unwind-protect`, `binding` and Lisp-style conditions with restarts, all from `fe.macros`.

Your files live in the game's saved data. `/init.fnl` runs at login. The editor's own source is at `/lisp/fe/`: change it, press `C-c C-r`, and it runs your version. Delete your copy to go back to the shipped one.

Felmacs restores unsaved edits across logins. If an updated addon still shows
old code in an open file, use `M-x stash-and-revert` in that buffer. It keeps
your edits in a separate buffer (find it with `C-x b`) and rereads the file.
In Dired, `s` means the file comes from the addon and `c` means you have a
saved copy that takes precedence over the addon.

## Try it in a terminal

With the [build dependencies](#build) installed, run `make repl` for a
line REPL or `make run` for the fullscreen editor.
Both boot from source on Lua 5.1 with a simulated WoW client. In the editor,
`C-c C-z` opens the REPL and `C-x C-c` exits. In the line REPL, exit with
Ctrl-D. Try these forms one at a time.

```fennel
(in-ns :hello.init)
(dir :wow.unit)
(doc unit.name)
(source greet)
(sim.target {:name "Boar" :level 12 :health 20 :max-health 80})
(unit.health-percent :target)
target
(resources)
```

The target change fires a real Felmacs subscription. The simulated unit has
25 percent health. Try `(sim.target nil)` to clear it. To simulate a health
change, set `sim.units.target.health` while a target exists, then evaluate
`(sim.fire :UNIT_HEALTH :target)`. Use `(sim.advance 2)` to advance the
simulated clock for timers and tickers. The stub tracks widget state. It
doesn't draw the WoW overlay or enforce the game's protected UI rules.

Edit an existing source file on disk and evaluate `(reload :hello.init)`
to reread it. Restart to discover new files. Edits saved inside Felmacs
take precedence over disk files and stay in its virtual filesystem.

The fullscreen editor saves to `~/.local/share/felmacs/FelmacsDB.lua`.
Use `make run ARGS=--fresh` for a disposable session. Batch runs and the
line REPL start fresh by default. Pass `--sv FILE` to use a specific save.
Batch `--keys` and `--eval` steps run in order. A failed evaluation exits
with a nonzero status. For example, try

```sh
make run ARGS="--eval '(in-ns :hello.init)' --eval '(sim.target {:name :Boar})' --keys 'C-c b' --size 8x70 --screen"
```

## Live namespaces

Start a file with `ns`. The name must match the module path when loaded
with `require`. For example, put this in `/lab/targets.fnl` or evaluate
it in scratch with `C-c C-c`.

```fennel
(ns lab.targets
  (:require [wow.unit :as unit]
            [wow.chat :as chat]))

(defvar changes 0 "Target changes since this namespace was loaded.")

(defn report []
  "Describe the current target."
  (chat.print changes (or (unit.name :target) "No target")))

(defevent changed :PLAYER_TARGET_CHANGED []
  (set changes (+ changes 1))
  (report))

(defcommand show-target [b] "Report the target." (report))
(deftest counter-valid (assert (>= changes 0)))
```

Change `report` and press `C-M-x` inside its definition. The existing event
handler picks up the replacement. `C-x C-e` evaluates the previous form,
`C-c C-z` switches to the REPL, `M-TAB` completes names, `C-h o` describes
a symbol, and `M-.` jumps to its source. In a terminal, use Esc followed by
Ctrl-X for `C-M-x`. Put `(in-ns :lab.targets)` first in a REPL submission
to enter the namespace explicitly.

- `def` and `defn` export values and functions. `defn-` is private.
  `defvar` and `defonce` keep their values on reevaluation. `defcustom`
  uses saved settings keyed by the full name. Ordinary `local` bindings
  are lexical. Fennel macros persist in their namespace.
- `defcommand`, `defkey`, `defslash`, `defevent`, `defhook` and repeating
  `deftimer` register named resources. Examples include
  `(defkey show-key "C-c t" :show-target)` and
  `(deftimer heartbeat 5 (report))`. Command names and keys are global.
- `(resources)`, `(disable! :lab.targets)`, `(enable! :lab.targets)` and
  `(unload-ns! :lab.targets)` manage those registrations. Evaluating a
  single definition replaces it. Reloading a whole namespace removes
  definitions omitted from the file. Failed evaluations restore previous
  bindings and managed registrations. Changes inside mutable tables and
  side effects such as printed messages can survive a failed evaluation.
- `defsignal` recomputes a value on named events. `defview` takes a vector
  of signal names and renders a panel of text, bars and columns. Widgets
  are reused by key or position. See [hello](packages/hello/init.fnl).
- Try `M-x list-namespaces`, `describe-namespace`, `macroexpand`, `run-tests`,
  `describe-unit`, and `trace-events`. In the event buffer, `f` filters by
  name, `p` pauses recording, `RET` inspects arguments, `h` lists handlers
  and `q` stops recording. The trace retains up to 100 entries.

Plain Fennel modules can still use `fe.macros` and return a module table.
The packager checks namespaced files at build time. Felmacs compiles their
source in the live namespace when loading them.

## Editing and exploring

In a Fennel buffer or the REPL, type `(editor.m`. The dim suffix previews
the selection. The row below point lists alternatives, and the echo area
shows the signature and first line of documentation when available.
Fennel forms and short prefixes come first, so `se` suggests `set` ahead
of `secretKey`. Click into another pane or press `C-g` to dismiss the preview.

| Key | Action |
| --- | --- |
| `TAB` | Accept the preview, complete a short prefix, or indent |
| `C-n` / `C-p` or ↓ / ↑ | Cycle through candidates in the prompt or inline |
| `M-n` / `M-p` | Cycle inline candidates or browse prompt history |
| `C-g` | Dismiss without changing the buffer |
| `M-TAB` | Use the full completion picker |
| `C-x C-e` / `C-M-x` | Evaluate an expression or definition and preview the result inline |
| `C-c C-z` | Switch to the REPL |
| `M-r` | Search REPL input history |
| `RET` on a previous REPL result | Inspect the value |

`M-x suggestions-mode` toggles automatic previews. Completion uses live
namespaces and module fields. It also scans the first 16 KiB of source for
definitions, argument lists and imports. This is a hint for unfinished code.
It doesn't evaluate imports or infer local types. In the REPL, `*1`, `*2`
and `*3` hold the first return values of recent successful submissions.
The editor retains up to 100 inspectable results per REPL session.

Try `M-x unit-dashboard`. Table buffers share `s` to sort, `/` to filter,
`RET` to inspect or visit, `g` to refresh and `q` to stop refreshing and
leave. Choose the same sort column again for descending order.

| M-x command | What it shows |
| --- | --- |
| `watch-expression`, `list-watches` | Values of user expressions. Use k to remove a watch |
| `list-processes` | Waiting, paused, completed or failed jobs. SPC pauses, r resumes, k stops |
| `list-hooks`, `list-timers` | Editor hooks, WoW event listeners and managed repeating timers |
| `frame-tree`, `inspect-frame` | The UIParent hierarchy or the frame under the mouse |
| `describe-api` | Game globals and loaded wow.* module members |
| `trace-function` | Arguments and results in *Messages*. Repeat the command to stop |
| `profile-package` | Managed callback counts, total and peak milliseconds. q stops timing |
| `who-calls` | Textual call sites in saved sources. RET visits the matching line |
| `namespace-dependencies` | The imports and aliases of live namespaces |
| `notes` | A shared checklist in /plans.notes. C-c C-c toggles, C-c C-l lists pending tasks, C-x C-s saves |

Watches run code repeatedly. Use read-only expressions such as
`(watch (unit.health :target))` in the hello namespace. Open
`M-x list-watches` to start sampling. In the TTY, use `(sim.advance 0.5)`
to drive periodic refresh. Profiling covers namespace callbacks, including
signals and views. It does not measure allocations or arbitrary game code.

## Cooperative processes

Evaluate this in a new buffer or at the line REPL.

```fennel
(ns lab.monitor (:require [wow.unit :as unit]))
(defvar last-seen nil)
(defprocess monitor []
  (while true
    (await-event :PLAYER_TARGET_CHANGED)
    (set last-seen (unit.name :target))
    (sleep 2)))
```

In the terminal, try `(sim.target {:name "Boar"})`, then read `last-seen`.
Advance the clock with `(sim.advance 2)` to wait for the next change.
`await-event` returns the event arguments. Pausing holds the first wakeup
until resumed. Redefining the process cancels its old wait. Disabling the
namespace stops its processes. They restart from the beginning on enable.

Processes require Lua coroutines. They run on the UI thread. Every loop
must reach a yield or finish promptly. An infinite loop without a yield can
freeze the client.

## Classes and custom tables

```fennel
(ns lab.roster)
(defclass member [] [name])
(defclass healer [member] [role])
(defgeneric label [person])
(defmethod label [p member] p.name)
(defmethod label [p healer]
  (.. (call-next-method) " (" p.role ")"))

(def roster [(make member {:name "Pip"})
             (make healer {:name "Bramble" :role "Restoration"})])

(deftable roster-list
  {:source (fn [] roster)
   :columns [["Name" :name] ["Description" label]]})
```

Run `M-x roster-list`. Edit either method and refresh the table with `g`.
Classes support one parent, inherited slots, `class-of` and `is-a?`.
Method arguments are alternating names and classes. Dispatch compares
specificity from left to right across all arguments. `call-next-method`
invokes the next applicable method with the original arguments.

A table source returns an array of rows. A column takes a field name or a
function of the row. Add `:refresh [:PLAYER_TARGET_CHANGED]` for event
updates or `:interval 1` for periodic refresh.

## Packages

A package is a directory with a `package.fnl` manifest and Fennel modules. It builds into its own addon, `Felmacs-<name>`. See `packages/hello`.

`M-x list-packages` turns packages on and off, reloads them and shows what each one registered.

## Build

On Linux, install GNU Make, **Lua 5.1**, and the standalone
`fennel.lua` library (tested with Fennel 1.6.1). Both terminal modes
work with just these and standard shell utilities. The build uses the same
Fennel library it ships in the addon. A separate Fennel CLI is optional.

Install DejaVu Sans Mono to build the addon. Tests also use `diff`,
and release archives use `zip`. On Guix, `guix shell -m manifest.scm`
supplies the dependencies. Then run

```sh
make check-deps
make test
make dist
```

Make probes `lua5.1`, `lua51`, `lua-5.1`, and `lua` for Lua 5.1. It looks
for Fennel in `LUA_PATH`, Guix profiles, user installations (including
`~/.luarocks` and `~/.local`), `/usr/local` and `/usr`. It checks common
font directories such as `/usr/share/fonts/truetype/dejavu` and
`/usr/share/fonts/TTF`. If your distro only installs the Fennel executable,
obtain the standalone library from [Fennel](https://fennel-lang.org/) and
point Make at it. All paths can be overridden, for example

```sh
make test LUA=/usr/bin/lua5.1 FENNEL_LUA="$HOME/lib/fennel.lua" \
  MONO_FONT=/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf
```

Make runs [tools/bundle-fennel.lua](tools/bundle-fennel.lua) to turn the
standalone `fennel.lua` into `fennel-wow.lua`. WoW lacks Lua's module loader,
so the script gives Fennel a private `package` table and `require` for its
bundled modules. The addon receives the compiler as `ns.fennel`.

The checkout includes the Fennel and DejaVu notices in `licenses/`.
Use `FENNEL_LICENSE` and `FONT_LICENSE` to override them.

- `make` builds the addons under `build/`. A full build replaces that directory.
- `make dist` creates `build/felmacs-<version>.zip`.
- `make dev WOW="/path/to/World of Warcraft/_forever_"` installs the addons.
  You can set `WOW_ADDONS` directly instead. The original Guix sandbox
  location is used automatically when present.
- `make pull WOW="..."` copies edits from the game into the checkout.
  `make push WOW="..."` writes the local `fs/` back. Both accept an
  explicit `SV_FILE` for the SavedVariables file. Push uses `pgrep` to
  check for a running client.

## License

GPL-3.0. Felmacs bundles Fennel (MIT) and DejaVu Sans Mono; their licenses ship in the addon's `licenses/` directory.
