# Look in an active Guix shell first, then user and system installations.
PREFIXES := $(GUIX_ENVIRONMENT) $(HOME)/.luarocks $(HOME)/.local /usr/local /usr
ifndef LUA
LUA := $(shell for cmd in lua5.1 lua51 lua-5.1 lua; do \
  if "$$cmd" -e 'assert(_VERSION == "Lua 5.1")' >/dev/null 2>&1; then echo "$$cmd"; break; fi; done)
endif
ifndef FENNEL_LUA
LUA_MODULES := $(subst ?,fennel,$(filter %?.lua,$(subst ;, ,$(LUA_PATH))))
FENNEL_LUA := $(firstword $(wildcard $(LUA_MODULES)) $(foreach p,$(PREFIXES),\
  $(wildcard $(p)/share/lua/*/fennel.lua $(p)/share/lua/fennel.lua)))
endif
ifndef MONO_FONT
FONT_DIRS := $(addsuffix /share/fonts,$(PREFIXES)) $(HOME)/.fonts
MONO_FONT := $(firstword $(foreach d,$(FONT_DIRS),\
  $(wildcard $(d)/DejaVuSansMono.ttf $(d)/*/DejaVuSansMono.ttf $(d)/*/*/DejaVuSansMono.ttf)))
endif
FENNEL_LICENSE ?= licenses/fennel.txt
FONT_LICENSE ?= licenses/dejavu.txt
DRIVER = "$(LUA)" tools/run.lua "$(FENNEL_LUA)"

VERSION = $(shell sed -n 's/.*core-version "\(.*\)".*/\1/p' addons/Felmacs/lisp/fe/package.fnl)
GUIX_WOW := $(HOME)/.local/share/guix-sandbox-home/Games/battlenet/pfx/drive_c/Program Files (x86)/World of Warcraft/_forever_
WOW ?= $(shell if test -d "$(GUIX_WOW)"; then printf '%s' "$(GUIX_WOW)"; fi)
WOW_ADDONS ?= $(if $(WOW),$(WOW)/Interface/AddOns)
GLOBALS = CreateFrame,C_Timer,hooksecurefunc,ReloadUI,SlashCmdList,DEFAULT_CHAT_FRAME,UIParent,ChatFontNormal,IsControlKeyDown,IsAltKeyDown,IsShiftKeyDown,InCombatLockdown,time,date,loadstring,setfenv,getfenv
ADDONS = $(notdir $(wildcard addons/*))
PACKAGES = $(wildcard packages/*)
INTERFACE = 16001
SV = Felmacs
SV_FILE ?= $(if $(WOW),$(shell ls -t "$(WOW)"/WTF/Account/*/SavedVariables/$(SV).lua 2>/dev/null | head -1))
RUNNING = pgrep -f "[W]ow.exe" >/dev/null

.PHONY: all test dev dist run repl pull push clean check-runtime check-deps check-game check-save

all: check-deps
	rm -rf build
	set -e; for a in $(ADDONS); do \
	  mkdir -p build/$$a; cp addons/$$a/*.toc build/$$a/; \
	  for f in addons/$$a/*.fnl; do \
	    $(DRIVER) --compile "$$f" "$(GLOBALS)" > build/$$a/$$(basename $$f .fnl).lua; \
	  done; \
	  if [ -d addons/$$a/lisp ]; then \
	    $(DRIVER) --bundle core addons/$$a/lisp build/$$a/lisp.lua "$(GLOBALS)"; \
	  fi; \
	  if grep -qx 'fennel-wow.lua' addons/$$a/$$a.toc; then \
	    "$(LUA)" tools/bundle-fennel.lua < "$(FENNEL_LUA)" > build/$$a/fennel-wow.lua; \
	    mkdir -p build/$$a/fonts build/$$a/licenses; \
	    cp "$(MONO_FONT)" build/$$a/fonts/DejaVuSansMono.ttf; \
	    cp LICENSE build/$$a/LICENSE; cp "$(FENNEL_LICENSE)" build/$$a/licenses/fennel.txt; \
	    cp "$(FONT_LICENSE)" build/$$a/licenses/dejavu.txt; chmod -R u+w build/$$a; \
	  fi; \
	done
	for p in $(PACKAGES); do \
	  $(DRIVER) --bundle package $$p build addons/Felmacs/lisp $(INTERFACE) || exit 1; \
	done
	mkdir -p build/tools
	set -e; for f in tools/sv.fnl tools/wow-stub.fnl tools/felmacs.fnl test/*.fnl; do \
	  $(DRIVER) --compile "$$f" > build/tools/$$(basename $$f .fnl).lua; \
	done

test: all
	rm -rf build/rt && mkdir -p build/rt/a/lib
	printf '(+ 1 2)\n' > build/rt/a/lib/x.fnl
	printf ';; "quoted" \\ back\n\ttab\n' > build/rt/a/init.fnl
	"$(LUA)" build/tools/sv.lua push build/rt/sv.lua build/rt/a
	"$(LUA)" build/tools/sv.lua pull build/rt/sv.lua build/rt/b
	diff -r build/rt/a build/rt/b/fs && echo "ok   sv push/pull round trip"
	"$(LUA)" build/tools/wow.lua build build/rt/sv.lua load-test buffer-test editor-test simple-test search-test fennel-mode-test fennel-tools-test dired-test package-test debugger-test condition-test advice-test inspector-test window-test tty-test desktop-test view-test ns-test workbench-test
	@$(DRIVER) --eval '(in-ns :hello.init)' \
	  --eval '(sim.target {:name :Boar :health 20 :max-health 80})' \
	  --eval '(assert (and (= 0 greeted) (= :Boar target.name) (= 25 (unit.health-percent :target))))' \
	  --keys 'C-c b' --eval '(assert visible)' --screen --size 8x60 >/dev/null
	@echo "ok   source TTY loads hello, simulates a target, evaluates and dispatches keys"

dev: check-game all
	mkdir -p "$(WOW_ADDONS)"
	for d in build/*/; do \
	  a=$$(basename $$d); \
	  if [ -f "build/$$a/$$a.toc" ]; then rm -rf "$(WOW_ADDONS)/$$a" && cp -r "build/$$a" "$(WOW_ADDONS)/$$a"; fi; \
	done

dist: all
	rm -f build/felmacs-$(VERSION).zip
	cd build && zip -qr felmacs-$(VERSION).zip Felmacs Felmacs-*
	@echo "build/felmacs-$(VERSION).zip: unzip into World of Warcraft/_<client>_/Interface/AddOns"

repl: check-runtime
	@$(DRIVER) --repl $(ARGS)

run: check-runtime
	@$(DRIVER) $(ARGS)

pull: check-save all
	"$(LUA)" build/tools/sv.lua pull "$(SV_FILE)" .

push: check-save all
	@if $(RUNNING) && [ -z "$(FORCE)" ]; then \
	  echo "WoW is running: it rewrites SavedVariables at logout. Push at character select with FORCE=1, or close WoW."; exit 1; \
	fi
	"$(LUA)" build/tools/sv.lua push "$(SV_FILE)" fs

check-runtime:
	@test -n "$(LUA)" || { echo "Lua 5.1 missing. Install lua5.1 or set LUA=/path/to/lua5.1" >&2; exit 1; }
	@test -f "$(FENNEL_LUA)" || { echo "Fennel library missing. Set FENNEL_LUA=/path/to/fennel.lua" >&2; exit 1; }

check-deps: check-runtime
	@echo "Lua executable: $(LUA)"
	@$(DRIVER) --check
	@test -f "$(MONO_FONT)" || { echo "DejaVu Sans Mono missing. Set MONO_FONT=/path/to/DejaVuSansMono.ttf" >&2; exit 1; }
	@test -f "$(FENNEL_LICENSE)" && test -f "$(FONT_LICENSE)" || { echo "Missing FENNEL_LICENSE or FONT_LICENSE" >&2; exit 1; }
	@echo "DejaVu Sans Mono ($(MONO_FONT))"

check-game:
	@test -n "$(WOW_ADDONS)" || { echo "Set WOW to the client directory or WOW_ADDONS to its AddOns directory" >&2; exit 1; }

check-save:
	@test -n "$(SV_FILE)" || { echo "No Felmacs save found. Set WOW or SV_FILE" >&2; exit 1; }

clean:
	rm -rf build
