FENNEL_LUA ?= $(firstword $(wildcard $(GUIX_ENVIRONMENT)/share/lua/*/fennel.lua))
MONO_FONT ?= $(GUIX_ENVIRONMENT)/share/fonts/truetype/DejaVuSansMono.ttf
FENNEL_LICENSE ?= $(firstword $(wildcard $(GUIX_ENVIRONMENT)/share/doc/fennel-*/LICENSE))
FONT_LICENSE ?= $(firstword $(wildcard $(GUIX_ENVIRONMENT)/share/doc/font-dejavu-*/LICENSE))
VERSION = $(shell sed -n 's/.*core-version "\(.*\)".*/\1/p' addons/Felmacs/lisp/fe/package.fnl)
WOW ?= $(HOME)/.local/share/guix-sandbox-home/Games/battlenet/pfx/drive_c/Program Files (x86)/World of Warcraft/_forever_
WOW_ADDONS ?= $(WOW)/Interface/AddOns
GLOBALS = CreateFrame,C_Timer,hooksecurefunc,ReloadUI,SlashCmdList,DEFAULT_CHAT_FRAME,UIParent,ChatFontNormal,IsControlKeyDown,IsAltKeyDown,IsShiftKeyDown,InCombatLockdown,time,date,loadstring,setfenv,getfenv
ADDONS = $(notdir $(wildcard addons/*))
PACKAGES = $(wildcard packages/*)
INTERFACE = 16001
SV = Felmacs
SV_FILE = $(shell ls -t "$(WOW)"/WTF/Account/*/SavedVariables/$(SV).lua 2>/dev/null | head -1)
RUNNING = pgrep -f "[W]ow.exe" >/dev/null

.PHONY: all test dev dist run pull push clean

all:
	rm -rf build
	for a in $(ADDONS); do \
	  mkdir -p build/$$a && cp addons/$$a/*.toc build/$$a/ && \
	  for f in addons/$$a/*.fnl; do \
	    fennel --globals $(GLOBALS) --compile $$f > build/$$a/$$(basename $$f .fnl).lua || exit 1; \
	  done; \
	  if [ -d addons/$$a/lisp ]; then \
	    fennel tools/pkg.fnl core addons/$$a/lisp build/$$a/lisp.lua "$(GLOBALS)" || exit 1; \
	  fi; \
	  if grep -qx 'fennel-wow.lua' addons/$$a/$$a.toc; then \
	    cat wrap/head.lua $(FENNEL_LUA) wrap/tail.lua > build/$$a/fennel-wow.lua; \
	    mkdir -p build/$$a/fonts build/$$a/licenses && cp $(MONO_FONT) build/$$a/fonts/ && \
	    cp LICENSE build/$$a/LICENSE && cp $(FENNEL_LICENSE) build/$$a/licenses/fennel.txt && \
	    cp $(FONT_LICENSE) build/$$a/licenses/dejavu.txt && chmod -R u+w build/$$a; \
	  fi; \
	done
	for p in $(PACKAGES); do \
	  fennel tools/pkg.fnl package $$p build addons/Felmacs/lisp $(INTERFACE) || exit 1; \
	done
	mkdir -p build/tools
	for f in tools/sv.fnl tools/wow-stub.fnl tools/felmacs.fnl test/*.fnl; do fennel --compile $$f > build/tools/$$(basename $$f .fnl).lua || exit 1; done

test: all
	rm -rf build/rt && mkdir -p build/rt/a/lib
	printf '(+ 1 2)\n' > build/rt/a/lib/x.fnl
	printf ';; "quoted" \\ back\n\ttab\n' > build/rt/a/init.fnl
	lua build/tools/sv.lua push build/rt/sv.lua build/rt/a
	lua build/tools/sv.lua pull build/rt/sv.lua build/rt/b
	diff -r build/rt/a build/rt/b/fs && echo "ok   sv push/pull round trip"
	lua build/tools/wow.lua build build/rt/sv.lua load-test buffer-test editor-test simple-test search-test fennel-mode-test fennel-tools-test dired-test package-test debugger-test condition-test advice-test inspector-test window-test tty-test desktop-test view-test

dev: all
	mkdir -p "$(WOW_ADDONS)"
	for d in build/*/; do \
	  a=$$(basename $$d); \
	  if [ -f "build/$$a/$$a.toc" ]; then rm -rf "$(WOW_ADDONS)/$$a" && cp -r "build/$$a" "$(WOW_ADDONS)/$$a"; fi; \
	done

dist: all
	rm -f build/felmacs-$(VERSION).zip
	cd build && zip -qr felmacs-$(VERSION).zip Felmacs Felmacs-*
	@echo "build/felmacs-$(VERSION).zip: unzip into World of Warcraft/_<client>_/Interface/AddOns"

run: all
	@lua build/tools/felmacs.lua build $(ARGS)

pull: all
	lua build/tools/sv.lua pull "$(SV_FILE)" .

push: all
	@if $(RUNNING) && [ -z "$(FORCE)" ]; then \
	  echo "WoW is running: it rewrites SavedVariables at logout. Push at character select with FORCE=1, or close WoW."; exit 1; \
	fi
	lua build/tools/sv.lua push "$(SV_FILE)" fs

clean:
	rm -rf build
