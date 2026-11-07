.PHONY: all clean edit editor editor-clean format
.PHONY: nuklear run runtime runtime-clean sdl tags

EDITOR_MAIN:=editor/main.rkt

all: editor runtime

clean: editor-clean runtime-clean

editor: $(EDITOR_MAIN)
	raco make $<

editor-clean:
	rm -rf editor/compiled
	rm -rf editor/*/compiled

edit: editor
	racket $(EDITOR_MAIN) $_

ifeq ($(VIM),)
runtime:
	cabal v2-build all
else
# We want QuickFix to work when building from inside Vim.
runtime: nuklear sdl
	@echo Entering directory $(abspath runtime)
	cabal v2-build all
	@echo Leaving directory

nuklear:
	@echo Entering directory $(abspath libraries/nuklear)
	cabal v2-build nuklear
	@echo Leaving directory

sdl:
	@echo Entering directory $(abspath libraries/sdl)
	cabal v2-build sdl
	@echo Leaving directory
endif

runtime-clean:
	cabal v2-clean

run: runtime
	cabal v2-run runtime -- $_

format:
	fourmolu -i libraries runtime

tags:
	fast-tags --nomerge -R .
	ctags -a --language-force=scheme -R editor

