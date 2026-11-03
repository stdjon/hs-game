.PHONY: all clean edit editor format nuklear run runtime sdl tags

EDITOR_MAIN:=editor/main.rkt

all: editor runtime

clean:
	rm -rf editor/compiled
	cabal v2-clean

editor: $(EDITOR_MAIN)
	raco make $<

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

run: runtime
	cabal v2-run runtime -- $_

format:
	fourmolu -i libraries runtime

tags:
	fast-tags --nomerge -R .
	ctags -a --language-force=scheme -R editor

