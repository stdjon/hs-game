.PHONY: all clean edit editor format nuklear run runtime sdl tags

ifeq ($(VIM),)
all:
	cabal v2-build all

editor:
	cabal v2-build editor

runtime:
	cabal v2-build nuklear sdl runtime
else
all: editor runtime
# We want QuickFix to work when building from inside Vim.
editor:
	@echo Entering directory $(abspath editor)
	cabal v2-build editor
	@echo Leaving directory

runtime: nuklear sdl
	@echo Entering directory $(abspath runtime)
	cabal v2-build runtime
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

clean:
	cabal v2-clean all

edit: editor
	cabal v2-run editor -- $_

run: runtime
	cabal v2-run runtime -- $_

format:
	fourmolu -i editor libraries runtime

tags:
	fast-tags --nomerge -R .
	ctags -a --language-force=scheme -R editor

