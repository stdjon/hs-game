.PHONY: all clean edit editor format run runtime tags

EDITOR_MAIN:=editor/main.rkt

all: editor runtime

clean:
	rm -rf editor/compiled
	cabal v2-clean

editor: $(EDITOR_MAIN)
	raco make $<

edit: editor
	racket $(EDITOR_MAIN) $_

runtime:
	cabal v2-build all

run: runtime
	cabal v2-run runtime -- $_

format:
	fourmolu -i libraries runtime

tags:
	fast-tags --nomerge -R .
	ctags -a --language-force=scheme -R editor

