.PHONY: all clean edit editor run runtime

EDITOR_MAIN:=editor/main.rkt

all: editor runtime

clean:
	rm -rf editor/compiled
	cabal v2-clean

editor: $(EDITOR_MAIN)
	raco make $<

edit: editor
	racket $(EDITOR_MAIN)

runtime:
	cabal v2-build all

run: runtime
	cabal v2-run runtime
