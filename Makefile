# make           fast build       -O0                        -> dist-fast
# make release   optimised        -O2                        -> dist-release
# make debug     memory profiling -O0 + cost centres         -> dist-debug
# make debug2    flamegraphs      -O2 + late profiling       -> dist-debug2

CABAL := cabal
EXE   := exe:diagram

FAST    := --enable-optimization=0
RELEASE := --enable-optimization=2 --ghc-options="-threaded -rtsopts -with-rtsopts=-N"
DEBUG   := --enable-optimization=0 --enable-profiling --profiling-detail=all-functions --ghc-options="-fprof-cafs -rtsopts"
DEBUG2  := --enable-optimization=2 --enable-profiling --profiling-detail=late-toplevel --ghc-options="-finfo-table-map -fdistinct-constructor-tables -rtsopts"

.DEFAULT_GOAL := fast
.PHONY: fast release debug debug2 docs clean help

fast:
	$(CABAL) build --builddir=dist-fast $(FAST) $(EXE)

release:
	$(CABAL) build --builddir=dist-release $(RELEASE) $(EXE)

debug:
	$(CABAL) build --builddir=dist-debug $(DEBUG) $(EXE)
        # heap profile: diagram +RTS -hc -RTS   (also -hy -hm -hd -hT, or -p, -xc)

debug2:
	$(CABAL) build --builddir=dist-debug2 $(DEBUG2) $(EXE)
        # flamegraph: diagram +RTS -p -RTS  &&  ghc-prof-flamegraph diagram.prof

clean:
	-$(CABAL) clean
	rm -rf dist-fast dist-release dist-debug dist-debug2 dist-docs

docs:
	$(CABAL) haddock --builddir=dist-docs \
		--haddock-executables \
		--haddock-internal \
		--haddock-hyperlink-source \
		--haddock-html-location='https://hackage.haskell.org/package/$$pkg-$$version/docs' \
		--open

help:
	@echo "make          -O0, fast build"
	@echo "make release  -O2, fast execution"
	@echo "make debug    -O0 + profiling"
	@echo "make debug2   -O2 + late profiling"
	@echo "make docs     Haddock, internal + source links"
	@echo "make clean    remove build dirs"
