CABAL_OPTS = --haddock-hyperlink-source

build:
	cabal build all --enable-tests

int-docs:
	cabal haddock all \
	  $(CABAL_OPTS) \
	  --haddock-internal

haddock:
	cabal haddock all \
	  $(CABAL_OPTS)

configure:
	cabal clean
	cabal configure --enable-tests --enable-coverage --ghc-options=-Werror

test:
	cabal build all --enable-tests
	cabal test all --enable-tests --test-show-details=direct

dist:
	cabal sdist

lint:
	@rm -f report.html
	hlint --report -c src test

clean:
	cabal clean
	rm -rf dist
	rm -f report.html cabal.project.local

.PHONY: build int-docs haddock configure test dist lint clean
