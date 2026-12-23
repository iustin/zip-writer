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

# Opens zips with unzip, 7-Zip, bsdtar and Python, which have to be installed.
EXTERNAL = cabal test zip-writer-external --enable-tests -f external-tests \
	  --test-show-details=direct
test-external:
	$(EXTERNAL) '--test-option=--pattern=Fixed zips'

# The same with a zip over 4 GB, which goes to the directory for temporary
# files. Set TMPDIR to use another one.
test-external-large:
	$(EXTERNAL) '--test-option=--pattern=Large zip'

# Writes two zips to open by hand, in Archive Utility on macOS and in Explorer on
# Windows: small.zip, and large.zip with over 4 GB. The programs above check
# them first.
sample-zips:
	@test -n "$(DIR)" || { echo "Usage: make sample-zips DIR=directory" >&2; exit 1; }
	ZIP_WRITER_KEEP="$(abspath $(DIR))" $(EXTERNAL) \
	  '--test-option=--pattern=/small.zip/ || /large.zip/'

dist:
	cabal sdist

lint:
	@rm -f report.html
	hlint --report -c src test

clean:
	cabal clean
	rm -rf dist
	rm -f report.html cabal.project.local

.PHONY: build int-docs haddock configure test test-external \
	test-external-large sample-zips dist lint clean
