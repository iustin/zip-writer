# zip-writer

A small Haskell library that does one thing: it writes ZIP archives as a
single-pass stream, without temporary files.

It is meant for programs that produce an archive while sending it, such as a web
server that offers a selection of pictures as one download. The data is read
piece by piece and never kept in memory; only a small record per file is kept
until the end.

[![CI](https://github.com/iustin/zip-writer/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/iustin/zip-writer/actions/workflows/ci.yml)
[![Codecov](https://img.shields.io/codecov/c/github/iustin/zip-writer)](https://codecov.io/gh/iustin/zip-writer)

**Status:** under development. The writer itself is not implemented yet, and
there is no release. The sections below describe what the first release will do.

## Scope

- **Streaming:** the archive is written front to back, in one pass.
- **No compression:** files are stored as they are. This suits data that is
  already compressed, such as JPEGs.
- **Large archives:** archives over 4 GB, or with 65,535 files or more, use the
  ZIP64 extension.
- **No streaming library:** the library depends on none, and is meant to work
  with any of them through an adapter of a line or two.

### What it leaves out

- **Reading and encryption:** these stay out for good. Use
  [`zip`](https://hackage.haskell.org/package/zip) or
  [`zip-archive`](https://hackage.haskell.org/package/zip-archive) to read
  archives.
- **Compression:** not in the first version. It may be added later.
- **Single files of 4 GB or more:** these are refused with an error. Support may
  be added later.
- **Checks of names:** apart from refusing names that are empty or too long, the
  library stores names as given. The caller has to avoid duplicates, `..` and
  NUL characters.

### A limit of the format

A file's checksum and size are known only after it has been sent, so they are
written after its data. Programs that open a saved archive don't mind, because
they start from the directory at its end. Some programs that read an archive
from front to back refuse it, such as Java's `ZipInputStream`.

## Building and testing

```sh
cabal build all --enable-tests
cabal test all --enable-tests --test-show-details=direct
cabal haddock all
```

The checksum comes from the [`digest`](https://hackage.haskell.org/package/digest)
package, which needs the zlib C library and its headers (`zlib1g-dev` on Debian
and Ubuntu).

`digest` looks for zlib with `pkg-config`. Cabal does without that program if it
is missing, but Stack needs this in `stack.yaml`:

```yaml
flags:
  digest:
    pkg-config: false
```

## License

BSD-3-Clause. See [LICENSE](LICENSE).
