## Version 0.1.0.0

*released Fri, 25 Dec 2026*

Initial version of `zip-writer`:

* `writeZip` writes a zip as a single-pass stream, from entries made with
  `entry`. It works in any monad, though lazy ones can keep the data in
  memory, and depends on no streaming library.
* Names that the format forbids, or that are not safe to extract, are refused.
  `checkName` does the same check before anything is sent.
* Files are stored without compression. Zips over 4 GB, or with 65,535 files
  or more, use ZIP64.
* The README has adapters for `conduit`, `streaming`, `pipes` and a plain
  file handle.
