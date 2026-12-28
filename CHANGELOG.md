# Changelog

FMCS follows [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## 2.4.1

### Fixed

- FMCS loads on ABCL and Clasp. ABCL rejected the superclasses in the
  expansions of `def$flavor` and two kernel macros, and Clasp rejected a dotted
  lambda list.
- A slot's name after a comma in a backquoted form works on SBCL without
  `fare-quasiquote`, because `def$method`, `def$behavior` and `defwhopper` now
  expand backquoted forms before they look for names. They also no longer alter
  the source that they are given.
- `undef$method` removes a method. It used to signal an error, since the
  operator it expanded into didn't exist.
- A traced message can have whoppers. Sending it used to signal an error, since
  the function that prints such calls didn't exist.
- An unknown message to an object without a `:default-handler` signals an error
  instead of looping without end.
- A flavor redefined with other superclasses no longer runs the methods of the
  old ones for messages it had received before.
- A redefined flavor keeps the methods that were defined for its slots' messages,
  and drops the messages of slots that are gone, which read other slots.
- A string that is the whole body of a method is its value. It was taken for
  documentation, and the method returned something else.

### Changed

- FMCS no longer depends on `fare-quasiquote-extras`. A system that uses the
  `:fare-quasiquote` readtable has to depend on it itself.
- A declaration for Macintosh Common Lisp and old versions of Allegro CL is
  gone, and those take the same branch as the other implementations.
- The LICENSE names the GMD, as the header of `map.lisp` does, and the licence
  notes say where BABYLON's own documents set the terms.

### Added

- A test suite of 64 tests, run by GitHub Actions on SBCL, Clozure CL, ECL, ABCL,
  Clasp, CLISP and CMUCL. `(asdf:test-system "fmcs")` runs it.
- Tools in `test/tools/` that report the tests' coverage, check that they catch
  deliberate faults, and check the manual's examples.
- Docstrings for every definition, with corrections to those that were there.

## 2.4.0

The first version on its own, extracted in 2023 from BABYLON 2.3.
