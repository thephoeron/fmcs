# FMCS

[![CI](https://github.com/thephoeron/fmcs/actions/workflows/ci.yml/badge.svg)](https://github.com/thephoeron/fmcs/actions/workflows/ci.yml)
[![Quicklisp](https://quickdocs.org/badge/fmcs.svg)](https://quickdocs.org/fmcs)
[![MIT License](https://img.shields.io/badge/license-MIT-blue.svg)](./LICENSE)

This is the Flavors Meta-Class System (FMCS) for _Demonic Metaprogramming_ in Common Lisp, an alternative to CLOS+MOP. It has been restored from the [CMU AI Repository][CMUAIREPO], alongside Jürgen Walther's [BABYLON][] AI Workbench system, from which the sources were extracted.

## Installing

FMCS is in [Quicklisp](https://www.quicklisp.org/beta/):

```lisp
(ql:quickload "fmcs")
```

To use it in a system of your own, add `"fmcs"` to the system's `:depends-on`. FMCS itself depends on nothing.

Quicklisp's releases can be months apart. For changes made since the last one, clone this repository into `~/quicklisp/local-projects/`, and the same form loads your copy instead.

## Basic Usage

A flavor is a class with slots and superclasses, and an instance acts on the messages sent to it. The examples run in a package that uses FMCS:

```lisp
(defpackage #:bank
  (:use #:cl #:fmcs))
(in-package #:bank)
```

**Flavors and methods.** Each slot can be read by a message of its own name, and set by the same name with `set-` in front:

```lisp
(def$flavor account ((owner nil) (balance 0)) ())

(def$method (account :deposit) (amount)
  (setf ($slot 'balance) (+ ($slot 'balance) amount)))

(defparameter *savings* (make-$instance 'account :owner "Ada" :balance 10))
($send *savings* :deposit 5)        ; => 15
($send *savings* :balance)          ; => 15
($send *savings* :set-balance 100)  ; => 100
```

**Demons.** A `:before` or `:after` method runs before or after the main method, without changing what it returns:

```lisp
(def$method (account :before :deposit) (amount)
  (format t "~&Depositing ~D for ~A.~%" amount ($slot 'owner)))

($send *savings* :deposit 5)        ; => 105, and prints: Depositing 5 for Ada.
```

**Mixins and whoppers.** A flavor inherits from every flavor in its second list. A whopper wraps the inherited method, and `continue-whopper` calls it:

```lisp
(def$flavor history-mixin ((entries nil)) ())
(def$flavor logged-account () (history-mixin account))

(defwhopper (logged-account :deposit) (amount)
  (push amount ($slot 'entries))
  (continue-whopper))

(defparameter *logged* (make-$instance 'logged-account :owner "Grace"))
($send *logged* :deposit 20)        ; => 20, and prints: Depositing 20 for Grace.
($send *logged* :entries)           ; => (20)
(flavor-typep *logged* 'account)    ; => T
```

## Documentation

The [FMCS User Manual](https://thephoeron.github.io/fmcs/) has an overview, usage guides and an API reference with an entry for every exported symbol. Its sources are in [`docs/`](docs/index.md).

## TODO

The following tasks are required to complete the restoration of FMCS:

- [x] Extract FMCS from BABYLON
- [x] Clean up original source-code
- [x] Translate German comments to English
- [ ] Restore and update original documentation
- [x] Generate API Documentation in Markdown format
- [x] Generate unit tests

## Demonic Metaprogramming

Demonic metaprogramming treats every choice that a metaprogram leaves open, such as which flavors a mixin ends up in, as made by an opponent: the code has to be right whichever way it goes. The manual explains the idea in [What Is Demonic Metaprogramming?](docs/demonic-metaprogramming.md), and compares FMCS with CLOS and the MOP in [FMCS vs. CLOS+MOP](docs/fmcs-vs-clos-mop.md).

## Portability

FMCS is portable Common Lisp. [Continuous integration](https://github.com/thephoeron/fmcs/actions/workflows/ci.yml) runs its tests on Linux with the latest binary release of each of these implementations except LispWorks:

| Implementation | Version tested | Result |
|---|---|---|
| SBCL | 2.6.11 | all tests pass |
| Clozure CL | 1.14 | all tests pass |
| ECL | 21.2.1 | all tests pass |
| ABCL | 1.9.2 | all tests pass |
| Clasp | 3.0.1-432-g90f0ff882 (nightly) | all tests pass |
| CLISP | 2.49.93+ | all tests pass |
| CMUCL | 21f | all tests pass |
| LispWorks | 8.1.2, on Windows | all tests pass |

Continuous integration doesn't cover LispWorks, whose tests were run by hand on 2026-12-29. FMCS isn't tested on Allegro CL yet. Up to version 2.4.0, SBCL needed `fare-quasiquote` and its readtable around FMCS forms with backquote. Since 2.4.1 it doesn't, and code that still uses them keeps working if its own system depends on `fare-quasiquote-extras`.

To run the tests, which use [cl-falsify](https://github.com/thephoeron/cl-falsify):

```lisp
(ql:quickload "fmcs/test")
(asdf:test-system "fmcs")
```

`test/tools/` has scripts that report their branch coverage, check that they catch deliberate faults, and check the examples in the manual.

## Authors

- ["the Phoeron" Colin J.E. Lupton][@thephoeron]
- Jürgen Walther

Including contributions by, and code based on the work of:

- Pierre Cointe
- Thomas Christaller
- Harry Bretthauer
- Eckehard Gross
- Jürgen Kopp

The usage guide in this README, the manual in `docs/`, the test suite, and the
changes in version 2.4.1 were written by Claude (Anthropic), orchestrated by
["the Phoeron" Colin J.E. Lupton][@thephoeron].

## License

Copyright &copy; 1984&ndash;2026, the Authors. Restored from the CMU AI Repository and released under the MIT License. Please see the [LICENSE](LICENSE) file for details.

> **Restoration Note:** as the documents that came with BABYLON note, Jürgen
> Walther released it, and FMCS with it, under terms similar to those of the X
> Window System, X11. The MIT License is the closest modern, standardized FOSS
> equivalent. The header of `map.lisp` gives the copyright for 1984 to 1989 to
> the GMD, the German national research centre for computer science.

[BABYLON]: https://github.com/thephoeron/babylon
[BAPHOMET]: https://github.com/thephoeron/baphomet
[CMUAIREPO]: https://www.cs.cmu.edu/afs/cs.cmu.edu/project/ai-repository/ai/0.html
[@thephoeron]: https://github.com/thephoeron
