# FMCS

[![Quicklisp](https://quickdocs.org/badge/fmcs.svg)](https://quickdocs.org/fmcs)
[![MIT License](https://img.shields.io/badge/license-MIT-blue.svg)](./LICENSE)

This is the Flavors Meta-Class System (FMCS) for _Demonic Metaprogramming_ in Common Lisp, an alternative to CLOS+MOP. It has been restored from the [CMU AI Repository][CMUAIREPO], alongside Jürgen Walther's [BABYLON][] AI Workbench system, from which the sources were extracted.

## Installing

FMCS is in [Quicklisp](https://www.quicklisp.org/beta/):

```lisp
(ql:quickload "fmcs")
```

To use it in a system of your own, add `"fmcs"` to the system's `:depends-on`. On SBCL, read [SBCL Users](#sbcl-users) first.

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
- [ ] Generate unit tests

## Demonic Metaprogramming

Demonic metaprogramming treats every choice that a metaprogram leaves open, such as which flavors a mixin ends up in, as made by an opponent: the code has to be right whichever way it goes. The manual explains the idea in [What Is Demonic Metaprogramming?](docs/demonic-metaprogramming.md), and compares FMCS with CLOS and the MOP in [FMCS vs. CLOS+MOP](docs/fmcs-vs-clos-mop.md).

## SBCL Users

For SBCL, FMCS relies on `FARE-QUASIQUOTE` to macroexpand backquote syntax in keeping with idiomatic conventions followed by all other Common Lisp implementations.

When using FMCS for your own projects, you will need to conditionally depend on `FARE-QUASIQUOTE-EXTRAS` for SBCL in your ASDF systems, and use its named-readtable in every source-file where FMCS forms are used to ensure correct macroexpansion at every level.

For example, in your ASDF system definition:

```lisp
(defsystem my-project
  ...
  :depends-on ((:feature :sbcl fare-quasiquote-extras)
               fmcs)
  :components ((:file "package")
               (:file "my-project")))
```

And in your source-files:

```lisp
(in-package :my-project)

#+sbcl
(named-readtables:in-readtable :fare-quasiquote)

...

#+sbcl
(named-readtables:in-readtable :standard)

;; eof
```

Alternatively, as the documentation for `FARE-QUASIQUOTE` suggests, you can use ASDF's `:around-compile` hook to automatically wrap all source-files in the appropriate `NAMED-READTABLES:IN-READTABLE` forms.

## Authors

- ["the Phoeron" Colin J.E. Lupton][@thephoeron]
- Jürgen Walther

Including contributions by, and code based on the work of:

- Pierre Cointe
- Thomas Christaller
- Harry Bretthauer
- Eckehard Gross
- Jürgen Kopp

The usage guide in this README and the manual in `docs/` were written by
Claude (Anthropic), orchestrated by ["the Phoeron" Colin J.E. Lupton][@thephoeron].

## License

Copyright &copy; 1984&ndash;2026, the Authors. Restored from the CMU AI Repository and released under the MIT License. Please see the [LICENSE](LICENSE) file for details.

> **Restoration Note:** as explicitly noted in the original source-code, FMCS
> was released by Jürgen Walther under similar terms as the X Windows System,
> X11, and the MIT License is the closest modern, standardized FOSS equivalent.

[BABYLON]: https://github.com/thephoeron/babylon
[BAPHOMET]: https://github.com/thephoeron/baphomet
[CMUAIREPO]: https://www.cs.cmu.edu/afs/cs.cmu.edu/project/ai-repository/ai/0.html
[@thephoeron]: https://github.com/thephoeron
