# Basic Usage

A guide to everyday work with FMCS, one task to a section. The examples build
on each other, so run them in order. [Concepts](concepts.md) explains the
ideas behind them, and the [API Reference](api-reference.md) has the details.

---

## Installation

FMCS is in [Quicklisp](https://www.quicklisp.org/beta/):

```
(ql:quickload "fmcs")
```

Quicklisp's releases can be months apart. For changes made since the last
one, clone the repository into `~/quicklisp/local-projects/`, and the same
form loads your copy. FMCS is an ASDF system, so
`(asdf:load-system "fmcs")` works too where ASDF can find it.

To use FMCS in a system of your own, add `"fmcs"` to its `:depends-on`, and
use its package:

```
(defpackage #:bank
  (:use #:cl #:fmcs))

(in-package #:bank)
```

The examples below run in such a package.

## Defining Flavor Classes

`def$flavor` takes a name, a list of slots and a list of superclasses. A slot
can have a default:

```lisp
(def$flavor account ((owner nil) (balance 0)) ())
=> #<mcs-class ACCOUNT>
```

`make-$instance` makes an instance, with keywords for the slots:

```lisp
(defparameter *savings* (make-$instance 'account :owner "Ada" :balance 10))
=> *SAVINGS*
```

Every slot comes with two messages, one to read it and one to set it:

```lisp
($send *savings* :balance)
=> 10
($send *savings* :set-balance 100)
=> 100
```

## Defining Demon Methods

`def$method` says what a flavor's instances do on receiving a message. In the
body, slots are used by name, and `self` is the instance:

```lisp
(def$method (account :deposit) (amount)
  (setf balance (+ balance amount)))
=> ":DEPOSIT of ACCOUNT"
($send *savings* :deposit 5)
=> 105
```

Don't give a parameter the name of a slot: FMCS replaces the name wherever
it stands in the body, so it would read the slot. `($slot 'balance)` is the
explicit way to name a slot, and does the same thing.

A `:before` or `:after` method is a demon. It runs before or after the
primary method, and can't change what the message returns:

```lisp
(def$method (account :before :deposit) (amount)
  (format t "Depositing ~D for ~A.~%" amount owner))
=> ":BEFORE :DEPOSIT of ACCOUNT"
($send *savings* :deposit 5)
;; prints: Depositing 5 for Ada.
=> 110
```

To set an instance up when it is made, put an `:after` demon on `:init`:

```lisp
(def$flavor numbered-account ((number nil)) (account))
=> #<mcs-class NUMBERED-ACCOUNT>
(defvar *last-number* 0)
=> *LAST-NUMBER*
(def$method (numbered-account :after :init) (&rest values)
  (declare (ignore values))
  (setf number (incf *last-number*)))
=> ":AFTER :INIT of NUMBERED-ACCOUNT"
($send (make-$instance 'numbered-account) :number)
=> 1
```

## Defining Flavor Mixins

A mixin adds one feature to the flavors that inherit from it. It is an
ordinary flavor, so define it with `def$flavor` and list it before the main
flavor:

```lisp
(def$flavor history-mixin ((entries nil)) ())
=> #<mcs-class HISTORY-MIXIN>
(def$method (history-mixin :after :deposit) (amount)
  (push amount entries))
=> ":AFTER :DEPOSIT of HISTORY-MIXIN"
(def$flavor logged-account () (history-mixin account))
=> #<mcs-class LOGGED-ACCOUNT>
(defparameter *logged* (make-$instance 'logged-account :owner "Grace"))
=> *LOGGED*
($send *logged* :deposit 20)
;; prints: Depositing 20 for Grace.
=> 20
($send *logged* :entries)
=> (20)
```

When a mixin's methods use a slot that only the other flavors have, declare
it with `:required-instance-variables`:

```lisp
(def$flavor statement-mixin () () (:required-instance-variables owner balance))
=> #<mcs-class STATEMENT-MIXIN>
(def$method (statement-mixin :statement) ()
  (format nil "~A has ~D" owner balance))
=> ":STATEMENT of STATEMENT-MIXIN"
(def$flavor full-account () (statement-mixin logged-account))
=> #<mcs-class FULL-ACCOUNT>
($send (make-$instance 'full-account :owner "Alan" :balance 3) :statement)
=> "Alan has 3"
```

## Defining Whoppers

A whopper wraps every other method for a message. It can change the
arguments, change the result, or not go on at all. `continue-whopper` runs
what it wraps:

```lisp
(def$flavor capped-account ((cap 100)) (account))
=> #<mcs-class CAPPED-ACCOUNT>
(defwhopper (capped-account :deposit) (amount)
  (if (> (+ balance amount) cap)
      :refused
      (continue-whopper)))
=> ":AROUND :DEPOSIT of CAPPED-ACCOUNT"
(defparameter *capped* (make-$instance 'capped-account :owner "Kurt"))
=> *CAPPED*
($send *capped* :deposit 60)
;; prints: Depositing 60 for Kurt.
=> 60
($send *capped* :deposit 60)
=> :REFUSED
```

The second deposit printed nothing, because the whopper stopped the demon
along with the primary method.

## Defining Behaviors

`def$behavior` is `def$method` without the slot names: the body names slots
only through `$slot` or messages to `self`. Use it when a parameter should
have a slot's name:

```lisp
(def$behavior (account :rename) (owner)
  (setf ($slot 'owner) owner))
=> ":RENAME of ACCOUNT"
($send *savings* :rename "Ada L.")
=> "Ada L."
($send *savings* :owner)
=> "Ada L."
```

## Defining Frames

`def$frame` is another name for `def$flavor`, for code that speaks of frames:

```lisp
(def$frame customer ((name nil) (accounts nil)) ())
=> #<mcs-class CUSTOMER>
($send (make-$instance 'customer :name "Ada") :name)
=> "Ada"
```

## Defining Traces

`trace$method` prints each call of a message, for one flavor, and
`untrace$method` ends it:

```lisp
(trace$method (account :rename))
=> FMCS::TRACED-SIMPLE-COMBINATION
($send *savings* :rename "Ada")
;; prints: Entering method :RENAME of class ACCOUNT
;; prints: Exiting method  :RENAME of class ACCOUNT with result: "Ada"
=> "Ada"
(untrace$method (account :rename))
=> FMCS::SIMPLE-METHOD-COMBINATION
```

Don't trace a message that has whoppers: in this version, sending it then
signals an error. To see which methods a message runs, without running them,
send `:how-combined`, which works for whoppers too:

```lisp
($send *capped* :how-combined :deposit)
;; prints: selector :DEPOSIT has combination type: FMCS::STANDARD-METHOD-COMBINATION
;; prints: around methods are defined in class:
;; prints: CAPPED-ACCOUNT
;; prints: before methods are defined in class:
;; prints: ACCOUNT
;; prints: primary methods are defined in class:
;; prints: ACCOUNT
=> NIL
```

## Defining Flavor Metaclasses

A metaclass is a flavor whose instances are flavors. FMCS has no exported
form for making one, but `def$flavor` can, by inheriting from
`fmcs::flavor-class`. That symbol isn't exported, so this may change.

This metaclass gives its flavors a note about what they are for. The
`:before` demon does the first half of building a flavor, which `def$flavor`
does itself for ordinary ones:

```lisp
(def$flavor noted-class ((note "")) (fmcs::flavor-class))
=> #<mcs-class NOTED-CLASS>
(def$method (noted-class :before :init) (&rest values)
  (declare (ignore values))
  ($send self :basic-init))
=> ":BEFORE :INIT of NOTED-CLASS"
```

Make a flavor of it with `make-$instance`, and keep it in a variable of its
own name, where the rest of FMCS looks for it. Its superclasses are given as
flavors, not names:

```lisp
(defparameter gift-account
  (make-$instance 'noted-class :name 'gift-account
                               :supers (list account)
                               :own-slots '((giver nil))
                               :note "Opened for someone else."))
=> GIFT-ACCOUNT
($send gift-account :note)
=> "Opened for someone else."
($send (make-$instance 'gift-account :owner "Ada" :giver "Charles") :giver)
=> "Charles"
```

Don't redefine such a flavor with `def$flavor`, which makes ordinary flavors
only.

## SBCL Users

`def$method` and `defwhopper` replace slot names by walking the method's
body. On SBCL, the standard reader turns a backquoted form into objects that
FMCS can't look inside, so a slot's name after a comma isn't replaced.
There are two ways round it.

Use `$slot` after the comma, which needs nothing else:

```lisp
(def$method (account :summary) () `(:balance ,($slot 'balance)))
=> ":SUMMARY of ACCOUNT"
($send *savings* :summary)
=> (:BALANCE 110)
```

Or read the file with
[`fare-quasiquote`](https://quickdocs.org/fare-quasiquote), which FMCS itself
loads on SBCL. In your system definition:

```lisp
(defsystem "my-project"
  :depends-on ((:feature :sbcl "fare-quasiquote-extras")
               "fmcs")
  :serial t
  :components ((:file "package")
               (:file "my-project")))
```

And in each source file that has backquote in its method bodies:

```lisp
(in-package #:my-project)

#+sbcl
(named-readtables:in-readtable :fare-quasiquote)

(def$flavor account ((owner nil) (balance 0)) ())

(def$method (account :summary) ()
  `(:balance ,balance))

#+sbcl
(named-readtables:in-readtable :standard)
```

Either way, don't write a slot's name as plain data in the backquoted form,
like `` `(balance ,balance) ``: it is replaced there too. Use a keyword.

An `:fmcs` readtable that does this for you is planned, and isn't in this
version.

---

Copyright &copy; 1984&ndash;2026, the [FMCS Authors](https://github.com/thephoeron/fmcs#authors). Released under the [MIT License](https://github.com/thephoeron/fmcs/blob/main/LICENSE).

Back to the [FMCS User Manual](index.md)
