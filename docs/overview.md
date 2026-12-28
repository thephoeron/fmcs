# Overview

FMCS is a small object system for Common Lisp, in the Flavors tradition:
objects act on messages, and the methods for one message combine from every
flavor that an object inherits from. The flavors are objects too, of a
metaclass, so programs can ask them about themselves.

Examples on this page run in a package that uses `common-lisp` and `fmcs`.

---

## A first look

```lisp
(def$flavor account ((owner nil) (balance 0)) ())
=> #<mcs-class ACCOUNT>
(def$method (account :deposit) (amount)
  (setf balance (+ balance amount)))
=> ":DEPOSIT of ACCOUNT"
(def$method (account :before :deposit) (amount)
  (format t "Depositing ~D for ~A.~%" amount owner))
=> ":BEFORE :DEPOSIT of ACCOUNT"
($send (make-$instance 'account :owner "Ada" :balance 10) :deposit 5)
;; prints: Depositing 5 for Ada.
=> 15
```

`account` is a flavor with two slots. `:deposit` is a message, and it has two
methods here: a primary one, which does the work and gives the result, and a
demon, which runs before it. [Basic Usage](basic-usage.md) goes on from here.

## What it is made of

| File | What it holds |
|---|---|
| `core.lisp` | The kernel: objects, slots, method combination, sending and method lookup |
| `root.lisp` | The two classes that everything else starts from, `standard-object` and `standard-class` |
| `methods.lisp` | The messages that build a class, and the ones that every object answers |
| `util.lisp` | Tracing and introspection |
| `map.lisp` | The exported interface: flavors, demon methods, whoppers, frames and behaviors, mapped onto the kernel |
| `test/` | The test suite, and the tools that check it and this manual |

An object of any kind is a structure that holds a vector of slots, and its
first slot holds its class. `standard-class` is an instance of itself.

## Where it comes from

The kernel is the Meta Class System (MCS), by Harry Bretthauer and Jürgen
Kopp. Its source names two bases: ObjVlisp, by Pierre Cointe, and the Micro
Flavor System, by Thomas Christaller. The mapping to flavors is by
Bretthauer, Kopp, Eckehard Gross and Jürgen Walther, under a copyright of the
GMD, the German national research centre for computer science, for 1984 to
1989.

FMCS was part of [BABYLON](https://github.com/thephoeron/babylon), Walther's
AI workbench, which now loads it as a library. This is FMCS on its own,
restored from BABYLON's sources in the
[CMU AI Repository](https://www.cs.cmu.edu/afs/cs.cmu.edu/project/ai-repository/ai/0.html).

## Known gaps

In this version:

- Loading a compiled file again makes new flavors, where evaluating
  `def$flavor` again redefines the old ones. Flavors from other files keep
  inheriting from the old ones until those files are loaded again too.
- A traced message returns the first of its values only.
- The kernel's `fmcs::call-next-method` passes on its arguments without
  evaluating them. `continue-whopper` evaluates them.

---

Copyright &copy; 1984&ndash;2026, the [FMCS Authors](https://github.com/thephoeron/fmcs#authors). Released under the [MIT License](https://github.com/thephoeron/fmcs/blob/main/LICENSE).

Back to the [FMCS User Manual](index.md)
