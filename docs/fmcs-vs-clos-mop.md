# FMCS vs. CLOS+MOP

How FMCS compares with the Common Lisp Object System (CLOS), which is part of
the standard, and with the Metaobject Protocol (MOP), which most
implementations offer beside it. The two can be used in one program: FMCS
defines its own classes and objects, and leaves CLOS alone.

| | FMCS | CLOS+MOP |
|---|---|---|
| Methods belong to | a flavor | a generic function |
| Chosen by | the receiver's flavor | the classes of all required arguments, or `eql` |
| Called by | sending a message, a keyword | calling a function |
| Slots in methods | by name, in `def$method` | with `slot-value`, accessors or `with-slots` |
| `:before`, `:after`, `:around` | yes, in the same order | yes |
| Other method combinations | none | nine more built in, and `define-method-combination` |
| Unset slot | `nil` | unbound |
| Class changes reach old instances | methods only | methods and slots |
| Metaclass | `fmcs::flavor-class`, extended by messages | `standard-class`, extended by generic functions |
| Part of `typep` and `find-class` | no | yes |

Examples on this page run in order, in a package that uses `common-lisp` and
`fmcs`. FMCS exports none of the CLOS names, so `defclass` and the others
here are Common Lisp's own.

---

## FMCS Flavors vs. CLOS Objects

An FMCS object is a structure that holds a vector, and Common Lisp's own type
operators see only that structure. Use FMCS's functions instead:

```lisp
(def$flavor point ((x 0)) ())
=> #<mcs-class POINT>
(defparameter *point* (make-$instance 'point :x 3))
=> *POINT*
(type-of *point*)
=> FMCS::MCSOBJECT
(flavor-type-of *point*)
=> POINT
(flavor-typep *point* 'point)
=> T
```

A slot without a default is `nil` in FMCS, where CLOS leaves it unbound and
signals an error when it is read. FMCS has no shared slots
(`:allocation :class`), slot types or slot documentation.

## FMCS Flavor Classes vs. CLOS Classes

A flavor is the value of a variable, and `find-class` doesn't know it. A CLOS
class has a separate namespace.

Both put a class and its superclasses in one order. CLOS refuses a
definition whose order would contradict itself. FMCS always finds an order,
which may not keep the superclasses as they were listed:

```lisp
(def$flavor base () ())
=> #<mcs-class BASE>
(def$flavor derived () (base))
=> #<mcs-class DERIVED>
(def$flavor both () (base derived))
=> #<mcs-class BOTH>
($send both :cplist)
=> (#<mcs-class BOTH> #<mcs-class DERIVED> #<mcs-class BASE> #<mcs-class FMCS::STANDARD-OBJECT>)
(defclass clos-base () ())
(defclass clos-derived (clos-base) ())
(progn (defclass clos-both (clos-base clos-derived) ())
       (make-instance 'clos-both))
;; signals ERROR
```

When a class is redefined, CLOS updates its instances. FMCS doesn't: old
instances get new methods, but keep their old slots. See
[`*redefine-warnings*`](api-reference.md#redefine-warnings).

## FMCS Flavor Metaclasses vs. MOP Metaclasses

In both, classes are objects, their metaclass decides how they work, and a
new metaclass changes it for its own classes only. The MOP does it with
generic functions, and FMCS with messages to the flavor. These are the
nearest counterparts, not exact ones:

| FMCS message | MOP or CLOS generic function |
|---|---|
| `:new` | `make-instance` |
| `:init`, sent to a flavor | `initialize-instance` and `finalize-inheritance` on the class |
| `:compute-cplist` | `compute-class-precedence-list` |
| `:inherit-slots-with-defaults` | `compute-slots` |
| `:extend-subclasses-of-supers` | `add-direct-subclass` |
| `:cplist`, `:supers`, `:subclasses` | `class-precedence-list`, `class-direct-superclasses`, `class-direct-subclasses` |

The MOP goes further. Slots, methods and generic functions are objects there
too, and `slot-value-using-class` can change what reading a slot means. FMCS
has classes only: its slots are lists, and its methods are functions in a
table. In return, all of it is about 1,500 lines of Common Lisp.

## FMCS Flavor Mixins vs. CLOS Multiple Inheritance

Mixins work the same way in both, and the order of the superclasses decides
the order of the methods. FMCS adds
[`:required-instance-variables`](api-reference.md#required-instance-variables),
so that a mixin's methods can use the slots of the flavors it will be mixed
with. In CLOS, `slot-value` works on any slot name, so nothing needs
declaring. Neither checks beforehand that the slot will be there.

## FMCS Demon Methods vs. CLOS Generic Functions

FMCS's qualifiers run in the order of the standard method combination in
CLOS. The same message and the same generic function give the same trail:

```lisp
(def$method (base :greet) () (format t "main~%"))
=> ":GREET of BASE"
(def$method (derived :before :greet) () (format t "before~%"))
=> ":BEFORE :GREET of DERIVED"
(def$method (derived :after :greet) () (format t "after~%"))
=> ":AFTER :GREET of DERIVED"
($send (make-$instance 'derived) :greet)
;; prints: before
;; prints: main
;; prints: after
=> NIL
(defgeneric greet (object))
(defmethod greet ((object clos-base)) (format t "main~%"))
(defmethod greet :before ((object clos-derived)) (format t "before~%"))
(defmethod greet :after ((object clos-derived)) (format t "after~%"))
(greet (make-instance 'clos-derived))
;; prints: before
;; prints: main
;; prints: after
=> NIL
```

What differs is what a method belongs to:

- **One receiver:** a message is sent to one object. A generic function can
  choose by several arguments, which FMCS has to do by sending a second
  message.
- **Open messages:** any object can be sent any message, and answer unknown
  ones with `:default-handler`. In CLOS, `no-applicable-method` belongs to the
  generic function, not to the object.
- **Lambda lists:** methods for one message can take different arguments in
  different flavors. A generic function's methods must agree.

## FMCS Frames

CLOS has no counterpart, and FMCS's frames add nothing to flavors but a name.
See [Concepts](concepts.md#frames).

## FMCS Behaviors

`def$behavior` is closest to `defmethod`: in both, slots aren't variables in
the body unless you ask. `def$method` is closest to a `defmethod` whose whole
body is in `with-slots`. The difference is that `with-slots` uses symbol
macros, so a local variable can shadow a slot. FMCS replaces the names before
the code is compiled, and there a local variable can't.

## FMCS Traces

`trace$method` traces one message for one flavor. The standard `trace` traces
a function, so on a generic function it reports calls for every class.
Several implementations can trace single methods, each in its own way.

## FMCS Whoppers

A whopper is an `:around` method, and `continue-whopper` is
`call-next-method`. Without arguments, both pass on the original ones. In a
primary method, `continue-whopper` calls the next primary method, as
`call-next-method` does. FMCS has no `next-method-p`.

---

Copyright &copy; 1984&ndash;2026, the [FMCS Authors](https://github.com/thephoeron/fmcs#authors). Released under the [MIT License](https://github.com/thephoeron/fmcs/blob/main/LICENSE).

Back to the [FMCS User Manual](index.md)
