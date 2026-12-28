# Concepts

The ideas FMCS is built from, and how they fit together. For how to use each,
see [Basic Usage](basic-usage.md).

Examples on this page run in order, in a package that uses `common-lisp` and
`fmcs`.

---

## Flavors

A flavor is a kind of object: it says which slots its instances have and
which messages they act on. Programs work by sending messages. The sender
names the message and gives arguments; the receiver's flavor decides what
happens. The same message can mean different things to different receivers:

```lisp
(def$flavor square ((side 1)) ())
=> #<mcs-class SQUARE>
(def$method (square :area) () (* side side))
=> ":AREA of SQUARE"
(def$flavor rectangle ((width 1) (height 1)) ())
=> #<mcs-class RECTANGLE>
(def$method (rectangle :area) () (* width height))
=> ":AREA of RECTANGLE"
(mapcar (lambda (shape) ($send shape :area))
        (list (make-$instance 'square :side 3)
              (make-$instance 'rectangle :width 2 :height 5)))
=> (9 10)
```

Messages are keywords. A message that a receiver has no method for goes to
its `:default-handler`, which signals an error unless a flavor redefines it.

## Flavor Classes

The flavor itself is an object, a class, which is the value of the variable
with its name. That is why a flavor's name is quoted for `make-$instance`,
and not in `($send square :subclasses)`, where the flavor is the receiver.

Flavors inherit slots and methods from their superclasses. FMCS puts a flavor
and everything it inherits from in one order, its **precedence list**, most
specific first. The list decides which primary method runs, in which order
demons run, and, with [one exception](api-reference.md#defflavor), whose slot
default counts. It is made by taking the flavor, then its superclasses' lists
one after another, and keeping only the last appearance of anything that
repeats.

This is a diamond, drawn as a Hasse diagram with the more general flavors
higher:

```
       standard-object
              |
            shape
           /     \
     colored     labeled
           \     /
            badge
```

```lisp
(def$flavor shape () ())
=> #<mcs-class SHAPE>
(def$flavor colored ((color :red)) (shape))
=> #<mcs-class COLORED>
(def$flavor labeled ((label "")) (shape))
=> #<mcs-class LABELED>
(def$flavor badge () (colored labeled))
=> #<mcs-class BADGE>
($send badge :cplist)
=> (#<mcs-class BADGE> #<mcs-class COLORED> #<mcs-class LABELED> #<mcs-class SHAPE> #<mcs-class FMCS::STANDARD-OBJECT>)
```

`shape` is reached twice, and keeps its last place, after both flavors that
inherit from it.

## Flavor Metaclasses

The class of a flavor is a metaclass, `fmcs::flavor-class`. It holds what all
flavors have in common: that they have a name, superclasses, slots and
methods, and how they make instances. Because flavors are its instances, they
answer messages, and what the messages do can be extended like anything else.
`fmcs::flavor-class` inherits from `fmcs::standard-class`, whose class is
itself, so the chain of classes ends there:

```lisp
($send badge :isit)
=> #<mcs-class FMCS::FLAVOR-CLASS>
($send fmcs::flavor-class :isit)
=> #<mcs-class FMCS::STANDARD-CLASS>
($send fmcs::standard-class :isit)
=> #<mcs-class FMCS::STANDARD-CLASS>
```

## Flavor Mixins

A mixin is a flavor that holds one feature and isn't meant to be used alone,
like `colored` above. FMCS doesn't tell mixins from other flavors: it's a way
of using them. Mixing works because each flavor adds its own demons and
whoppers to a message, and the combination runs them all.

## Demon Methods

A demon is a method that runs because a message was sent, without the sender
or the main method knowing about it. For each message, a flavor can have:

| Method | Runs | Its value |
|---|---|---|
| `:before` demon | Before the primary method, most specific flavor first | Ignored |
| primary method | One, from the most specific flavor that has it | The message's result |
| `:after` demon | After the primary method, most specific flavor last | Ignored |
| `:around` method, or whopper | Outside all of these, most specific flavor outermost | Replaces the result |

So a specific flavor's demons are always outside a general one's:

```lisp
(def$method (shape :draw) () (format t "shape~%") :drawn)
=> ":DRAW of SHAPE"
(def$method (shape :before :draw) () (format t "before shape~%"))
=> ":BEFORE :DRAW of SHAPE"
(def$method (badge :before :draw) () (format t "before badge~%"))
=> ":BEFORE :DRAW of BADGE"
(def$method (shape :after :draw) () (format t "after shape~%"))
=> ":AFTER :DRAW of SHAPE"
(def$method (badge :after :draw) () (format t "after badge~%"))
=> ":AFTER :DRAW of BADGE"
($send (make-$instance 'badge) :draw)
;; prints: before badge
;; prints: before shape
;; prints: shape
;; prints: after shape
;; prints: after badge
=> :DRAWN
```

FMCS combines a message's methods the first time an instance of a flavor
receives it, and keeps the result until one of the methods changes.

## Frames

A frame, in knowledge representation, describes a thing by its named slots.
To FMCS, a frame is a flavor: `def$frame` expands into `def$flavor`. BABYLON
builds its frame language on top, with what a frame needs beyond that.

## Behaviors

A behavior is a method whose body doesn't get slots as variables.
`def$behavior` makes one, and it combines with the flavor's other methods in
the same way. Code that is generated, or that uses its parameters' names
freely, is safer as a behavior, since nothing in it is replaced except
`($send self ...)`, which is only made faster.

## Traces

A trace reports each time a message is received and what it returned. Traces
belong to a flavor and a message, not to a method, because what runs is the
whole combination. Defining any of its methods again makes a new combination,
which isn't traced.

## Whoppers

A whopper is a method around all the others, named after the ones in Flavors.
Demons can only add to what a message does. A whopper controls it: it runs
the rest with `continue-whopper`, once, several times or never, with the same
arguments or others, and returns what it likes. When several flavors have
whoppers for a message, the most specific one's is outermost, and each
continues into the next.

---

Copyright &copy; 1984&ndash;2026, the [FMCS Authors](https://github.com/thephoeron/fmcs#authors). Released under the [MIT License](https://github.com/thephoeron/fmcs/blob/main/LICENSE).

Back to the [FMCS User Manual](index.md)
