# API Reference

The API of FMCS. Every exported symbol of the `fmcs` package has an entry
on this page, and so does every message that all flavors and instances
answer. Each entry gives:

- its **kind** (macro, function, variable or message);
- its **syntax**: lambda list or form;
- what it does and returns;
- the **conditions it signals**, where there are any;
- an **example**, run against the library.

The page's examples run in order in a fresh image, in a package that uses
`common-lisp` and `fmcs`. The values (`=>`) and the output (`;; prints:`)
shown are what they gave on SBCL 2.6.11. The package `fmcs` also has the
nicknames `flavors-metaclass-system` and `flavors`.

| Section | Entries |
|---|---|
| [Flavor Classes](#flavor-classes) | `def$flavor`, `make-$instance`, `make-window-or-instance` |
| [Flavor Metaclasses](#flavor-metaclasses) | `flavor-class`, and the messages every flavor answers |
| [Flavor Mixins](#flavor-mixins) | the `:required-instance-variables` option |
| [Demon Methods](#demon-methods) | `def$method`, `self`, `undef$method`, `compile-$flavor-$methods` |
| [Frames](#frames) | `def$frame` |
| [Behaviors](#behaviors) | `def$behavior` |
| [Traces](#traces) | `trace$method`, `untrace$method`, `is-traced$method`, `mcs-trace`, `mcs-untrace`, `mcs-is-traced` |
| [Whoppers](#whoppers) | `defwhopper`, `continue-whopper` |
| [Macros](#macros) | `$send`, `lexpr-$send`, `$slot`, `symbol-value-in-$instance` |
| [Functions](#functions) | `flavorp`, `flavor-instancep`, `flavor-typep`, `flavor-type-of`, `get-flavor-instance-slots` |
| [Special Variables](#special-variables) | `*redefine-warnings*` |
| [Messages](#messages) | what every instance answers |

---

## Flavor Classes

### def$flavor

**Kind:** macro.

**Syntax:** `(def$flavor name ({slot | (slot default)}*) (superclass*) option*)`

Defines the flavor NAME and returns it. The flavor is the value of the
variable NAME, which `def$flavor` also declares special.

- **Slots:** a slot without a default starts as `nil`. A default is a form,
  evaluated each time an instance is made without a value for that slot, and
  it can refer to slots that come before its own.
- **Superclasses:** names of flavors that are already defined, most
  important first. Without any, the flavor inherits from FMCS's
  `standard-object`, as every flavor does in the end.
- **Accessors:** for each slot, inherited ones included, instances answer
  two messages: one with the slot's name, which reads it, and one with
  `set-` in front, which sets it.
- **Options:** only [`:required-instance-variables`](#required-instance-variables)
  has an effect. Any other option is ignored, without a warning.

Where two flavors give the same slot a default, the one earlier in the
[precedence list](concepts.md#flavor-classes) wins. A flavor's inherited
slots count as its own in this. So if the list is A, B, C, where B gives the
slot a default and A only inherits one from C, then C's default wins.

Evaluating `def$flavor` again redefines the flavor in place, keeps its
methods, those for its slots' messages included, and redefines its
subclasses. A slot that is gone takes its two messages with it. Instances
made before that keep their old slots; see
[`*redefine-warnings*`](#redefine-warnings).

**Signals:** an `unbound-variable` error when a superclass isn't defined.

```lisp
(def$flavor point ((x 0) (y 0)) ())
=> #<mcs-class POINT>
(def$flavor named-point ((name "P") label) (point))
=> #<mcs-class NAMED-POINT>
($send (make-$instance 'named-point :x 3) :x)
=> 3
($send (make-$instance 'named-point) :label)
=> NIL
(def$flavor lost () (no-such-flavor))
;; signals UNBOUND-VARIABLE
```

### make-$instance

**Kind:** macro.

**Syntax:** `(make-$instance flavor {:slot value}*)`

Makes an instance of the flavor that the symbol FLAVOR names, and returns
it. FLAVOR is evaluated, so quote it. Each keyword sets the slot of that
name; the other slots get their defaults. The new instance is then sent
[`:init`](#init).

**Signals:** an error for a keyword that names no slot, and
`unbound-variable` when FLAVOR isn't defined.

```lisp
(defparameter *point* (make-$instance 'point :x 3 :y 4))
=> *POINT*
*point*
=> #<mcs-instance of POINT>
($send *point* :y)
=> 4
(make-$instance 'point :z 1)
;; signals ERROR
```

### make-window-or-instance

**Kind:** macro.

**Syntax:** `(make-window-or-instance flavor {:slot value}*)`

The same as [`make-$instance`](#make-instance), into which it expands.

```lisp
($send (make-window-or-instance 'point :x 7) :x)
=> 7
```

---

## Flavor Metaclasses

A flavor is itself an instance, of the metaclass `fmcs::flavor-class`, so it
answers messages of its own. FMCS exports no form for defining metaclasses,
and `flavor-class` isn't exported. [Basic Usage](basic-usage.md#defining-flavor-metaclasses)
shows how to extend it all the same.

### :new

**Kind:** message, to a flavor.

**Syntax:** `($send flavor :new {:slot value}*)`

Makes an instance, as `make-$instance` does. `make-$instance` doesn't send
`:new`, so a demon method on `:new` doesn't run for it.

```lisp
($send ($send point :new :x 5) :x)
=> 5
```

### :name, :supers, :cplist, :all-slots, :own-slots, :subclasses

**Kind:** messages, to a flavor.

**Syntax:** `($send flavor :name)`, and so on.

The slots of a flavor: its name, its direct superclasses, its precedence
list, its instances' slots (first `isit`, which holds the flavor), the slot
specifications in its own definition, and its direct subclasses.

```lisp
($send named-point :name)
=> NAMED-POINT
($send named-point :supers)
=> (#<mcs-class POINT>)
($send named-point :cplist)
=> (#<mcs-class NAMED-POINT> #<mcs-class POINT> #<mcs-class FMCS::STANDARD-OBJECT>)
($send named-point :all-slots)
=> (FMCS::ISIT X Y NAME LABEL)
($send named-point :own-slots)
=> ((NAME "P") LABEL)
($send point :subclasses)
=> (#<mcs-class NAMED-POINT>)
```

### :get-local-protocol, :get-protocol

**Kind:** messages, to a flavor.

**Syntax:** `($send flavor :get-local-protocol)`, `($send flavor :get-protocol)`

`:get-local-protocol` returns the messages that FLAVOR itself has methods
for, its slots' accessors included. `:get-protocol` adds those it inherits.
The order isn't specified.

```lisp
(sort ($send point :get-local-protocol) #'string<)
=> (:SET-X :SET-Y :X :Y)
(member :describe ($send point :get-local-protocol))
=> NIL
(and (member :describe ($send point :get-protocol)) t)
=> T
```

### :trace-methods, :untrace-methods

**Kind:** messages, to a flavor.

**Syntax:** `($send flavor :trace-methods selector*)`, `($send flavor :untrace-methods selector*)`

Calls [`mcs-trace`](#mcs-trace-mcs-untrace-mcs-is-traced) or `mcs-untrace` on
FLAVOR for each SELECTOR.

```lisp
($send point :trace-methods :x :y)
=> FMCS::DONE
(is-traced$method (point :y))
=> T
($send point :untrace-methods :x :y)
=> FMCS::DONE
```

### Messages that build a flavor

`def$flavor` makes a flavor by sending it these messages. A metaclass can
have methods of its own for them.

| Message | What it does |
|---|---|
| `:basic-init` | Sends the next two |
| `:compute-cplist` | Computes the precedence list |
| `:inherit-slots-with-defaults` | Collects the slots and defaults, inherited ones included |
| `:init` | Sends the next four, and returns the flavor |
| `:compute-slot-accessor-fn` | Compiles the function that finds a slot by name |
| `:extend-subclasses-of-supers` | Adds the flavor to its superclasses' subclasses |
| `:compute-slot-access-methods` | Makes the slots' accessor methods |
| `:compute-basicnew-fn` | Compiles the function that makes instances |

A flavor answers slot messages for the rest of its slots too:
`:all-slot-defaults`, `:methods`, `:basicnew-fn`, `:slot-accessor-fn` and
`:req-inst-vars`. They hold FMCS's own data. Don't set any of a flavor's slots
with its `:set-` messages, because the flavor isn't rebuilt to match.

---

## Flavor Mixins

A mixin is a flavor meant to be inherited from and not instantiated. It is
defined with `def$flavor`, like any other.

### :required-instance-variables

**Kind:** option of `def$flavor`.

**Syntax:** `(:required-instance-variables slot*)`

Lets the flavor's methods refer to each SLOT by name, although the flavor
doesn't have it. The flavors that inherit from the mixin supply the slots.
Nothing checks that they do: a method that uses a missing slot signals an
error when it runs.

```lisp
(def$flavor painted () () (:required-instance-variables color))
=> #<mcs-class PAINTED>
(def$method (painted :paint) () (list :in color))
=> ":PAINT of PAINTED"
(def$flavor door ((color :red)) (painted))
=> #<mcs-class DOOR>
($send (make-$instance 'door) :paint)
=> (:IN :RED)
($send (make-$instance 'painted) :paint)
;; signals ERROR
```

---

## Demon Methods

### def$method

**Kind:** macro.

**Syntax:** `(def$method (flavor [qualifier] selector) lambda-list [[declaration* | documentation]] form*)`

**Qualifiers:** `:before`, `:primary` (the default), `:after`, `:around`

Defines what instances of FLAVOR do on receiving SELECTOR, a keyword, and
returns a string that names the method. LAMBDA-LIST is an ordinary lambda
list. In the body:

- [`self`](#self) is the instance that received the message;
- a slot's name reads the slot, and `setf` of the name sets it;
- `($send self ...)` sends the instance another message.

How the methods for one message combine:

1. `:around` methods run first, the most specific flavor's outermost. Each
   decides whether the rest runs, with
   [`continue-whopper`](#continue-whopper).
2. `:before` methods run next, the most specific flavor's first.
3. The most specific primary method runs, and its values are the result; only
   the first of them, when the message has other methods too. It can call the
   next one with `continue-whopper`.
4. `:after` methods run last, the most specific flavor's last.

What the `:before` and `:after` methods return is ignored. The documentation
string is allowed, but isn't kept. A string that is the whole body is the
method's value. Give a method at least one form: what an empty body returns
isn't specified.

FMCS replaces slot names in the body before it is compiled, without
analysing the code, except in data: names inside `quote`, and those without a
comma in a backquoted form. So there are two things to watch:

- **A parameter or local variable with a slot's name.** A parameter reads
  the slot instead of the argument, and a `let` binding doesn't compile.
- **The defaults of parameters.** LAMBDA-LIST isn't part of the body, so name
  a slot there with `($slot 'name)`.

**Signals:** `unbound-variable`, when the macro is expanded, if FLAVOR isn't
defined.

```lisp
(def$method (point :move) (dx dy)
  (setf x (+ x dx)
        y (+ y dy))
  self)
=> ":MOVE of POINT"
($send ($send *point* :move 10 20) :x)
=> 13
(def$method (named-point :before :move) (dx dy)
  (format t "~A moves by ~D, ~D~%" name dx dy))
=> ":BEFORE :MOVE of NAMED-POINT"
($send (make-$instance 'named-point) :move 1 2)
;; prints: P moves by 1, 2
=> #<mcs-instance of NAMED-POINT>
```

A message with `:before`, `:after` or `:around` methods and no primary method
signals an error:

```lisp
(def$method (point :before :spin) () (print :ready))
=> ":BEFORE :SPIN of POINT"
($send *point* :spin)
;; signals ERROR
```

### self

**Kind:** symbol, a variable in method bodies.

Bound to the instance that received the message, in `def$method`,
`def$behavior` and `defwhopper`.

```lisp
(def$method (point :sum) () (+ ($send self :x) ($send self :y)))
=> ":SUM of POINT"
($send *point* :sum)
=> 37
```

### undef$method

**Kind:** macro.

**Syntax:** `(undef$method (flavor [qualifier] selector))`

Removes the method that `def$method`, `def$behavior` or `defwhopper` defined
in FLAVOR with the same qualifier and selector, and returns the string that
they return. Returns `nil` when FLAVOR itself has no such method. Inherited
methods stay, and so do FLAVOR's methods with other qualifiers. Up to version
2.4.0 it signalled an error.

To replace a method, define it again.

```lisp
(def$method (named-point :sum) () (list :named (continue-whopper)))
=> ":SUM of NAMED-POINT"
($send (make-$instance 'named-point :x 1 :y 2) :sum)
=> (:NAMED 3)
(undef$method (named-point :sum))
=> ":SUM of NAMED-POINT"
($send (make-$instance 'named-point :x 1 :y 2) :sum)
=> 3
(undef$method (named-point :sum))
=> NIL
(def$method (point :sum) () :replaced)
=> ":SUM of POINT"
($send *point* :sum)
=> :REPLACED
```

### compile-$flavor-$methods

**Kind:** macro.

**Syntax:** `(compile-$flavor-$methods flavor*)`

Combines the methods of every message that each FLAVOR handles, ahead of
time. Without it, FMCS combines a message's methods the first time an
instance receives it, and keeps the result. It takes effect only when a
compiled file that contains it is loaded, so it belongs at the end of a
source file, after the methods. Evaluated anywhere else, it does nothing.

```lisp
(compile-$flavor-$methods point named-point)
=> NIL
```

---

## Frames

### def$frame

**Kind:** macro.

**Syntax:** `(def$frame name ({slot | (slot default)}*) (superclass*) option*)`

The same as [`def$flavor`](#defflavor), into which it expands. BABYLON's
frames are built on it.

```lisp
(def$frame person ((name nil)) ())
=> #<mcs-class PERSON>
($send (make-$instance 'person :name "Ada") :name)
=> "Ada"
```

---

## Behaviors

### def$behavior

**Kind:** macro.

**Syntax:** `(def$behavior (flavor [qualifier] selector) lambda-list [[declaration* | documentation]] form*)`

Defines a method as [`def$method`](#defmethod) does, except that slot names
in the body aren't replaced: they are ordinary variables. Read and set slots
with [`$slot`](#slot). A parameter can then have a slot's name.

```lisp
(def$behavior (point :x-is) (x) (= x ($slot 'x)))
=> ":X-IS of POINT"
($send *point* :x-is 13)
=> T
```

---

## Traces

Tracing prints each call of a message's methods to `*trace-output*`, for one
flavor. A subclass is traced separately. A traced message returns the first
of its values only.

### trace$method

**Kind:** macro.

**Syntax:** `(trace$method (flavor selector))`

Traces SELECTOR for direct instances of FLAVOR. Neither is quoted. Returns a
true value, or `nil` when FLAVOR has no method for SELECTOR. Defining or
removing a method for the message, in FLAVOR or a superclass, ends the trace.

```lisp
(trace$method (point :move))
=> FMCS::TRACED-SIMPLE-COMBINATION
($send *point* :move 1 1)
;; prints: Entering method :MOVE of class POINT
;; prints: Exiting method  :MOVE of class POINT with result: #<mcs-instance of POINT>
=> #<mcs-instance of POINT>
(trace$method (point :no-such-message))
=> NIL
```

### untrace$method

**Kind:** macro.

**Syntax:** `(untrace$method (flavor selector))`

Ends the trace.

```lisp
(untrace$method (point :move))
=> FMCS::SIMPLE-METHOD-COMBINATION
($send *point* :move 1 1)
=> #<mcs-instance of POINT>
```

### is-traced$method

**Kind:** macro.

**Syntax:** `(is-traced$method (flavor selector))`

Returns true when SELECTOR is traced for FLAVOR.

```lisp
(is-traced$method (point :move))
=> NIL
```

### mcs-trace, mcs-untrace, mcs-is-traced

**Kind:** functions.

**Syntax:** `(mcs-trace flavor selector)`, `(mcs-untrace flavor selector)`,
`(mcs-is-traced flavor selector)`

The functions behind the three macros. FLAVOR is the flavor itself, the
value of its name.

```lisp
(mcs-trace point :move)
=> FMCS::TRACED-SIMPLE-COMBINATION
(mcs-is-traced point :move)
=> T
(mcs-untrace point :move)
=> FMCS::SIMPLE-METHOD-COMBINATION
(mcs-is-traced point :move)
=> NIL
```

---

## Whoppers

### defwhopper

**Kind:** macro.

**Syntax:** `(defwhopper (flavor selector) lambda-list form*)`

Defines an `:around` method, which wraps every other method for the message.
What it returns is what the sender gets.

```lisp
(defwhopper (named-point :sum) () (list :sum (continue-whopper)))
=> ":AROUND :SUM of NAMED-POINT"
(def$method (point :sum) () (+ x y))
=> ":SUM of POINT"
($send (make-$instance 'named-point :x 1 :y 2) :sum)
=> (:SUM 3)
(trace$method (named-point :sum))
=> FMCS::TRACED-STANDARD-COMBINATION
($send (make-$instance 'named-point :x 1 :y 2) :sum)
;; prints: Entering method :SUM of class NAMED-POINT
;; prints: Executing 1 around methods
;; prints: Exiting method  :SUM of class NAMED-POINT with result: (:SUM 3)
=> (:SUM 3)
(untrace$method (named-point :sum))
=> FMCS::STANDARD-METHOD-COMBINATION
```

### continue-whopper

**Kind:** macro, for use in method bodies.

**Syntax:** `(continue-whopper argument*)`

In a whopper, runs the next whopper, or the `:before`, primary and `:after`
methods when there is none, and returns the result. In a primary method, runs
the next primary method. Without ARGUMENTs it passes on the arguments that
the method received; with any, it passes those instead of all of them.

**Signals:** an error in a primary method when there is no next one.

```lisp
(defwhopper (named-point :move) (dx dy) (continue-whopper (* 2 dx) dy))
=> ":AROUND :MOVE of NAMED-POINT"
($send ($send (make-$instance 'named-point) :move 5 5) :x)
;; prints: P moves by 10, 5
=> 10
(def$method (point :last) () (continue-whopper))
=> ":LAST of POINT"
($send *point* :last)
;; signals ERROR
```

---

## Macros

### $send

**Kind:** macro.

**Syntax:** `($send object selector argument*)`

Sends the message SELECTOR with the ARGUMENTs to OBJECT, and returns what its
method returns. All are evaluated. When OBJECT has no method for SELECTOR, it
is sent [`:default-handler`](#default-handler-error-handler) instead, which
signals an error unless a flavor redefines it.

When OBJECT isn't a flavor or an instance, `$send` signals nothing and
returns a string that describes the mistake.

```lisp
($send (make-$instance 'point :x 1 :y 2) :sum)
=> 3
($send *point* :fly)
;; signals ERROR
($send 12 :sum)
=> "ERROR in SEND: SEND can't be applied on 12"
```

### lexpr-$send

**Kind:** macro.

**Syntax:** `(lexpr-$send object selector argument* argument-list)`

`$send` with the rest of the arguments in a list, as `apply` is to `funcall`.

```lisp
($send (lexpr-$send (make-$instance 'point) :move 1 '(2)) :y)
=> 2
```

### $slot

**Kind:** macro, for use in method bodies.

**Syntax:** `($slot slot-name)`

The value of a slot of `self`; can be set with `setf`. SLOT-NAME is
evaluated, so quote it.

**Signals:** an error when the instance has no such slot.

```lisp
(def$method (point :clear) () (setf ($slot 'x) 0 ($slot 'y) 0) self)
=> ":CLEAR of POINT"
($send ($send *point* :clear) :sum)
=> 0
```

### symbol-value-in-$instance

**Kind:** macro.

**Syntax:** `(symbol-value-in-$instance instance slot-name)`

The value of a slot of any instance, from outside its methods; can be set
with `setf`. No method runs. SLOT-NAME is evaluated.

**Signals:** an error when INSTANCE has no such slot.

```lisp
(symbol-value-in-$instance *point* 'x)
=> 0
(setf (symbol-value-in-$instance *point* 'x) 7)
=> 7
($send *point* :x)
=> 7
(symbol-value-in-$instance *point* 'z)
;; signals ERROR
```

---

## Functions

### flavorp

**Kind:** function.

**Syntax:** `(flavorp symbol)`

Returns `t` when SYMBOL names a flavor, and otherwise `nil`.

**Signals:** a `type-error` when SYMBOL isn't a symbol. A flavor itself isn't
one: pass its name.

```lisp
(flavorp 'point)
=> T
(flavorp '*point*)
=> NIL
(flavorp 'no-such-flavor)
=> NIL
(flavorp point)
;; signals TYPE-ERROR
```

### flavor-instancep

**Kind:** function.

**Syntax:** `(flavor-instancep object)`

Returns `t` when OBJECT is an instance of a flavor. Flavors are instances of
their metaclass, so it is true of them too.

```lisp
(flavor-instancep *point*)
=> T
(flavor-instancep point)
=> T
(flavor-instancep 3)
=> NIL
```

### flavor-typep

**Kind:** function.

**Syntax:** `(flavor-typep object type)`

For an instance, returns `t` when TYPE names its flavor or one it inherits
from. For any other object, `nil` when TYPE names a flavor, and otherwise
`(typep object type)`.

```lisp
(flavor-typep (make-$instance 'named-point) 'point)
=> T
(flavor-typep *point* 'named-point)
=> NIL
(flavor-typep 3 'integer)
=> T
(flavor-typep 3 'point)
=> NIL
```

### flavor-type-of

**Kind:** function.

**Syntax:** `(flavor-type-of object)`

The name of OBJECT's flavor, or `(type-of object)` when it isn't an instance.

```lisp
(flavor-type-of *point*)
=> POINT
(flavor-type-of point)
=> FMCS::FLAVOR-CLASS
(flavor-type-of nil)
=> NULL
```

### get-flavor-instance-slots

**Kind:** function.

**Syntax:** `(get-flavor-instance-slots instance)`

The names of INSTANCE's slots, inherited ones first.

```lisp
(get-flavor-instance-slots (make-$instance 'named-point))
=> (X Y NAME LABEL)
```

---

## Special Variables

### `*redefine-warnings*`

**Kind:** variable. **Initial value:** `nil`.

When true, evaluating `def$flavor` for a flavor that already exists warns
that its instances may no longer be valid, and warns again for each subclass
redefined with it.

The warning matters because old instances aren't updated. They get the
flavor's new methods, but keep the slots they were made with. Make them
again after a redefinition that changes the slots.

```lisp
(def$flavor box ((width 1)) ())
=> #<mcs-class BOX>
(defparameter *old-box* (make-$instance 'box))
=> *OLD-BOX*
(setf *redefine-warnings* t)
=> T
(def$flavor box ((width 1) (height 2)) ())
;; warns
=> #<mcs-class BOX>
($send (make-$instance 'box) :height)
=> 2
($send *old-box* :height)
;; signals ERROR
```

---

## Messages

Every instance answers these messages, which `standard-object` defines. Any
flavor can add demon methods to them or redefine them.

### :init

**Kind:** message, sent by FMCS.

**Syntax:** `(def$method (flavor :after :init) (&rest values) form*)`

Sent to each new instance once its slots are filled. The arguments are the
values of all its slots, in the order of `get-flavor-instance-slots`, without
keywords. The primary method does nothing, and what `:init` returns is what
`make-$instance` returns, so add an `:after` method and leave the primary one
alone.

```lisp
(def$flavor circle ((radius 1) area) ())
=> #<mcs-class CIRCLE>
(def$method (circle :after :init) (&rest values)
  (declare (ignore values))
  (setf area (* radius radius 355/113)))
=> ":AFTER :INIT of CIRCLE"
($send (make-$instance 'circle :radius 113) :area)
=> 40115
```

### :describe, :describe-short

**Kind:** messages.

**Syntax:** `($send object :describe)`, `($send object :describe-short)`

Prints OBJECT's flavor and its slots' values to `*standard-output*`, one
slot to a line or all in one list.

```lisp
($send *point* :describe-short)
;; prints: an object of class POINT with instance variable values:
;; prints: ((X 7) (Y 0))
=> NIL
```

### :which-operations, :apropos

**Kind:** messages.

**Syntax:** `($send object :which-operations)`, `($send object :apropos string)`

A list of every message that OBJECT has methods for, or of those whose name
contains STRING, in either case. The order isn't specified.

```lisp
($send *point* :apropos "mov")
=> (:MOVE)
(and (member :sum ($send *point* :which-operations)) t)
=> T
```

### :operation-handled-p, :send-if-handles

**Kind:** messages.

**Syntax:** `($send object :operation-handled-p selector)`,
`($send object :send-if-handles selector argument*)`

`:operation-handled-p` returns `t` when OBJECT has a method for SELECTOR,
with any qualifier. `:send-if-handles` sends the message if so, and otherwise
returns `nil`.

```lisp
($send *point* :operation-handled-p :sum)
=> T
($send *point* :send-if-handles :sum)
=> 7
($send *point* :send-if-handles :fly)
=> NIL
```

### :how-combined

**Kind:** message.

**Syntax:** `($send object :how-combined selector)`

Prints which flavors' methods run for SELECTOR, in the order they run.

```lisp
($send (make-$instance 'named-point) :how-combined :move)
;; prints: selector :MOVE has combination type: FMCS::STANDARD-METHOD-COMBINATION
;; prints: around methods are defined in class:
;; prints: NAMED-POINT
;; prints: before methods are defined in class:
;; prints: NAMED-POINT
;; prints: primary methods are defined in class:
;; prints: POINT
=> NIL
```

### :isit, :class-name

**Kind:** messages.

**Syntax:** `($send object :isit)`, `($send object :class-name)`

OBJECT's flavor, and the name of its flavor.

```lisp
($send *point* :isit)
=> #<mcs-class POINT>
($send *point* :class-name)
=> POINT
```

### :class-p, :metaclass-p

**Kind:** messages.

**Syntax:** `($send object :class-p)`, `($send object :metaclass-p)`

True when OBJECT is a flavor, and when it is a metaclass.

```lisp
(list ($send *point* :class-p) ($send point :class-p))
=> (NIL T)
(list ($send point :metaclass-p) ($send fmcs::flavor-class :metaclass-p))
=> (NIL T)
```

### :default-handler, :error-handler

**Kind:** messages, sent by FMCS.

**Syntax:** `(def$method (flavor :default-handler) (selector &rest arguments) form*)`,
`(def$method (flavor :error-handler) (selector) form*)`

When an instance has no method for a message, it is sent `:default-handler`
with the message and its arguments. The inherited method sends it
`:error-handler`, whose inherited method signals an error. Redefine
`:default-handler` to answer unknown messages, for example to pass them on to
another object.

```lisp
(def$flavor proxy ((target nil)) ())
=> #<mcs-class PROXY>
(def$method (proxy :default-handler) (selector &rest arguments)
  (lexpr-$send target selector arguments))
=> ":DEFAULT-HANDLER of PROXY"
($send (make-$instance 'proxy :target *point*) :sum)
=> 7
```

---

Copyright &copy; 1984&ndash;2026, the [FMCS Authors](https://github.com/thephoeron/fmcs#authors). Released under the [MIT License](https://github.com/thephoeron/fmcs/blob/main/LICENSE).

Back to the [FMCS User Manual](index.md)
