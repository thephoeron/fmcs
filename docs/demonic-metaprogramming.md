# What Is Demonic Metaprogramming?

A way to reason about programs that write or extend other programs: assume
that every choice left open will be made by an opponent, and write code that
is right whichever way it goes.

The word joins two ideas. A **demon** in Flavors is a method that runs
unasked, before or after the main one. A **demonic** choice, in the theory of
program correctness, is one that the program doesn't control and must
survive. They have separate origins. This page is about what they have in
common in FMCS: someone who writes a demon method doesn't know which flavors
it will be mixed into, so everything about the rest of the combination is, to
that method, a demonic choice.

The definitions come from the literature listed under [Sources](#sources).
Applying them to FMCS is this manual's own reading, not something that the
original authors of FMCS claimed.

Examples on this page run in order, in a package that uses `common-lisp` and
`fmcs`.

---

## Modelling software by Control Flow and Data Flow

A program can be drawn as two graphs over the same operations. In the
**control flow** graph, an edge says what can run next. In the **data flow**
graph, an edge says which value goes where.

A message has both. Its control flow is the order of its methods: whoppers,
`:before` demons, the primary method, `:after` demons. Its data flow is the
arguments, which reach every method; the slots, which any of them can read
and set; and the result, which only the primary method and the whoppers
touch. `:how-combined` prints the control flow for one receiver:

```lisp
(def$flavor account ((balance 0)) ())
=> #<mcs-class ACCOUNT>
(def$method (account :withdraw) (amount) (setf balance (- balance amount)))
=> ":WITHDRAW of ACCOUNT"
(def$flavor audited-account ((entries nil)) (account))
=> #<mcs-class AUDITED-ACCOUNT>
(def$method (audited-account :after :withdraw) (amount) (push amount entries))
=> ":AFTER :WITHDRAW of AUDITED-ACCOUNT"
($send (make-$instance 'audited-account) :how-combined :withdraw)
;; prints: selector :WITHDRAW has combination type: FMCS::DEMON-METHOD-COMBINATION
;; prints: primary methods are defined in class:
;; prints: ACCOUNT
;; prints: after methods are defined in class:
;; prints: AUDITED-ACCOUNT
=> NIL
```

## SSA-Form and Phi-Functions as Nondeterministic Choice

In **static single assignment** (SSA) form, every variable is assigned once.
Where two paths meet and each has assigned its own version, a phi-function
picks one: `y3 = phi(y1, y2)`. Which one it picks depends on the path that
control took to get there.

Look at the phi-function without the path, and all that is left is a choice:
`y3` is `y1` or `y2`, and nothing at that point says which. That is a
nondeterministic choice. An analysis that doesn't follow paths has to treat
it so, and may only conclude what is true of both.

A message sent to an unknown receiver is such a point. The value of
`($send object :withdraw 10)` comes from one of several methods, and the code
that sends the message doesn't say which.

## Angelic and Demonic Semantics of Nondeterministic Choice

What does it mean for a program with a choice in it to be correct? There are
two answers:

- **Demonic:** every way of choosing must give a right result. The choice is
  made by an opponent. This is how Dijkstra's guarded commands treat it.
- **Angelic:** some way of choosing must give a right result. The choice is
  made by a helper, who avoids failure whenever that can be done. Floyd used
  it to describe algorithms that search.

In the refinement calculus of Back and von Wright, which has both, they are
opposites. For a choice between S and T to be sure of reaching a result, a
demonic choice needs both S and T to be sure of it, and an angelic one needs
either. In Lisp, it is the difference between `every` and `some`:

```lisp
(def$flavor capped-account () (account))
=> #<mcs-class CAPPED-ACCOUNT>
(defwhopper (capped-account :withdraw) (amount)
  (if (> amount balance) :refused (continue-whopper)))
=> ":AROUND :WITHDRAW of CAPPED-ACCOUNT"
(defun never-overdrawn-p (flavor)
  "True when withdrawing 50 from 20 leaves an instance of FLAVOR at 0 or more."
  (let ((account ($send flavor :new :balance 20)))
    ($send account :withdraw 50)
    (>= ($send account :balance) 0)))
=> NEVER-OVERDRAWN-P
(some #'never-overdrawn-p (list account audited-account capped-account))
=> T
(every #'never-overdrawn-p (list account audited-account capped-account))
=> NIL
```

Read angelically, accounts are never overdrawn, because one flavor sees to
it. Read demonically, they can be, and that is the answer that matters to
whoever sends the message to an account they were handed.

## Favoring Demonic Semantics for Metaprogramming

A metaprogram, such as a macro, a mixin or a metaclass, is finished before
the program it becomes part of. Its author can't see the choices that will be
made later: which arguments, which flavors, which order. Nobody promises that
they will be kind. So the safe assumption is the demonic one, and a
metaprogram is correct when it is correct for every program it can end up in.

That gives a working rule for each kind of method:

- A **demon** should depend only on what holds in every combination: its
  arguments, its own slots, and the slots it declares as required.
- A **whopper** should be ready for the rest to signal an error, or to return
  something other than it expects.
- A **primary method** shouldn't count on any demon having run.

## Demonic Nondeterminism over Unified Control/Data Flow Graph

Put the two graphs together, and a message to an unknown receiver becomes one
node with an edge for each flavor the receiver could have. Each edge leads to
a combination, with its own control flow. The values meet again after it, in
a phi-function. Read demonically, a claim about the message holds only if it
holds along every edge.

FMCS can list the edges that exist now, because a flavor knows its
subclasses. That turns the claim into a test:

```lisp
(defun all-flavors-below (flavor)
  "FLAVOR and every flavor that inherits from it."
  (remove-duplicates
   (cons flavor (mapcan #'all-flavors-below
                        (copy-list ($send flavor :subclasses))))))
=> ALL-FLAVORS-BELOW
(length (all-flavors-below account))
=> 3
(remove-if #'never-overdrawn-p (all-flavors-below account))
=> (#<mcs-class ACCOUNT> #<mcs-class AUDITED-ACCOUNT>)
```

The test names the edges that break the claim. To repair it for all of them,
present and future, put the guard where every edge passes:

```lisp
(defwhopper (account :withdraw) (amount)
  (if (> amount balance) :refused (continue-whopper)))
=> ":AROUND :WITHDRAW of ACCOUNT"
(remove-if #'never-overdrawn-p (all-flavors-below account))
=> NIL
```

"Future" has a limit: a flavor defined later can still have a whopper of its
own that doesn't continue, or that sets the slot itself.

## Demonic Semantics of Method Combination

Demon combination is built so that some claims do hold on every edge. In
whatever flavor a method ends up:

- no demon can change the message's result, because what demons return is
  ignored;
- a more specific flavor's demons are outside a more general one's;
- unless a whopper intervenes or an error is signaled, every demon runs.

Whoppers give up the first and the last of these, in return for control over
the rest. So a demon is the weaker tool and the safer one. Prefer it when a
feature only adds something, and use a whopper when it has to decide.

```lisp
(def$method (audited-account :before :withdraw) (amount)
  (declare (ignore amount))
  :this-value-goes-nowhere)
=> ":BEFORE :WITHDRAW of AUDITED-ACCOUNT"
($send (make-$instance 'audited-account :balance 20) :withdraw 5)
=> 15
```

## Demonic Semantics of Introspection

Asking a program about itself gives an answer about one moment and one
receiver. A flavor can be redefined or given methods afterwards, so code that
acts on the answer should still be right if it has changed.

The questions are also weaker than they look. `:operation-handled-p` says
that some method exists, of any kind. It doesn't promise that sending the
message will work:

```lisp
(def$flavor half-done () ())
=> #<mcs-class HALF-DONE>
(def$method (half-done :before :run) () nil)
=> ":BEFORE :RUN of HALF-DONE"
($send (make-$instance 'half-done) :operation-handled-p :run)
=> T
($send (make-$instance 'half-done) :run)
;; signals ERROR
```

Read demonically, a true answer from `:operation-handled-p` means "this may
work", and a caller that has to be sure must handle the error too.

## Demonic Semantics of Backquote Syntax in Macroexpansion

The standard says what a backquoted form evaluates to, and leaves open what
the reader turns it into. An implementation may read it as any form that
evaluates to an equal result ([CLHS 2.4.6](https://www.lispworks.com/documentation/HyperSpec/Body/02_df.htm)).
For a macro that looks inside its body, that is a choice made by someone
else, so a correct one has to work for every choice.

FMCS shows what happens otherwise. `def$method` replaces slot names by
walking lists. Up to version 2.4.0 it relied on a backquoted form being read
as lists. SBCL reads the parts after a comma as objects of its own, so the
walk went past them, and a slot's name there was an unbound variable.

There are two ways to answer a demonic choice, and FMCS's users have both.
Make the code independent of it, with `$slot`, which is a macro and doesn't
need the walk:

```lisp
(def$method (account :report) () `(:balance ,($slot 'balance)))
=> ":REPORT of ACCOUNT"
($send (make-$instance 'account) :report)
=> (:BALANCE 0)
```

Or take the choice away. Where the reader makes a macro call of a backquoted
form, as SBCL's does, that macro has to expand into the ordinary code that
the standard asks for. FMCS now expands such calls before it walks the body,
so a slot's name after a comma works whatever the reader chose:

```lisp
(def$method (account :brief) () `(:balance ,balance))
=> ":BRIEF of ACCOUNT"
($send (make-$instance 'account) :brief)
=> (:BALANCE 0)
```

---

## Sources

- David Moon and Daniel Weinreb,
  [Introduction to Flavors](https://softwarepreservation.computerhistory.org/LISP/rutgers/clisp/flavors.pdf),
  1985: demons (there "daemons"), whoppers and mixins.
- Edsger W. Dijkstra, "Guarded commands, nondeterminacy and formal derivation
  of programs", *Communications of the ACM* 18(8), 1975.
- Robert W. Floyd, "Nondeterministic algorithms", *Journal of the ACM* 14(4),
  1967.
- Ralph-Johan Back and Joakim von Wright, *Refinement Calculus: A Systematic
  Introduction*, Springer, 1998.
- Ron Cytron, Jeanne Ferrante, Barry K. Rosen, Mark N. Wegman and F. Kenneth
  Zadeck, "Efficiently computing static single assignment form and the control
  dependence graph", *ACM Transactions on Programming Languages and Systems*
  13(4), 1991.

---

Copyright &copy; 1984&ndash;2026, the [FMCS Authors](https://github.com/thephoeron/fmcs#authors). Released under the [MIT License](https://github.com/thephoeron/fmcs/blob/main/LICENSE).

Back to the [FMCS User Manual](index.md)
