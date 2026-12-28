;;;; test/methods.lisp -- methods, their combination, and the code in their bodies.

;;;; Copyright (c) 2026, the FMCS Authors.  MIT License; see LICENSE.

(in-package #:fmcs/test)

;;; Method combination, against an oracle.  Each flavor of the diamond has a
;;; method of each qualifier for the message :EVERY.  A trial picks some of
;;; the sixteen, makes them the methods of a new message, sends it, and
;;; compares what ran with what the definition of method combination says.

(defvar *events* '()
  "What the methods of a trial did, last first.")

(defvar *stops* '()
  "The methods (QUALIFIER FLAVOR) that don't continue to the next one.")

(defun note (qualifier flavor argument)
  "Record that the method of QUALIFIER and FLAVOR ran with ARGUMENT, and
return true when it should continue."
  (push (list qualifier flavor argument) *events*)
  (not (member (list qualifier flavor) *stops* :test #'equal)))

(macrolet ((methods-of (&rest flavors)
             `(progn
                ,@(loop for flavor in flavors
                        collect `(def$method (,flavor :around :every) (n)
                                   (if (note :around ',flavor n)
                                       (list :around ',flavor (continue-whopper (1+ n)))
                                       (list :stopped ',flavor)))
                        collect `(def$method (,flavor :before :every) (n)
                                   (note :before ',flavor n))
                        collect `(def$method (,flavor :every) (n)
                                   (if (note :primary ',flavor n)
                                       (list :primary ',flavor (continue-whopper))
                                       (list :primary ',flavor n)))
                        collect `(def$method (,flavor :after :every) (n)
                                   (note :after ',flavor n))))))
  (methods-of bottom left right top))

(defparameter *all-methods*
  (loop for flavor in *diamond*
        append (loop for qualifier in '(:around :before :primary :after)
                     collect (list qualifier flavor)))
  "The sixteen methods for :EVERY, as (QUALIFIER FLAVOR).")

(defun precedence (name)
  "The flavors of the diamond that flavor NAME inherits from, itself first."
  (if (eq name 'bottom)
      *diamond*
      (remove-duplicates (list name 'top))))

(defun give-methods (selector methods)
  "Make METHODS, which are for :EVERY, the methods of the message SELECTOR."
  (dolist (name *diamond*)
    (let ((table (fmcs::mcs-slot-value (flavor name) (fmcs::index-of-methods)))
          (own (loop for (qualifier flavor) in methods
                     when (eq flavor name) collect qualifier)))
      (when own
        (setf (gethash selector table)
              (fmcs::make-method-entry
               :type 'fmcs::standard
               :methods-list (remove-if-not (lambda (method) (member (first method) own))
                                            (fmcs::method-entry-methods-list
                                             (gethash :every table)))))))))

(defun expected-run (receiver methods stops argument)
  "What sending a message with METHODS to an instance of RECEIVER does by the
definition: its events in order, and its result or :ERROR."
  (let ((events '()) (n argument))
    (labels ((flavors-with (qualifier)
               (remove-if-not (lambda (flavor)
                                (member (list qualifier flavor) methods :test #'equal))
                              (precedence receiver)))
             (event (qualifier flavor)
               (push (list qualifier flavor n) events)
               (not (member (list qualifier flavor) stops :test #'equal)))
             (primary (flavors)
               (let ((flavor (first flavors)))
                 (cond ((null flavors) (finish :error))
                       ((event :primary flavor)
                        (list :primary flavor (primary (rest flavors))))
                       (t (list :primary flavor n)))))
             (around (flavors)
               (let ((flavor (first flavors)))
                 (cond ((null flavors)
                        (dolist (flavor (flavors-with :before)) (event :before flavor))
                        (prog1 (primary (flavors-with :primary))
                          (dolist (flavor (reverse (flavors-with :after)))
                            (event :after flavor))))
                       ((event :around flavor)
                        (incf n)
                        (list :around flavor (around (rest flavors))))
                       (t (list :stopped flavor)))))
             (finish (result)
               (return-from expected-run (values (reverse events) result))))
      (finish (if (flavors-with :primary)
                  (around (flavors-with :around))
                  :error)))))

(deftest methods-combine-by-definition
    (:suite methods :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "any set of methods in any flavors runs in the defined order with the defined arguments and result")
  (with-factors ((methods (subset-of *all-methods*))
                 (stops (subset-of *all-methods*))
                 (receiver (one-of *diamond*))
                 (argument (integers -100 100)))
    (let ((selector (gensym "MESSAGE"))
          (*stops* stops))
      (give-methods selector methods)
      (multiple-value-bind (events result) (expected-run receiver methods stops argument)
        ;; The second send uses the combination that the first one saved.
        (loop repeat 2
              do (let ((*events* '()))
                   (expect-equal result
                                 (handler-case ($send ($send (flavor receiver) :new)
                                                      selector argument)
                                   (error () :error)))
                   (expect-equal events (reverse *events*))))))))

(deftest new-methods-take-effect
    (:suite methods :claim "a method defined after a message was sent takes effect in its flavor and those below")
  (define '(def$flavor upper () ()) '(def$flavor lower () (upper))
    '(def$method (upper :work) () (list 1)))
  (let ((lower ($send (flavor 'lower) :new)) (upper ($send (flavor 'upper) :new)))
    (expect-equal '((1) (1)) (list ($send lower :work) ($send upper :work)))
    (define '(def$method (upper :work) () (list 2)))
    (expect-equal '((2) (2)) (list ($send lower :work) ($send upper :work)))
    (define '(defwhopper (lower :work) () (cons :wrapped (continue-whopper))))
    (expect-equal '((:wrapped 2) (2)) (list ($send lower :work) ($send upper :work)))
    (define '(def$method (lower :work) () (cons :own (continue-whopper))))
    (expect-equal '((:wrapped :own 2) (2)) (list ($send lower :work) ($send upper :work)))))

(deftest combinations-are-saved
    (:suite methods :claim "the first message saves how its methods combine, unless told not to, and sending works either way")
  (give-methods 'saved *all-methods*)
  (let ((*stops* '((:primary top))) (*events* '()))
    ($send ($send left :new) 'saved 0)
    (expect (fmcs::method-entry-combined-method (fmcs::get-method-entry left 'saved))))
  (let ((fmcs::*save-combined-methods* nil))
    (give-methods 'unsaved *all-methods*)
    (let ((*stops* '((:primary top))) (*events* '()))
      (loop repeat 2
            do (expect-equal '(:around left (:around top (:primary left (:primary top 2))))
                             ($send ($send left :new) 'unsaved 0)))
      (expect (null (fmcs::method-entry-combined-method
                     (fmcs::get-method-entry left 'unsaved)))))))

(deftest values-of-a-message
    (:suite methods :claim "a lone primary method returns all its values; with a demon, only the first")
  (define '(def$flavor many () ()) '(def$method (many :three) () (values 1 2 3)))
  (let ((it ($send (flavor 'many) :new)))
    (expect-equal '(1 2 3) (multiple-value-list ($send it :three)))
    (define '(def$method (many :before :three) ()))
    (expect-equal '(1) (multiple-value-list ($send it :three)))))

(deftest definitions-return-a-description
    (:suite methods :claim "a method's definition returns a string that names the method")
  (define '(def$flavor described () ()))
  (flet ((result (form)
           (let ((*package* (find-package '#:fmcs/test)) (*print-case* :upcase))
             (eval form))))
    (expect-equal ":WORK of DESCRIBED" (result '(def$method (described :work) ())))
    (expect-equal ":PRIMARY :WORK of DESCRIBED"
                  (result '(def$method (described :primary :work) ())))
    (expect-equal ":AFTER :WORK of DESCRIBED"
                  (result '(def$behavior (described :after :work) ())))
    (expect-equal ":AROUND :WORK of DESCRIBED"
                  (result '(defwhopper (described :work) () nil)))))

;;; Method bodies

(def$method (named-point :read) ()
  "Slots by name, by $SLOT, by message, and names that aren't slots."
  (list x ($slot 'y) ($send self :name) 'x '(x y) (let ((z 1)) z)))

(def$method (named-point :write) (value)
  (setf x value
        ($slot 'y) (list x x))
  ($send self :set-name :new)
  (push value label)
  (list x y name label))

(def$method (named-point :arguments) (a &optional (b ($slot 'x)) &rest more &key c (d 4))
  (list a b c d more))

(def$method (named-point :nested) (list)
  (flet ((add (n) (+ n x)))
    (mapcar (lambda (n) (list (add n) (funcall (lambda () ($send self :x)))))
            list)))

(deftest slots-in-method-bodies
    (:suite methods :claim "a slot's name in a method body reads and sets the slot, except where quoted")
  (let ((it (make-$instance 'named-point :x 1 :y 2)))
    (expect-equal '(1 2 "P" x (x y) 1) ($send it :read))
    (expect-equal '(5 (5 5) :new (5)) ($send it :write 5))
    (expect-equal '((6 5) (7 5)) ($send it :nested '(1 2)))))

(deftest lambda-lists-of-methods
    (:suite methods :claim "a method takes an ordinary lambda list, whose defaults can use $SLOT")
  (let ((it (make-$instance 'named-point :x 1)))
    (expect-equal '(0 1 nil 4 ()) ($send it :arguments 0))
    (expect-equal '(0 2 3 4 (:c 3)) ($send it :arguments 0 2 :c 3))
    (expect-signals error ($send it :move 1))))

(def$method (named-point :add) (other)
  (setf x (+ (fmcs::get-slot 'x) ($send other :x)))
  (list x (symbol-value-in-$instance other 'y)))

(deftest methods-use-other-objects
    (:suite methods :claim "a method can send messages to other objects, and read slots with the kernel's own form")
  (expect-equal '(4 7) ($send (make-$instance 'named-point :x 1) :add
                              (make-$instance 'point :x 3 :y 7))))

(def$behavior (point :x-is) (x)
  (and ($send self :isit)
       (= x ($slot 'x))))

(deftest behaviors-leave-names-alone
    (:suite methods :claim "in DEF$BEHAVIOR a parameter can have a slot's name")
  (expect ($send (make-$instance 'point :x 3) :x-is 3))
  (expect (not ($send (make-$instance 'point :x 3) :x-is 0))))

(deftest methods-find-their-self
    (:suite methods :claim "SELF in a method is the instance that got the message")
  (let ((it (make-$instance 'point)))
    (expect (eq it ($send it :move 1 1)))
    (expect-equal 2 ($send it :sum))))

(deftest methods-of-unknown-flavors
    (:suite methods :claim "a method for a flavor that isn't defined is an unbound variable")
  (expect-signals unbound-variable
    (macroexpand-1 '(def$method (no-such-flavor :work) ()))))

(deftest methods-combine-in-advance
    (:suite methods :claim "COMPILE-$FLAVOR-$METHODS combines at load time only, and combines every message")
  (define '(def$flavor ready () (point)) '(compile-$flavor-$methods ready))
  (let ((ready (flavor 'ready)))
    (flet ((combined-p (selector)
             (let ((entry (fmcs::get-method-entry ready selector)))
               (and entry (fmcs::method-entry-combined-method entry)))))
      (expect (not (combined-p :move)))
      (define '(fmcs::combine-class-methods ready))
      (dolist (selector ($send ready :get-protocol))
        (expect (combined-p selector) (string selector)))
      (expect-equal 3 ($send ($send (make-$instance 'ready) :move 1 2) :sum)))))

;;; Backquoted forms, which each implementation reads in its own way

(def$method (named-point :backquote) (n)
  (setf label 'l)
  `(x ,x (y ,y) ,@(list x n) (,(+ x n) . ,name)
      ,(let ((inner `(,n ,label))) (reverse inner)) :end))

(def$method (named-point :backquoted-send) ()
  `(:sum ,($send self :sum) ,@($send self :nested '(1))))

(def$method (named-point :quoted-data) ()
  (list 'x '(x (y)) `(,x '(x) ,'x)))

(def$behavior (named-point :behave) (x)
  `(,x ,($slot 'x) ,@($send self :nested '(2))))

(defwhopper (named-point :backquote) (n)
  `(:whopper ,x ,@(continue-whopper n)))

(deftest backquote-in-methods
    (:suite methods :claim "a slot's name after a comma in a backquoted form reads the slot, on every implementation")
  (let ((it (make-$instance 'named-point :x 1 :y 2 :name '(3))))
    (expect-equal '(:whopper 1 x 1 (y 2) 1 4 (5 3) (l 4) :end) ($send it :backquote 4))
    (expect-equal '(:sum 3 (2 1)) ($send it :backquoted-send))
    (expect-equal '(x (x (y)) (1 '(x) x)) ($send it :quoted-data))
    (expect-equal '(7 1 (3 1)) ($send it :behave 7))))

(deftest macros-leave-their-source-alone
    (:suite methods :claim "expanding a method's definition doesn't alter the source, and expands the same twice")
  (dolist (form '((def$method (named-point :work) (n)
                    (setf x (list n ($send self :sum) '($send self y) `(,x ,@y))))
                  (def$behavior (named-point :work) (n)
                    (list n ($send self :sum) '($send self y) `(,x ,@n)))
                  (defwhopper (named-point :work) (n)
                    (list x (continue-whopper n)))))
    (let ((copy (copy-tree form)))
      (expect-equal (macroexpand-1 form) (macroexpand-1 form))
      (expect-equal copy form))))

;;; Removing methods

(deftest removing-methods
    (:suite methods :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "removing methods leaves the others combined as if the removed ones had never been defined")
  (with-factors ((methods (subset-of *all-methods*))
                 (removed (subset-of *all-methods*))
                 (stops (subset-of *all-methods*))
                 (receiver (one-of *diamond*)))
    (let ((selector (gensym "MESSAGE"))
          (left-over (set-difference methods removed :test #'equal))
          (*stops* stops)
          (*events* '())
          (instance ($send (flavor receiver) :new)))
      (give-methods selector methods)
      ;; Combine the methods in every flavor before some are removed.
      (dolist (name *diamond*)
        (handler-case ($send ($send (flavor name) :new) selector 0)
          (error () nil)))
      (loop for (qualifier name) in removed
            do (expect-equal (and (member (list qualifier name) methods :test #'equal) t)
                             (fmcs::remove-qualified-method (flavor name) qualifier selector)))
      (setf *events* '())
      (multiple-value-bind (events result) (expected-run receiver left-over stops 0)
        (expect-equal result (handler-case ($send instance selector 0)
                               (error () :error)))
        (expect-equal events (reverse *events*)))
      (expect-equal (and (find-if (lambda (method)
                                    (member (second method) (precedence receiver)))
                                  left-over)
                         t)
                    ($send instance :operation-handled-p selector)))))

(deftest undefining-methods
    (:suite methods :claim "UNDEF$METHOD removes the method it names, says so, and says nothing where there is none")
  (define '(def$flavor above () ()) '(def$flavor below () (above))
    '(def$method (above :work) () (list :above))
    '(def$method (below :work) () (cons :below (continue-whopper)))
    '(defwhopper (below :work) () (cons :around (continue-whopper))))
  (let ((it ($send (flavor 'below) :new))
        (*package* (find-package '#:fmcs/test)))
    (expect-equal '(:around :below :above) ($send it :work))
    (expect-equal ":AROUND :WORK of BELOW" (eval '(undef$method (below :around :work))))
    (expect-equal '(:below :above) ($send it :work))
    (expect-equal ":WORK of BELOW" (eval '(undef$method (below :work))))
    (expect-equal '(:above) ($send it :work))
    (expect-equal nil (eval '(undef$method (below :work))))
    (expect-equal ":PRIMARY :WORK of ABOVE" (eval '(undef$method (above :primary :work))))
    (expect (not ($send it :operation-handled-p :work)))
    (expect (not (member :work ($send it :which-operations))))
    (expect-signals error ($send it :work))))

(deftest bodies-of-one-string
    (:suite methods :claim "a string that is a method's whole body is its value, and one with forms after it is documentation")
  (define '(def$flavor strings () ())
    '(def$method (strings :value) () "value")
    '(def$method (strings :documented) () "documentation" :value)
    '(def$method (strings :both) () "documentation" "value"))
  (let ((it ($send (flavor 'strings) :new)))
    (expect-equal '("value" :value "value")
                  (list ($send it :value) ($send it :documented) ($send it :both)))))
