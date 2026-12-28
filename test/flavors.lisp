;;;; test/flavors.lisp -- defining flavors, instances and slots.

;;;; Copyright (c) 2026, the FMCS Authors.  MIT License; see LICENSE.

(in-package #:fmcs/test)

(deftest instances-get-values-and-defaults
    (:suite flavors :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "a slot holds the value given for it, else its default, else NIL")
  (with-factors ((given (subset-of '(:x :y :name :label)))
                 (value (integers -1000 1000)))
    (let ((instance ($send named-point :new)))
      (expect-equal '(0 0 "P" nil)
                    (mapcar (lambda (slot) (lexpr-$send instance slot '()))
                            '(:x :y :name :label))))
    (let ((instance (lexpr-$send named-point :new
                                 (loop for slot in given collect slot collect value))))
      (loop for slot in '(:x :y :name :label)
            for default in '(0 0 "P" nil)
            do (expect-equal (if (member slot given) value default)
                             ($send instance slot))))))

(deftest make-instance-forms-agree
    (:suite flavors :claim "MAKE-$INSTANCE, MAKE-WINDOW-OR-INSTANCE and :NEW make the same instance")
  (dolist (instance (list (make-$instance 'named-point :x 3 :label :l)
                          (make-window-or-instance 'named-point :x 3 :label :l)
                          ($send named-point :new :x 3 :label :l)))
    (expect-equal 'named-point (flavor-type-of instance))
    (expect-equal '(3 0 "P" :l)
                  (mapcar (lambda (slot) (symbol-value-in-$instance instance slot))
                          '(x y name label)))))

(def$flavor counting ((first (next-number)) (second (list first))) ())

(defvar *number* 0
  "What NEXT-NUMBER counts.")

(defun next-number ()
  "Count one more."
  (incf *number*))

(deftest defaults-are-evaluated-each-time
    (:suite flavors :claim "a default is evaluated for each instance that needs it, and sees earlier slots")
  (let ((*number* 0))
    (expect-equal '(1 (1)) (let ((it (make-$instance 'counting)))
                             (list ($send it :first) ($send it :second))))
    (expect-equal 2 ($send (make-$instance 'counting) :first))
    (expect-equal '(:given (:given)) (let ((it (make-$instance 'counting :first :given)))
                                       (list ($send it :first) ($send it :second))))
    (expect-equal 2 *number*)))

(deftest unknown-slots-are-errors
    (:suite flavors :claim "a slot that isn't there is an error, wherever it is named")
  (let ((instance (make-$instance 'point)))
    (expect-signals error (lexpr-$send point :new '(:z 1)))
    (expect-signals error (symbol-value-in-$instance instance 'z))
    (expect-signals error (setf (symbol-value-in-$instance instance 'z) 1))
    (expect-signals error ($send instance :z))))

(deftest slots-read-back
    (:suite flavors :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "a slot set by any of the ways to set it reads back by all of the ways to read it, and no other slot changes")
  (with-factors ((slot (one-of '(x y name label)))
                 (way (one-of '(:message :symbol-value)))
                 (value (integers -1000 1000)))
    (let* ((instance (make-$instance 'named-point :x 1 :y 2 :name 3 :label 4))
           (before (mapcar (lambda (s) (symbol-value-in-$instance instance s)) '(x y name label))))
      (expect-equal value
                    (ecase way
                      (:message (lexpr-$send instance (intern (format nil "SET-~A" slot) :keyword)
                                             (list value)))
                      (:symbol-value (setf (symbol-value-in-$instance instance slot) value))))
      (expect-equal value ($send instance (intern (symbol-name slot) :keyword)))
      (expect-equal (substitute value (1+ (position slot '(x y name label))) before)
                    (mapcar (lambda (s) (symbol-value-in-$instance instance s))
                            '(x y name label))))))

(deftest flavor-predicates
    (:suite flavors :claim "the predicates tell flavors, instances and other objects apart")
  (let ((instance (make-$instance 'named-point)))
    (expect (flavorp 'point))
    (expect (not (flavorp '*number*)))
    (expect (not (flavorp 'no-such-flavor)))
    (progv '(an-instance) (list instance)
      (expect (not (flavorp 'an-instance))))
    (expect-signals type-error (flavorp point))
    (expect (flavor-instancep instance))
    (expect (flavor-instancep point))
    (expect (not (flavor-instancep 3)))
    (expect (flavor-typep instance 'named-point))
    (expect (flavor-typep instance 'point))
    (expect (not (flavor-typep (make-$instance 'point) 'named-point)))
    (expect (not (flavor-typep instance 'no-such-flavor)))
    (expect (flavor-typep 3 'integer))
    (expect (not (flavor-typep 3 'symbol)))
    (expect (not (flavor-typep 3 'point)))
    (expect-equal 'named-point (flavor-type-of instance))
    (expect-equal (type-of "a string") (flavor-type-of "a string"))
    (expect-equal '(x y name label) (get-flavor-instance-slots instance))))

;;; Precedence and inheritance of slots, against an oracle.  A drawn
;;; hierarchy is made of flavors that only the kernel knows, which need no
;;; compiler, so that a trial is cheap on every Lisp.

(defun make-hierarchy (count)
  "A generator of COUNT flavor specifications (NAME SUPERS SLOTS), where a
flavor inherits from some of those before it and has some of six slots."
  (make-generator
   (lambda (prng)
     (loop for i below count
           collect (list i
                         (loop for j from (1- i) downto 0
                               when (zerop (prng-below prng 2)) collect j)
                         (loop for slot in '(a b c d e f)
                               for choice = (prng-below prng 4)
                               when (= choice 0) collect slot
                                 when (= choice 1) collect (list slot (list i slot))))))
   "a hierarchy of flavors"))

(defun build-hierarchy (specifications)
  "The flavors of SPECIFICATIONS, in order, as the kernel makes them before
it compiles anything."
  (let ((made '()))
    (loop for (name supers slots) in specifications
          do (push (cons name
                         (funcall (fmcs::mcs-slot-value fmcs::flavor-class
                                                        (fmcs::index-of-basicnew-fn))
                                  fmcs::flavor-class
                                  :name name
                                  :supers (or (mapcar (lambda (super) (cdr (assoc super made)))
                                                      supers)
                                              (list fmcs::standard-object))
                                  :own-slots slots))
                   made))
    (mapcar #'cdr (reverse made))))

(defun expected-precedence (name specifications)
  "The precedence of flavor NAME by the definition: itself, then its
superclasses' lists one after the other, keeping the last of what repeats."
  (labels ((precedence (name)
             (keep-last (cons name (or (loop for super in (second (assoc name specifications))
                                             append (precedence super))
                                       (list 'fmcs::standard-object)))))
           (keep-last (list)
             (loop for (element . rest) on list
                   unless (member element rest) collect element)))
    (precedence name)))

(defun expected-default (slot name specifications)
  "The default of SLOT in flavor NAME, and whether it has one: its own, or
else that of the first flavor after it in its precedence that has the slot at
all, own or inherited.  So an inherited default can win over one that a
flavor further down the precedence gives itself."
  (let ((entry (find slot (third (assoc name specifications))
                     :key (lambda (s) (if (consp s) (first s) s)))))
    (if entry
        (values (if (consp entry) (second entry) nil) t)
        (loop for other in (rest (expected-precedence name specifications))
              do (multiple-value-bind (default found)
                     (expected-default slot other specifications)
                   (when found (return (values default t))))))))

(deftest precedence-agrees-with-its-definition
    (:suite flavors :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "a flavor's precedence list, slots and defaults are those that its definition gives, in any hierarchy")
  (with-factors ((specifications (make-hierarchy 6)))
    (loop for flavor in (build-hierarchy specifications)
          for (name) in specifications
          for precedence = (expected-precedence name specifications)
          do (expect-equal precedence
                           (mapcar (lambda (c) (fmcs::slot-value c 'fmcs::name))
                                   (fmcs::slot-value flavor 'fmcs::cplist)))
             (let ((slots (fmcs::slot-value flavor 'fmcs::all-slots)))
               (expect-equal 'fmcs::isit (first slots))
               (expect-equal (length slots) (length (remove-duplicates slots)))
               (expect-equal (sort (remove-duplicates
                                    (loop for name in precedence
                                          append (mapcar (lambda (s) (if (consp s) (first s) s))
                                                         (third (assoc name specifications)))))
                                   #'string<)
                             (sort (copy-list (rest slots)) #'string<))
               (loop for (slot default) in (fmcs::slot-value flavor 'fmcs::all-slot-defaults)
                     do (expect-equal (expected-default slot name specifications)
                                      default))))))

(deftest flavors-describe-themselves
    (:suite flavors :claim "a flavor answers what it is made of")
  (expect-equal 'named-point ($send named-point :name))
  (expect-equal '(point) (flavor-names ($send named-point :supers)))
  (expect-equal '(named-point point fmcs::standard-object)
                (flavor-names ($send named-point :cplist)))
  (expect-equal '(fmcs::isit x y name label) ($send named-point :all-slots))
  (expect-equal '((name "P") label) ($send named-point :own-slots))
  (expect (member named-point ($send point :subclasses)))
  (expect-equal '(bottom left right top fmcs::standard-object)
                (flavor-names ($send bottom :cplist))))

;;; Mixins

(def$flavor painted () () :unknown (:some-other-option 1) (:required-instance-variables color))
(def$flavor door ((color :red)) (painted))

(def$method (painted :paint) ()
  (list :in color))

(deftest required-instance-variables
    (:suite flavors :claim "a mixin's methods can name a slot that only the flavors using it have")
  (expect-equal '(:in :red) ($send (make-$instance 'door) :paint))
  (expect-signals error ($send (make-$instance 'painted) :paint)))

(def$frame frame ((slot 5)) (point))

(deftest frames-are-flavors
    (:suite flavors :claim "DEF$FRAME defines a flavor")
  (expect (flavorp 'frame))
  (expect-equal '(0 0 5) (let ((it (make-$instance 'frame)))
                           (list ($send it :x) ($send it :y) ($send it :slot)))))

;;; More slots than FMCS makes accessors for in advance, which is 64

(defparameter *many-slots* (loop for i below 100 collect (intern (format nil "S~D" i) '#:fmcs/test))
  "The names of a hundred slots.")

(deftest many-slots
    (:suite flavors :claim "a flavor can have more slots than the 64 accessors made in advance")
  (eval `(def$flavor wide ,*many-slots* ()))
  (let ((instance (make-$instance 'wide)))
    (loop for slot in *many-slots*
          for i from 0
          do ($send instance (intern (format nil "SET-~A" slot) :keyword) i))
    (expect-equal (loop for i below 100 collect i)
                  (loop for slot in *many-slots*
                        collect ($send instance (intern (symbol-name slot) :keyword))))))

;;; Redefinition.  Each test defines its own flavors, by EVAL, which is how
;;; a redefinition happens in a session.

(defun define (&rest forms)
  "Evaluate FORMS, as typed in a session."
  (let ((*package* (find-package '#:fmcs/test)))
    (mapc #'eval forms)))

(deftest redefinition-keeps-the-flavor
    (:suite flavors :claim "redefining a flavor keeps its identity and methods, and gives its subclasses its new slots")
  (define '(def$flavor base ((a 1)) ())
    '(def$method (base :double) () (* 2 a))
    '(def$flavor derived ((b 2)) (base)))
  (let ((base (flavor 'base)) (derived (flavor 'derived)))
    (define '(def$flavor base ((a 10) (c 30)) ()))
    (expect (eq base (flavor 'base)))
    (expect (eq derived (flavor 'derived)))
    (expect-equal 20 ($send (make-$instance 'base) :double))
    (expect-equal '(10 30 2) (let ((it (make-$instance 'derived)))
                               (list ($send it :a) ($send it :c) ($send it :b))))
    (expect-equal (list derived) ($send base :subclasses))))

(deftest redefinition-moves-a-flavor
    (:suite flavors :claim "a flavor redefined with other superclasses leaves the old ones' subclasses")
  (define '(def$flavor old-parent () ()) '(def$flavor new-parent () ())
    '(def$flavor child () (old-parent)))
  (define '(def$flavor child () (new-parent)))
  (expect-equal '() ($send (flavor 'old-parent) :subclasses))
  (expect-equal '(child) (flavor-names ($send (flavor 'new-parent) :subclasses)))
  (expect-equal '(child new-parent fmcs::standard-object)
                (flavor-names ($send (flavor 'child) :cplist))))

(deftest redefinition-warns-on-request
    (:suite flavors :claim "redefining warns for the flavor and each subclass when *REDEFINE-WARNINGS* is true, and not otherwise")
  (define '(def$flavor watched ((a 1)) ()) '(def$flavor watched-child () (watched)))
  (flet ((warnings ()
           (let ((count 0))
             (handler-bind ((warning (lambda (warning)
                                       (when (search "redefined" (princ-to-string warning))
                                         (incf count))
                                       (muffle-warning warning))))
               (define '(def$flavor watched ((a 1)) ())))
             count)))
    (expect-equal 0 (warnings))
    (let ((*redefine-warnings* t))
      (expect-equal 2 (warnings)))))

(defvar *log* '()
  "What the methods of the tests of redefinition did, last first.")

(deftest redefinition-forgets-old-superclasses
    (:suite flavors :claim "after a redefinition with another superclass, messages sent before no longer run the old one's methods")
  (define '(def$flavor first-parent () ()) '(def$flavor second-parent () ())
    '(def$method (first-parent :after :work) () (push :first *log*))
    '(def$method (second-parent :after :work) () (push :second *log*))
    '(def$method (first-parent :only) () :first)
    '(def$flavor moved () (first-parent)) '(def$flavor below-moved () (moved))
    '(def$method (moved :work) () (push :moved *log*)))
  (flet ((runs (name)
           (let ((*log* '()))
             ($send ($send (flavor name) :new) :work)
             (reverse *log*))))
    (expect-equal '((:moved :first) (:moved :first)) (mapcar #'runs '(moved below-moved)))
    (expect-equal :first ($send ($send (flavor 'moved) :new) :only))
    (define '(def$flavor moved () (second-parent)))
    (expect-equal '((:moved :second) (:moved :second)) (mapcar #'runs '(moved below-moved)))
    (expect-signals error ($send ($send (flavor 'moved) :new) :only))))

(deftest redefinition-and-slot-messages
    (:suite flavors :claim "a redefinition keeps the demons on a slot's messages, and drops the messages of a slot that is gone")
  (define '(def$flavor changed ((gone 1) (kept 2)) ())
    '(def$method (changed :before :set-kept) (value) (push value *log*))
    '(def$method (changed :gone-twice) () :a-method))
  (define '(def$flavor changed ((kept 20) (more 30)) ()))
  (let ((it ($send (flavor 'changed) :new)) (*log* '()))
    (expect-equal '(20 30) (list ($send it :kept) ($send it :more)))
    ($send it :set-kept 5)
    (expect-equal '(5 (5)) (list ($send it :kept) *log*))
    (expect-equal :a-method ($send it :gone-twice))
    (expect-signals error ($send it :gone))
    (expect-signals error ($send it :set-gone 1))
    (expect-equal 30 ($send it :more))))
