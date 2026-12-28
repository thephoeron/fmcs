;;; -*- Mode: Lisp; Syntax: Common-Lisp; Base: 10; Package: FMCS -*-

(in-package :fmcs)

;;           Copyright  1989, 1988, 1987, 1986, 1985 and 1984    BY
;;           G M D
;;           Postfach 1240
;;           D-5205 St. Augustin
;;           FRG

;; Authors:  Harry Bretthauer, Eckehard Gross, Juergen Kopp, Juergen Walther

;;
;; Mapping to the underlying Flavor System MCS
;;

;;;(export 'self)

(defvar flavor-class nil
  "The metaclass of flavors.")

;  -------------------------------------------------------------------
;   $send self is substituted by send-self
;  -------------------------------------------------------------------

(defun subst-$send-self (form)
  "Replace ($SEND SELF ...) by (SEND-SELF ...) everywhere in FORM, which is
altered and returned."
  (cond ((atom form) form)
        ((eq (first form) '$send)
         (when (eq (second form) 'self)
           (rplaca form 'send-self)
           (rplacd form (cddr form)))
         (subst-$send-self (cdr form)))
        (t (subst-$send-self (car form))
           (subst-$send-self (cdr form))))
  form)

;  -------------------------------------------------------------------
;   Instance variables are referred to in methods like free variables
;  -------------------------------------------------------------------

(defun SUBLIS-SELECT (a_list tree &optional (test #'eql)
                             (filter #'(lambda (expr)
                                         (declare (ignore expr))
                                         t)))
  "Replace the elements of the lists in TREE that are keys in A_LIST, compared
with TEST, by their values there.  Lists for which FILTER returns NIL are left
alone, with all they hold.  TREE is altered and returned."
  (declare (list a_list))
  (cond ((atom tree) tree)
        ((funcall (the function filter) tree)
         (let ((pair (assoc (first tree) a_list :test test)))
           (cond (pair (rplaca tree (cdr pair))
                       (sublis-select a_list (cdr tree) test filter))
                 (t (sublis-select a_list (car tree) test filter)
                    (sublis-select a_list (cdr tree) test filter)))))
        (t ()))
  tree)

(defun COMPILE-SLOT-REFERENCES (slot-names lambda-body &optional (slot-access-fn 'get-slot))
  "Replace the SLOT-NAMES in LAMBDA-BODY by calls of SLOT-ACCESS-FN with the
quoted name, except in quoted data.  LAMBDA-BODY is altered and returned."
  ; (print "in compile-slot-ref.")
  (sublis-select  (mapcar #'(lambda (a_slot)
                              (cons a_slot (list slot-access-fn (list 'quote a_slot))))
                          slot-names)
                  lambda-body
                  #'eql
                  #'(lambda (x)
                      (and (listp x)
                           (not (eql (car x) slot-access-fn))
                           (not (eq (car x) 'quote))))))

;;; ------------------------------------------------------------------
;;;
;;; ------------------------------------------------------------------

(defun GET-ALL-REQUIRED-SLOT-NAMES (class)
  "The names that methods of CLASS can use for slots: those of its slots, and
those it requires of the flavors that inherit from it."
  (append (mcs-slot-value class (index-of-all-slots))
          (slot-value class 'req-inst-vars)))

(defun required-instance-variables (options)
  "The names after :REQUIRED-INSTANCE-VARIABLES in OPTIONS, the options of a
flavor."
  (dolist (option options)
    (if (and (consp option)
             (equal (car option) :required-instance-variables))
      (return (cdr option)))))

(defmetaclass flavor-class (req-inst-vars) ())

(setf (mcs-slot-value flavor-class (index-of-basicnew-fn))
      #'(lambda (isit &key (name nil) (supers nil) (own-slots nil)
                      (req-inst-vars nil))
          (send-fast
           (make-mcsobject
            :env (vector isit name supers nil nil nil own-slots
                         (make-hash-table :test #'eq)
                         nil nil nil req-inst-vars))
           :basic-init)))

(defmethod (flavor-class :basic-init) ()
  "Find the flavor's slots, which is enough to compile methods for it, and
return it."
   (send-self :compute-cplist)
   (send-self :inherit-slots-with-defaults)
   self)

(defmethod (flavor-class :init) (&rest inits)
  "Make the flavor ready for instances and return it."
  (declare (ignore inits))
  (send-self :compute-slot-accessor-fn)
  (send-self :extend-subclasses-of-supers)
  (send-self :compute-slot-access-methods)
  (send-self :compute-basicnew-fn)
  self)

;;; ------------------------------------------------------------------
;;; Definition forms for Flavors
;;; ------------------------------------------------------------------

;;;(export 'def$flavor)
(defmacro def$flavor (a_class a_list-of-instance-variables
                              a_list-of-superclasses &rest options)
  "Define the flavor A_CLASS and make it the value of its name.  Each instance
variable is NAME or (NAME DEFAULT), where DEFAULT is evaluated for each
instance.  The one option is (:REQUIRED-INSTANCE-VARIABLES NAME...), which
lets methods use names of slots that only the flavors inheriting from A_CLASS
have.  Evaluating the definition of a flavor again redefines it, with its
subclasses."
  `(progn
     (eval-when (:compile-toplevel)
       (defvar ,a_class)    ; to suppress compiler warnings
       (setq ,a_class
             (funcall (mcs-slot-value flavor-class (index-of-basicnew-fn))
                      flavor-class
                      :name ',a_class
                      :supers ,(if a_list-of-superclasses
                                 `(list ,@a_list-of-superclasses)
                                 '(list standard-object))
                      :own-slots ',a_list-of-instance-variables
                      :req-inst-vars ',(required-instance-variables options))))
     ; why this is compilable in the context of def-kb-configuration in GCLisp
     ; and the old version with let is not, the lord knows
     (eval-when (:load-toplevel)
       (defvar ,a_class)
       (setq ,a_class
             (send-fast (funcall (mcs-slot-value flavor-class (index-of-basicnew-fn))
                                 flavor-class
                                 :name ',a_class
                                 :supers ,(if a_list-of-superclasses
                                            `(list ,@a_list-of-superclasses)
                                            '(list standard-object))
                                 :own-slots ',a_list-of-instance-variables
                                 :req-inst-vars ',(required-instance-variables options))
                        :init)))
     (eval-when (:execute)
       (defvar ,a_class)    ; to suppress compiler warnings
       (let ((new-class (funcall (mcs-slot-value flavor-class (index-of-basicnew-fn))
                                 flavor-class
                                 :name ',a_class
                                 :supers ,(if a_list-of-superclasses
                                            `(list ,@a_list-of-superclasses)
                                            '(list standard-object))
                                 :own-slots ',a_list-of-instance-variables
                                 :req-inst-vars ',(required-instance-variables options))))
         (if (flavorp ',a_class)
           (redefine-class ,a_class new-class)
           (setq ,a_class (send-fast new-class :init)))))))

;;; During the development of a system, it is often necessary to change or
;;; redefine Flavors. When a Flavor is redefined, corresponding parts of the
;;; inheritance hierarchy must be adapted to the new state.

;;; This means that:
;;; - the Flavor must be removed from the subclass lists of its former
;;;   superclasses
;;; - and the former subclasses of the Flavor must be redefined.

;;; Instances of changed Flavors remain unchanged and must be recreated by the
;;; programmer. This means that program parts that create or use instances must
;;; be re-evaluated. Therefore, a corresponding warning is issued to the user!

;;;(export '*redefine-warnings*)
(defvar *redefine-warnings* nil
  "When true, redefining a flavor warns that its instances may be invalid.")

(defun slot-access-method-p (method-fn)
  "True when METHOD-FN is one that FMCS made to read or set a slot."
  (find-if #'(lambda (accessors)
               (or (eq method-fn (car accessors))
                   (eq method-fn (cdr accessors))))
           standard-accessors))

(defun adopt-methods (old-methods new-methods)
  "Add the methods that were defined for a class, in the table OLD-METHODS, to
NEW-METHODS, the table of its redefinition.  What FMCS itself had put in
OLD-METHODS stays behind, since it fits the old definition only: the methods
that access slots, and the combinations of methods."
  (maphash #'(lambda (selector old-entry)
               (dolist (method (method-entry-methods-list old-entry))
                 (if (not (slot-access-method-p (lambda-expr-of method)))
                   (let ((new-entry (or (gethash selector new-methods)
                                        (setf (gethash selector new-methods)
                                              (make-method-entry :type 'standard)))))
                     (add-qualified-method (qualifier-of method) new-entry
                                           (lambda-expr-of method))))))
           old-methods))

(defun redefine-class (old-class new-class)
  "Make OLD-CLASS the flavor that NEW-CLASS is, but keep its identity and its
methods.  Redefine its subclasses, and return it."
  (let ((old-supers (mcs-slot-value old-class (index-of-supers)))
        (old-methods (mcs-slot-value old-class (index-of-methods)))
        (old-subclasses (mcs-slot-value old-class (index-of-subclasses)))
        (new-cplist (cons old-class (rest (slot-value new-class 'cplist)))))
    (remove-subclass old-class old-supers)
    (setf (mcs-env old-class) (mcs-env new-class))
    (setf (slot-value old-class 'cplist) new-cplist)
    (send-fast old-class :init)
    (adopt-methods old-methods (mcs-slot-value old-class (index-of-methods)))
    (if *redefine-warnings*
      (warn "~&~S has been redefined. Instances may be invalid now!" old-class))
    (redefine-subclasses old-subclasses)
    old-class))

(defun remove-subclass (class superclasses)
  "Take CLASS off the lists of subclasses of SUPERCLASSES."
  (dolist (super superclasses)
    (setf (mcs-slot-value super (index-of-subclasses))
          (remove class (mcs-slot-value super (index-of-subclasses)) :test #'eq))))

(defun redefine-subclasses (list-of-classes)
  "Evaluate the definition of each flavor in LIST-OF-CLASSES again."
  (dolist (subclass list-of-classes)
    (eval
     `(def$flavor ,(slot-value subclass 'name)
        ,(slot-value subclass 'own-slots)
        ,(mapcar #'(lambda (class)
                     (slot-value class 'name))
                 (slot-value subclass 'supers))
        (:required-instance-variables ,@(slot-value subclass 'req-inst-vars))))))

;;;(export 'def$frame)
(defmacro def$frame (name instance-vars components &rest options)
  "Define a flavor for a frame of BABYLON.  The same as DEF$FLAVOR."
  `(def$flavor ,name ,instance-vars ,components ,@options))

;;; ------------------------------------------------------------------
;;; Backquoted forms in the bodies of methods
;;; ------------------------------------------------------------------

;;; The macros below look inside the body of a method.  The reader may turn a
;;; backquoted form into anything that evaluates to the right result (CLHS
;;; 2.4.6).  Some implementations read it as a call of a macro of their own,
;;; and SBCL keeps what follows a comma in objects that aren't lists, so the
;;; body is first rewritten with those calls expanded.

(defparameter *quasiquote-operator*
  (let ((form (with-standard-io-syntax (read-from-string "`(t ,t)"))))
    (if (and (consp form)
             (symbolp (first form))
             (macro-function (first form)))
      (first form)))
  "The macro that this implementation reads a backquoted form as a call of, or
NIL when it reads one as ordinary calls of functions.")

(defun expand-quasiquotes (form)
  "A copy of FORM with its backquoted forms expanded, except in quoted data."
  (cond ((atom form) form)
        ((eq (first form) 'quote) (copy-tree form))
        ((and *quasiquote-operator*
              (eq (first form) *quasiquote-operator*))
         (expand-quasiquotes (macroexpand-1 form)))
        (t (cons (expand-quasiquotes (car form))
                 (expand-quasiquotes (cdr form))))))

;;; ------------------------------------------------------------------
;;; Definition forms for Demon Methods, Behaviors, and Tracing Macros
;;; ------------------------------------------------------------------

;;;(export 'def$method)
(defmacro def$method ((name . type&selector) varlist &rest body)
  "Define the method of the flavor NAME for a message, a keyword that its
qualifier, :BEFORE, :PRIMARY, :AFTER or :AROUND, can precede.  In BODY, SELF
is the instance, and the name of a slot is the place of its value.  Return a
string that names the method."
  (let ((new-body
         (compile-slot-references (get-all-required-slot-names (symbol-value name))
                                  (subst-$send-self (expand-quasiquotes body)))))
  `(defmethod (,name ,@type&selector) ,varlist ,@new-body)))

;;;(export 'def$behavior)
(defmacro def$behavior ((name . type&selector) varlist &rest body)
  "Define a method as DEF$METHOD does, but leave the names of slots in BODY
alone: use $SLOT there."
  (let ((new-body (subst-$send-self (expand-quasiquotes body))))
    `(defmethod (,name ,@type&selector) ,varlist ,@new-body)))

;;;(export 'undef$method)
(defmacro undef$method ((name . type&selector))
  "Remove the method that DEF$METHOD, DEF$BEHAVIOR or DEFWHOPPER defined in the
flavor NAME with the same qualifier and selector.  Return a string that names
it, as they do, or NIL when there is none."
  (let ((qualifier (if (second type&selector) (first type&selector) :primary))
        (selector (if (second type&selector)
                    (second type&selector)
                    (first type&selector))))
    `(if (remove-qualified-method ,name ,qualifier ,selector)
       (format nil "~:[~S~;~S ~S~] of ~S" (second ',type&selector)
               ,@type&selector ',name))))

;;;(export 'trace$method)
(defmacro trace$method ((flav-name selector))
  "Print each call of the message SELECTOR on direct instances of the flavor
FLAV-NAME to *TRACE-OUTPUT*.  Return true, or NIL when there is no method."
  `(mcs-trace ,flav-name ,selector))

;;;(export 'untrace$method)
(defmacro untrace$method ((flav-name selector))
  "End the trace of the message SELECTOR on the flavor FLAV-NAME."
  `(mcs-untrace ,flav-name ,selector))

;;;(export 'is-traced$method)
(defmacro is-traced$method ((flav-name selector))
  "True when the message SELECTOR is traced on the flavor FLAV-NAME."
  `(mcs-is-traced ,flav-name ,selector))

;;;(export 'compile-$flavor-$methods)
(defmacro compile-$flavor-$methods (&rest flavors)
  "When the compiled file is loaded, combine the methods for every message of
FLAVORS, rather than each at its first use.  Does nothing elsewhere."
 `(eval-when (:load-toplevel)
    (combine-class-methods ,@flavors)))

;;; ------------------------------------------------------------------
;;; WHOPPER = :AROUND method combination
;;; ------------------------------------------------------------------

;;;(export 'defwhopper)
(defmacro defwhopper ((flavor-name operation) arglist &body body)
  "Define the :AROUND method of FLAVOR-NAME for the message OPERATION.  It
runs in place of the other methods, which it can call with CONTINUE-WHOPPER."
  `(def$method (,flavor-name :around ,operation) (,@arglist)
     ,@body))

;;;(export 'continue-whopper)
(defmacro continue-whopper (&rest changed-args)
  "Run the next method, in the body of a whopper or a primary method, and
return its result.  It gets the arguments of this one, or CHANGED-ARGS if
there are any."
  (if changed-args
    `(call-next-method-fn self class-env inst-env mcs%caller mcs%next-methods
                          (list ,@changed-args))
    `(call-next-method-fn self class-env inst-env mcs%caller mcs%next-methods
                          mcs%args)))

;;; ------------------------------------------------------------------
;;; Sending messages
;;; ------------------------------------------------------------------

; (send-message (object selector &rest message)     is provided by mcs

;;;(export '$send)
(defmacro $send (object message &rest args)
  "Send MESSAGE with ARGS to OBJECT, and return what its method returns."
  `(send-message ,object ,message ,@args))

;;;(export 'lexpr-$send)
(defmacro lexpr-$send (object message &rest args)
  "Send MESSAGE to OBJECT with ARGS, the last of which is a list of further
arguments, as in APPLY."
  `(apply #'send-message ,object ,message ,@args))

;;; ------------------------------------------------------------------
;;; Functions and macros for flavors and instances
;;; ------------------------------------------------------------------

;;; the typep function of different lisp implementations behave differently
;;; in case of unknown type specifiers,
;;; it may warn you, give an error, or return nil
;;; what a horror

;;;(export 'flavorp)
(defun flavorp (object)
  "T when the symbol OBJECT is the name of a flavor, and otherwise NIL."
  (if (and (boundp object)(typep (symbol-value object) 'mcsobject))
     (send-fast (symbol-value object) :class-p)))

;;;(export 'flavor-instancep)
(defun flavor-instancep (object)
  "T when OBJECT is an instance of a flavor, or a flavor itself."
  (typep object 'mcsobject))

;;;(export 'flavor-typep)
(defun flavor-typep (object type)
  "T when OBJECT is an instance of the flavor named TYPE or of one that
inherits from it.  For other objects, the same as TYPEP, or NIL when TYPE
names a flavor."
  (if (typep object 'mcsobject)
    (if (and (boundp type)
             (member (symbol-value type)
                     (mcs-slot-value (mcs-slot-value object (index-of-isit))
                                     (index-of-cplist))
                     :test #'eq))
      t)
    (unless (flavorp type)
      (typep object type))))


;;;(export 'flavor-type-of)
(defun flavor-type-of (object)
  "The name of the flavor that OBJECT is an instance of.  For other objects,
the same as TYPE-OF."
  (if (typep object 'mcsobject)
    (mcs-slot-value (mcs-slot-value object (index-of-isit)) (index-of-name))
    (type-of object)))

;;; -------------------------------

;;;(export 'get-flavor-instance-slots)
(defun get-flavor-instance-slots (instance)
  "The names of the slots of INSTANCE, inherited ones first."
  (remove 'isit (mcs-slot-value (mcs-slot-value instance (index-of-isit))
                                (index-of-all-slots))))

;;;(export 'symbol-value-in-$instance)
(defmacro symbol-value-in-$instance (instance slot-name)
  "The place of the slot of INSTANCE that is named SLOT-NAME, which is
evaluated."
    `(slot-value ,instance ,slot-name))

;;;(export '$slot)
(defmacro $slot (slot-name)
  "The place of the slot of SELF that is named SLOT-NAME, which is evaluated,
in a method body."
    `(get-slot ,slot-name))

;;; ------------------------------------------------------------------
;;; Definition forms for Flavor Instances
;;; ------------------------------------------------------------------

;; (defmacro make-$instance (flavor &rest init-plist)
;;  `(send (eval ,flavor) :new ,@init-plist))

;; 3.1.89

;;;(export 'MAKE-$INSTANCE)
(defmacro MAKE-$INSTANCE (flavor &rest initializations)
  "Make an instance of FLAVOR, which is evaluated to a name.  INITIALIZATIONS
are the keywords of its slots, each with a value."
  `(let ((class (symbol-value ,flavor)))
     (funcall (mcs-slot-value class (index-of-basicnew-fn))
              class ,@initializations)))

;;;(export 'make-window-or-instance)
(defmacro make-window-or-instance (flavor &rest initializations)
  "The same as MAKE-$INSTANCE."
  `(MAKE-$INSTANCE ,flavor ,@initializations))


;;; -------------------------------------------------------------------
;;; Demon Methods for all Flavor Instances
;;; -------------------------------------------------------------------

;;; are defined in the file `util.lisp` for FMCS STANDARD-OBJECT

;  :describe
;  :which-operations
;  :apropos
;  :operation-handled-p
;  :send-if-handles
;  :how-combined

;; eof
