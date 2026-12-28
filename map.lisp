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

(defvar flavor-class nil)

;  -------------------------------------------------------------------
;   $send self is substituted by send-self
;  -------------------------------------------------------------------

(defun subst-$send-self (form)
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
  (append (mcs-slot-value class (index-of-all-slots))
          (slot-value class 'req-inst-vars)))

(defun required-instance-variables (options)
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
   (send-self :compute-cplist)
   (send-self :inherit-slots-with-defaults)
   self)

(defmethod (flavor-class :init) (&rest inits)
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
(defvar *redefine-warnings* nil)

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
  (dolist (super superclasses)
    (setf (mcs-slot-value super (index-of-subclasses))
          (remove class (mcs-slot-value super (index-of-subclasses)) :test #'eq))))

(defun redefine-subclasses (list-of-classes)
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
  (let ((new-body
         (compile-slot-references (get-all-required-slot-names (symbol-value name))
                                  (subst-$send-self (expand-quasiquotes body)))))
  `(defmethod (,name ,@type&selector) ,varlist ,@new-body)))

;;;(export 'def$behavior)
(defmacro def$behavior ((name . type&selector) varlist &rest body)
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
  "traces a method on *trace-output*"
  `(mcs-trace ,flav-name ,selector))

;;;(export 'untrace$method)
(defmacro untrace$method ((flav-name selector))
  "untraces a method"
  `(mcs-untrace ,flav-name ,selector))

;;;(export 'is-traced$method)
(defmacro is-traced$method ((flav-name selector))
  "untraces a method"
  `(mcs-is-traced ,flav-name ,selector))

;;;(export 'compile-$flavor-$methods)
(defmacro compile-$flavor-$methods (&rest flavors)
 `(eval-when (:load-toplevel)
    (combine-class-methods ,@flavors)))

;;; ------------------------------------------------------------------
;;; WHOPPER = :AROUND method combination
;;; ------------------------------------------------------------------

;;;(export 'defwhopper)
(defmacro defwhopper ((flavor-name operation) arglist &body body)
  `(def$method (,flavor-name :around ,operation) (,@arglist)
     ,@body))

;;;(export 'continue-whopper)
(defmacro continue-whopper (&rest changed-args)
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
  `(send-message ,object ,message ,@args))

;;;(export 'lexpr-$send)
(defmacro lexpr-$send (object message &rest args)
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
  (if (and (boundp object)(typep (symbol-value object) 'mcsobject))
     (send-fast (symbol-value object) :class-p)))

;;;(export 'flavor-instancep)
(defun flavor-instancep (object)
  (typep object 'mcsobject))

;;;(export 'flavor-typep)
(defun flavor-typep (object type)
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
  (if (typep object 'mcsobject)
    (mcs-slot-value (mcs-slot-value object (index-of-isit)) (index-of-name))
    (type-of object)))

;;; -------------------------------

;;;(export 'get-flavor-instance-slots)
(defun get-flavor-instance-slots (instance)
  (remove 'isit (mcs-slot-value (mcs-slot-value instance (index-of-isit))
                                (index-of-all-slots))))

;;;(export 'symbol-value-in-$instance)
(defmacro symbol-value-in-$instance (instance slot-name)
    `(slot-value ,instance ,slot-name))

;;;(export '$slot)
(defmacro $slot (slot-name)
    `(get-slot ,slot-name))

;;; ------------------------------------------------------------------
;;; Definition forms for Flavor Instances
;;; ------------------------------------------------------------------

;; (defmacro make-$instance (flavor &rest init-plist)
;;  `(send (eval ,flavor) :new ,@init-plist))

;; 3.1.89

;;;(export 'MAKE-$INSTANCE)
(defmacro MAKE-$INSTANCE (flavor &rest initializations)
  `(let ((class (symbol-value ,flavor)))
     (funcall (mcs-slot-value class (index-of-basicnew-fn))
              class ,@initializations)))

;;;(export 'make-window-or-instance)
(defmacro make-window-or-instance (flavor &rest initializations)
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
