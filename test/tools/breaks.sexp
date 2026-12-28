;;; The faults for deliberate-breaks.lisp: (DESCRIPTION FILE OLD NEW . TESTS).
(("a 28th symbol is exported" "package.lisp" "#:mcs-is-traced" "#:mcs-is-traced #:extra"
  "EXPORTS-ARE-THE-PUBLISHED-API")
 ("a function is a macro" "map.lisp" "(defun flavor-instancep (object)
  \"T when OBJECT is an instance of a flavor, or a flavor itself.\"
  (typep object 'mcsobject))" "(defmacro flavor-instancep (object)
  \"T when OBJECT is an instance of a flavor, or a flavor itself.\"
  `(typep ,object 'mcsobject))" "EXPORTS-ARE-DEFINED")
 ("the feature isn't announced" "fmcs.lisp" "(pushnew :fmcs *features*)" ""
  "LOADING-ANNOUNCES-FMCS")
 ("$SLOT has no docstring" "map.lisp" "\"The place of the slot of SELF that is named SLOT-NAME, which is evaluated,
in a method body.\"" "" "EVERYTHING-IS-DOCUMENTED")
 ;; Flavors
 ("keywords for slots are ignored" "methods.lisp"
  "`(lambda (isit &key ,@keys+defaults)" "`(lambda (isit &key &allow-other-keys &aux ,@keys+defaults)"
  "INSTANCES-GET-VALUES-AND-DEFAULTS" "MAKE-INSTANCE-FORMS-AGREE"
  "UNKNOWN-SLOTS-ARE-ERRORS" "INSTANCE-MAKERS-WITH-CHOSEN-KEYS" "KERNEL-CLASSES")
 ("defaults are evaluated once" "methods.lisp"
  "`(lambda (isit &key ,@keys+defaults)"
  "`(lambda (isit &key ,@(mapcar #'(lambda (pair) (list (first pair) `(load-time-value (ignore-errors ,(second pair))))) keys+defaults))"
  "DEFAULTS-ARE-EVALUATED-EACH-TIME")
 ("setting a slot sets the next one" "core.lisp"
  "(setf (svref inst-env ,index) value)" "(setf (svref inst-env (min (1+ ,index) (1- (length inst-env)))) value)"
  "SLOTS-READ-BACK")
 ("TYPE-OF is used for instances" "map.lisp"
  "(mcs-slot-value (mcs-slot-value object (index-of-isit)) (index-of-name))
    (type-of object)" "(type-of object) (type-of object)"
  "FLAVOR-PREDICATES" "MAKE-INSTANCE-FORMS-AGREE")
 ("FLAVOR-TYPEP looks at the flavor alone" "map.lisp"
  "                     (mcs-slot-value (mcs-slot-value object (index-of-isit))
                                     (index-of-cplist))"
  "                     (list (mcs-slot-value object (index-of-isit)))"
  "FLAVOR-PREDICATES")
 ("a repeated class keeps its first place" "methods.lisp"
  "(remove-duplicates (cons self result)
                             :test #'eq)" "(remove-duplicates (cons self result)
                             :test #'eq :from-end t)"
  "PRECEDENCE-AGREES-WITH-ITS-DEFINITION" "FLAVORS-DESCRIBE-THEMSELVES"
  "METHODS-COMBINE-BY-DEFINITION")
 ("the last default wins" "methods.lisp" ":key #'car :from-end t" ":key #'car"
  "PRECEDENCE-AGREES-WITH-ITS-DEFINITION")
 ("a flavor isn't added to the subclasses of its superclasses" "methods.lisp"
  "(cons self (mcs-slot-value super (index-of-subclasses)))" "(mcs-slot-value super (index-of-subclasses))"
  "FLAVORS-DESCRIBE-THEMSELVES" "REDEFINITION-MOVES-A-FLAVOR" "REDEFINITION-KEEPS-THE-FLAVOR"
  "NEW-METHODS-TAKE-EFFECT")
 ("required instance variables are ignored" "map.lisp"
  "(append (mcs-slot-value class (index-of-all-slots))
          (slot-value class 'req-inst-vars))" "(mcs-slot-value class (index-of-all-slots))"
  "REQUIRED-INSTANCE-VARIABLES")
 ("DEF$FRAME drops the slots" "map.lisp" "`(def$flavor ,name ,instance-vars ,components ,@options)"
  "`(def$flavor ,name () ,components ,@options ,@(and nil instance-vars))"
  "FRAMES-ARE-FLAVORS")
 ("more accessors than the 64 are off by one" "core.lisp" "(cons (gen-get-slot-closure i)" "(cons (gen-get-slot-closure (1- i))"
  "MANY-SLOTS")
 ("subclasses aren't redefined" "map.lisp" "(redefine-subclasses old-subclasses)" ""
  "REDEFINITION-KEEPS-THE-FLAVOR" "REDEFINITION-WARNS-ON-REQUEST"
  "REDEFINITION-FORGETS-OLD-SUPERCLASSES")
 ("a redefined flavor stays a subclass of its old superclasses" "map.lisp"
  "(remove-subclass old-class old-supers)" "" "REDEFINITION-MOVES-A-FLAVOR")
 ("a redefinition always warns" "map.lisp" "(if *redefine-warnings*
      (warn" "(if (or *redefine-warnings* t)
      (warn" "REDEFINITION-WARNS-ON-REQUEST")
 ("a redefined flavor keeps the old entries, as in 2.4.0" "map.lisp"
  "(adopt-methods old-methods (mcs-slot-value old-class (index-of-methods)))"
  "(let ((new-methods (mcs-slot-value old-class (index-of-methods))))
      (maphash #'(lambda (key value)
                 (if (not (gethash key new-methods))
                   (setf (gethash key new-methods) value)))
             old-methods))"
  "REDEFINITION-FORGETS-OLD-SUPERCLASSES" "REDEFINITION-AND-SLOT-MESSAGES")
 ;; The kernel
 ("GET-CLASS-SLOT reads the supers as the name" "core.lisp"
  "(name `(svref class-env (index-of-name)))" "(name `(svref class-env (index-of-supers)))"
  "SLOTS-OF-THE-CLASS" "DESCRIPTIONS")
 ("chosen keys are ignored" "methods.lisp" "(when keys
      (setq key-list keys)" "(when (and keys nil)
      (setq key-list keys)" "INSTANCE-MAKERS-WITH-CHOSEN-KEYS")
 ("SET-SLOT-VALUE sets nothing" "core.lisp" "    (setf (svref object-env
                 (funcall (svref (mcs-env (svref object-env (index-of-isit)))
                                 (index-of-slot-accessor-fn))
                          slot))
          value)" "    (progn (svref object-env
                 (funcall (svref (mcs-env (svref object-env (index-of-isit)))
                                 (index-of-slot-accessor-fn))
                          slot))
          value)")
 ("a metaclass inherits from STANDARD-OBJECT only" "core.lisp" "'(list standard-class))" "'(list standard-object))")
 ("CALL-NEXT-METHOD forgets the arguments" "core.lisp"
  "`(call-next-method-fn self class-env inst-env mcs%caller mcs%next-methods mcs%args)))"
  "`(call-next-method-fn self class-env inst-env mcs%caller mcs%next-methods nil)))"
  "KERNEL-CLASSES")
 ("the kernel's :NEW ignores its values" "root.lisp" "(apply (mcs-get-slot inst-env (index-of-basicnew-fn))
         self inits)" "(progn inits (funcall (mcs-get-slot inst-env (index-of-basicnew-fn)) self))"
  "INSTANCES-GET-VALUES-AND-DEFAULTS" "UNKNOWN-SLOTS-ARE-ERRORS")
 (":METACLASS-P is true of every class" "methods.lisp"
  "           (member standard-class (mcs-get-slot inst-env (index-of-cplist))
                   :test #'eq))" "           t)"
  "METACLASSES" "IDENTITY-MESSAGES")
 ("STANDARD-CLASS isn't above itself" "root.lisp"
  "(setf (slot-value standard-class 'cplist) (list standard-class standard-object))"
  "(setf (slot-value standard-class 'cplist) (list standard-class standard-object standard-object))"
  "ROOTS")
 ("a missing :DEFAULT-HANDLER loops" "core.lisp" "(if (eq selector :default-handler)" "(if (eq selector :no-such-message)")
 ("without a :DEFAULT-HANDLER the error names no message" "core.lisp"
  "(mcs-get-slot class-env (index-of-name)) (first args))" "(mcs-get-slot class-env (index-of-name)) nil)"
  "OBJECTS-WITHOUT-A-DEFAULT-HANDLER")
 ("a class prints as an instance" "core.lisp" "\"#<mcs-class ~S>\"" "\"#<mcs-instance of ~S>\""
  "PRINTED-OBJECTS" "DESCRIBING-OBJECTS" "DESCRIPTIONS")
 ("DESCRIBE-MCS leaves out the class" "core.lisp"
  "(dolist (ivar (mcs-get-slot class-env (index-of-all-slots)))
        (format stream" "(dolist (ivar (rest (mcs-get-slot class-env (index-of-all-slots))))
        (format stream" "DESCRIBING-OBJECTS")
 ("combining says nothing of a missing method" "core.lisp" "\"No Method ~S of class ~S could been combined\""
  "\"Method ~S of class ~S has been combined\"" "COMBINING-BY-HAND")
 ;; Messages
 ("LEXPR-$SEND passes the list as one argument" "map.lisp" "`(apply #'send-message ,object ,message ,@args)"
  "`(send-message ,object ,message ,@args)" "SENDING" "DEFAULT-HANDLERS")
 ("a message to a number is an error" "core.lisp" "    (format nil \"ERROR in SEND: SEND can't be applied on ~S\" self)"
  "    (error \"ERROR in SEND: SEND can't be applied on ~S\" self)" "SENDING-TO-OTHER-OBJECTS" "OBJECTS-OF-OTHER-KINDS")
 ("the error names no message" "methods.lisp" "(error \"~S can not handle this message: ~S\"
         (mcs-get-slot class-env (index-of-name)) selector)" "(progn selector (error \"~S can not handle this message\"
         (mcs-get-slot class-env (index-of-name))))" "UNKNOWN-MESSAGES")
 (":DEFAULT-HANDLER gets no arguments" "core.lisp" ":default-handler (cons selector args)" ":default-handler (list selector)"
  "DEFAULT-HANDLERS")
 (":INIT gets the values in reverse" "methods.lisp" ":init ,@key-list" ":init ,@(reverse key-list)"
  "INITIALIZATION")
 (":OPERATION-HANDLED-P looks at the flavor alone" "methods.lisp"
  "(defmethod (standard-object :operation-handled-p) (operation)
  \"T when the instance has a method of any qualifier for the message
OPERATION.\"
  (let ((opened (mcs-get-slot class-env (index-of-cplist))))"
  "(defmethod (standard-object :operation-handled-p) (operation)
  \"T when the instance has a method of any qualifier for the message
OPERATION.\"
  (let ((opened (list (first (mcs-get-slot class-env (index-of-cplist))))))"
  "OPERATIONS" "REMOVING-METHODS")
 (":GET-PROTOCOL repeats messages" "util.lisp" "(remove-duplicates protocol :test #'eq)" "protocol"
  "PROTOCOLS")
 (":CLASS-P is false of flavors" "methods.lisp" "(if (member 'supers (get-class-slot 'all-slots) :test #'eq)
    t nil)" "nil" "IDENTITY-MESSAGES" "FLAVOR-PREDICATES")
 (":HOW-COMBINED mixes up before and after" "util.lisp" "(format t \"~%after methods are" "(format t \"~%before methods are"
  "HOW-MESSAGES-ARE-COMBINED")
 ;; Methods
 ("the most specific :AFTER method runs first" "core.lisp"
  "                         primary-methods (reverse after-methods)))" "                         primary-methods after-methods))"
  "METHODS-COMBINE-BY-DEFINITION")
 (":BEFORE methods run after the primary one" "core.lisp" "    (prog2
     (loop
       (if (null before-methods) (return ()))
       (apply (pop before-methods)
              self class-env inst-env args))" "    (prog2
     nil" "METHODS-COMBINE-BY-DEFINITION")
 ("CONTINUE-WHOPPER ignores its arguments" "map.lisp" "(list ,@changed-args)" "mcs%args"
  "METHODS-COMBINE-BY-DEFINITION")
 ("a primary method can't be missing its next one" "core.lisp" "(error \"Can't call next method from primary method.\")" "nil"
  "METHODS-COMBINE-BY-DEFINITION")
 ("a new method leaves the saved combinations alone" "core.lisp" "       (remove-invalid-combined-methods ,a_class ,selector)
       (format nil" "       (format nil" "NEW-METHODS-TAKE-EFFECT" "VALUES-OF-A-MESSAGE")
 ("subclasses keep their saved combinations" "core.lisp" "(remove-invalid-combined-methods (pop subclasses) selector)" "(pop subclasses)"
  "NEW-METHODS-TAKE-EFFECT" "REMOVING-METHODS")
 ("combinations are saved regardless" "core.lisp" "(if *save-combined-methods*" "(if (or t *save-combined-methods*)"
  "COMBINATIONS-ARE-SAVED")
 ("combinations are never saved" "core.lisp" "            (if *save-combined-methods*
              (save-combined-method class-env selector
                                    method-combination-fn applicable-methods))" "            (if (and nil *save-combined-methods*)
              (save-combined-method class-env selector
                                    method-combination-fn applicable-methods))"
  "COMBINATIONS-ARE-SAVED")
 ("a lone primary method returns one value" "core.lisp" "    (apply (first primary-methods)
           self class-env inst-env :primary-caller (rest primary-methods)
           args args)))

;;; ----" "    (values (apply (first primary-methods)
           self class-env inst-env :primary-caller (rest primary-methods)
           args args))))

;;; ----" "VALUES-OF-A-MESSAGE")
 ("a definition doesn't name its qualifier" "core.lisp"
  "       (format nil \"~:[~S~;~S ~S~] of ~S\" (second ',qualifier-and-selector)
               ,@qualifier-and-selector ',a_class)"
  "       (format nil \"~S of ~S\" ,selector ',a_class)" "DEFINITIONS-RETURN-A-DESCRIPTION")
 ("quoted slot names are replaced" "map.lisp" "(not (eq (car x) 'quote))" "(or t (eq (car x) 'quote))"
  "SLOTS-IN-METHOD-BODIES" "BACKQUOTE-IN-METHODS")
 ("slot names aren't replaced" "map.lisp" "(cond (pair (rplaca tree (cdr pair))" "(cond (pair (progn tree)"
  "METHODS-FIND-THEIR-SELF")
 ("a method loses a keyword parameter" "core.lisp" "`(lambda (,@add-parameter-list ,@parameter-list)"
  "`(lambda (,@add-parameter-list ,@(remove-if #'consp parameter-list :from-end t :count 1))" "LAMBDA-LISTS-OF-METHODS")
 ("a message to any object goes to SELF" "map.lisp" "(when (eq (second form) 'self)" "(when (second form)"
  "METHODS-USE-OTHER-OBJECTS")
 ("DEF$BEHAVIOR replaces slot names" "map.lisp" "  (let ((new-body (subst-$send-self (expand-quasiquotes body))))
    `(defmethod" "  (let ((new-body (compile-slot-references (get-all-required-slot-names (symbol-value name)) (subst-$send-self (expand-quasiquotes body)))))
    `(defmethod" "BEHAVIORS-LEAVE-NAMES-ALONE" "BACKQUOTE-IN-METHODS")
 ("SELF is the flavor" "core.lisp" "    (let* ((inst-env (mcs-env self))
           (class-env (mcs-env (svref inst-env (index-of-isit)))))
      (standard-message-handler self class-env inst-env selector args))"
  "    (let* ((inst-env (mcs-env self))
           (class-env (mcs-env (svref inst-env (index-of-isit)))))
      (standard-message-handler (svref inst-env 0) class-env inst-env selector args))"
  "METHODS-FIND-THEIR-SELF")
 ("a method for an unknown flavor names no slots" "map.lisp"
  "(get-all-required-slot-names (symbol-value name))" "(and (boundp name) (get-all-required-slot-names (symbol-value name)))"
  "METHODS-OF-UNKNOWN-FLAVORS")
 ("one message only is combined in advance" "core.lisp" "         (loop
           (if (null all-methods-list) (return ()))" "         (loop repeat 1 do
           (if (null all-methods-list) (return ()))" "METHODS-COMBINE-IN-ADVANCE")
 ("backquoted forms aren't expanded" "map.lisp" "(and *quasiquote-operator*
              (eq (first form) *quasiquote-operator*))" "(and nil *quasiquote-operator*
              (eq (first form) *quasiquote-operator*))" "BACKQUOTE-IN-METHODS")
 ("quoted data in the source is shared" "map.lisp" "((eq (first form) 'quote) (copy-tree form))" "((eq (first form) 'quote) form)"
  "MACROS-LEAVE-THEIR-SOURCE-ALONE")
 ("the source is altered, as in 2.4.0" "map.lisp" "        (t (cons (expand-quasiquotes (car form))
                 (expand-quasiquotes (cdr form))))" "        (t (rplacd (rplaca form (expand-quasiquotes (car form)))
                   (expand-quasiquotes (cdr form))))" "MACROS-LEAVE-THEIR-SOURCE-ALONE")
 ("removing a method leaves an empty entry" "core.lisp" "(if (method-entry-methods-list method-entry)
        (setf (method-entry-combined-method method-entry) nil)
        (remhash selector methods))" "(setf (method-entry-combined-method method-entry) nil)"
  "REMOVING-METHODS" "UNDEFINING-METHODS")
 ("removing a method leaves the saved combinations alone" "core.lisp" "      (remove-invalid-combined-methods a_class selector)
      t" "      t" "REMOVING-METHODS" "UNDEFINING-METHODS")
 ("UNDEF$METHOD always removes the primary method" "map.lisp" "`(if (remove-qualified-method ,name ,qualifier ,selector)"
  "`(if (remove-qualified-method ,name (progn ,qualifier :primary) ,selector)" "UNDEFINING-METHODS")
 ("a lone string is documentation" "core.lisp" "(and r (typep f 'string))" "(typep f 'string)"
  "BODIES-OF-ONE-STRING")
 ;; Traces
 ("a trace prints the result only" "util.lisp" "    (increment-indent-for-methods-trace)
    (format *trace-output* \"~%~V@T Entering method ~S of class ~S\"
            *indent-for-methods-trace* selector class-name)
    (setq result" "    (increment-indent-for-methods-trace)
    (setq result" "TRACING-A-SIMPLE-MESSAGE" "TRACES-TWICE")
 ("a trace returns nothing" "util.lisp" "    (decrement-indent-for-methods-trace)
    result))

(defun TRACED-STANDARD" "    (decrement-indent-for-methods-trace)
    nil))

(defun TRACED-STANDARD" "TRACING-A-SIMPLE-MESSAGE")
 ("traced demons skip the :AFTER methods" "util.lisp" "       (if (null after-methods) (return ()))
       (apply (pop after-methods)" "       (return ())
       (apply (pop after-methods)" "TRACING-DEMONS")
 ("a trace reaches the superclass" "util.lisp" "  (let* ((class-env (mcs-env a_class))
         (combined-method (get-combined-method selector)))
    (if combined-method
      (case (svref" "  (let* ((class-env (mcs-env (or (second (slot-value a_class 'cplist)) a_class)))
         (combined-method (get-combined-method selector)))
    (if combined-method
      (case (svref" "TRACES-BELONG-TO-ONE-FLAVOR")
 (":TRACE-METHODS traces the first message only" "util.lisp" "  (dolist (selector selectors 'done)
    (mcs-trace self selector)))" "  (dolist (selector (list (first selectors)) 'done)
    (mcs-trace self selector)))" "TRACING-BY-MESSAGE")
 ("a traced whopper isn't run" "util.lisp" "          (standard-method-combination self class-env inst-env selector
                                       applicable-methods args)" "          (demon-method-combination self class-env inst-env selector
                                       applicable-methods args)" "TRACING-WHOPPERS")
 ("tracing an unknown message is an error" "util.lisp" "        (if (get-combined-method selector)
          (mcs-trace a_class selector))" "        (if (get-combined-method selector)
          (mcs-trace a_class selector)
          (error \"no method\"))" "TRACING-UNKNOWN-MESSAGES")
 ("tracing a traced message ends the trace" "util.lisp" "                (standard-method-combination 'traced-standard-combination)
                (t combination-fn)" "                (standard-method-combination 'traced-standard-combination)
                (t 'simple-method-combination)" "TRACES-TWICE"))
