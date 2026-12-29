;;;; test/api.lisp -- the package, the system and the documentation.

;;;; Copyright (c) 2026, the FMCS Authors.  MIT License; see LICENSE.

(in-package #:fmcs/test)

(defparameter *macros*
  '("DEF$FLAVOR" "DEF$METHOD" "UNDEF$METHOD" "DEF$FRAME" "DEF$BEHAVIOR"
    "TRACE$METHOD" "UNTRACE$METHOD" "IS-TRACED$METHOD"
    "COMPILE-$FLAVOR-$METHODS" "DEFWHOPPER" "CONTINUE-WHOPPER" "$SEND"
    "LEXPR-$SEND" "SYMBOL-VALUE-IN-$INSTANCE" "MAKE-$INSTANCE" "$SLOT"
    "MAKE-WINDOW-OR-INSTANCE")
  "The names of the macros that FMCS 2.4.0 exports, which later versions keep.")

(defparameter *functions*
  '("FLAVORP" "FLAVOR-INSTANCEP" "FLAVOR-TYPEP" "FLAVOR-TYPE-OF"
    "GET-FLAVOR-INSTANCE-SLOTS" "MCS-TRACE" "MCS-UNTRACE" "MCS-IS-TRACED")
  "The names of the functions that FMCS 2.4.0 exports.")

(deftest exports-are-the-published-api
    (:suite api :claim "FMCS exports exactly the 27 symbols of 2.4.0, and keeps its two nicknames")
  (let ((external '()))
    (do-external-symbols (symbol '#:fmcs)
      (push (symbol-name symbol) external))
    (expect-equal (sort (append *macros* *functions* (list "SELF" "*REDEFINE-WARNINGS*"))
                        #'string<)
                  (sort external #'string<)))
  (expect (eq (find-package '#:fmcs) (find-package '#:flavors)))
  (expect (eq (find-package '#:fmcs) (find-package '#:flavors-metaclass-system))))

(deftest exports-are-defined
    (:suite api :claim "every exported name is a macro, a function, the variable or SELF, as published")
  (dolist (name *macros*)
    (expect (macro-function (find-symbol name '#:fmcs)) name))
  (dolist (name *functions*)
    (let ((symbol (find-symbol name '#:fmcs)))
      (expect (and (fboundp symbol) (not (macro-function symbol))) name)))
  (expect (null *redefine-warnings*)))

(deftest loading-announces-fmcs
    (:suite api :claim "loading FMCS puts :FMCS on *FEATURES*")
  (expect (member :fmcs *features*)))

;;; An implementation may discard docstrings, and some lose those of inline
;;; functions and structures, so that all of them are checked on SBCL only.

(defparameter *made-by-defstruct*
  '("MCS-ENV" "MAKE-MCSOBJECT" "COPY-MCSOBJECT" "MCSOBJECT-P" "METHOD-ENTRY-P"
    "MAKE-METHOD-ENTRY" "COPY-METHOD-ENTRY" "METHOD-ENTRY-TYPE"
    "METHOD-ENTRY-METHODS-LIST" "METHOD-ENTRY-COMBINED-METHOD")
  "The names of the functions that the structures of FMCS define.")

(defun undocumented (symbol)
  "What SYMBOL names that should have a docstring and has none."
  (append (when (and (fboundp symbol)
                     (not (member (symbol-name symbol) *made-by-defstruct* :test #'string=))
                     (null (documentation symbol 'function)))
            (list (list symbol 'function)))
          (when (and (boundp symbol)
                     (null (documentation symbol 'variable)))
            (list (list symbol 'variable)))))

(deftest everything-is-documented
    (:suite api :claim "every macro, function, variable and structure of FMCS has a docstring")
  (let ((missing '()))
    (do-external-symbols (symbol '#:fmcs)
      (setf missing (append (undocumented symbol) missing)))
    #+sbcl
    (do-symbols (symbol '#:fmcs)
      (when (eq (symbol-package symbol) (find-package '#:fmcs))
        (setf missing (union (undocumented symbol) missing :test #'equal))))
    #+sbcl
    (dolist (symbol '(fmcs::mcsobject fmcs::method-entry))
      (unless (documentation symbol 'structure)
        (push (list symbol 'structure) missing)))
    (expect-equal '() missing)))
