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
