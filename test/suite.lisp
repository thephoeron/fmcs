;;;; test/suite.lisp -- the suites, the flavors that the tests share, and helpers.

;;;; Copyright (c) 2026, the FMCS Authors.  MIT License; see LICENSE.

(in-package #:fmcs/test)

;;; Run the tests with (asdf:test-system "fmcs"), or
;;; (cl-falsify:run 'fmcs/test:all).
;;;
;;; Each test states a claim that a run could show to be false.  Tests of one
;;; fixed case run once.  Tests over drawn inputs run 150 trials and ask for a
;;; failure rate below 1/50 at 95% confidence ((trials-needed 1/50) is 149).
;;; cl-falsify prints the seed of each run and of each failing trial, and
;;; replays a failure from its seed before it gives a verdict.  A pass
;;; corroborates a claim; it never proves it.
;;;
;;; No string in these files spans two lines, so the tests read the same
;;; whether a checkout has LF or CR LF line endings.

(defsuite all
  :documentation "Every test of FMCS.")
(defsuite api :parent all
  :documentation "The package, the system and the documentation.")
(defsuite flavors :parent all
  :documentation "Defining flavors, instances and slots.")
(defsuite methods :parent all
  :documentation "Methods, their combination, and the code in their bodies.")
(defsuite messages :parent all
  :documentation "Sending, and the messages that every object answers.")
(defsuite traces :parent all
  :documentation "Tracing.")
(defsuite kernel :parent all
  :documentation "The Meta Class System below the exported interface.")

;;; The flavors most tests use.  POINT has two slots with defaults,
;;; NAMED-POINT adds one with a default and one without.

(def$flavor point ((x 0) (y 0)) ())

(def$flavor named-point ((name "P") label) (point))

(def$method (point :move) (dx dy)
  "Move by DX and DY."
  (declare (type integer dx dy))
  (setf x (+ x dx)
        y (+ y dy))
  self)

(def$method (point :sum) ()
  (+ x y))

;;; A diamond: BOTTOM inherits from LEFT and RIGHT, which inherit from TOP.
;;; The tests of method combination add their methods while they run.

(def$flavor top () ())
(def$flavor left () (top))
(def$flavor right () (top))
(def$flavor bottom () (left right))

(defparameter *diamond* '(bottom left right top)
  "The flavors of the diamond in BOTTOM's order of precedence.")

;;; Helpers

(defun flavor (name)
  "The flavor called NAME."
  (symbol-value name))

(defun flavor-names (flavors)
  "The names of FLAVORS."
  (mapcar (lambda (flavor) (fmcs::slot-value flavor 'fmcs::name)) flavors))

(defun words (string)
  "The words of STRING, so that layout doesn't count in a comparison."
  (loop with start = 0
        for from = (position-if-not #'blank-p string :start start)
        while from
        collect (let ((to (or (position-if #'blank-p string :start from) (length string))))
                  (setf start to)
                  (subseq string from to))))

(defun blank-p (character)
  "True when CHARACTER is blank space of any kind."
  (member (char-code character) '(9 10 13 32)))

(defun printed (function &optional (variable '*standard-output*))
  "The words that FUNCTION writes to the stream that is the value of VARIABLE."
  (words (let ((stream (make-string-output-stream))
               (*print-pretty* nil)
               (*print-case* :upcase)
               (*package* (find-package '#:fmcs/test)))
           (progv (list variable) (list stream)
             (funcall function))
           (get-output-stream-string stream))))

(defun subset-of (list)
  "A generator of the subsets of LIST, in its order."
  (make-generator (lambda (prng)
                    (remove-if (lambda (element)
                                 (declare (ignore element))
                                 (zerop (prng-below prng 2)))
                               list))
                  "a subset"))
