;;;; test/traces.lisp -- tracing.

;;;; Copyright (c) 2026, the FMCS Authors.  MIT License; see LICENSE.

(in-package #:fmcs/test)

(def$flavor traced ((n 0)) ())
(def$flavor traced-child () (traced))

(def$method (traced :down) (count)
  (if (zerop count) :done ($send self :down (1- count))))

(def$method (traced :demons) (a) (setf n (+ n a)))
(def$method (traced :before :demons) (a) (setf n (* 10 a)))
(def$method (traced-child :before :demons) (a) (declare (ignore a)))
(def$method (traced :after :demons) (a) (setf n (- n a)))

(defun trace-output (function)
  "The words that FUNCTION prints to *TRACE-OUTPUT*."
  (printed function '*trace-output*))

(deftest tracing-a-simple-message
    (:suite traces :claim "tracing prints each call of a message and its result, and changes no result")
  (let ((it (make-$instance 'traced)) (result nil))
    (expect (not (is-traced$method (traced :down))))
    (expect (trace$method (traced :down)))
    (expect (is-traced$method (traced :down)))
    (expect-equal (words "Entering method :DOWN of class TRACED Entering method :DOWN of class TRACED Exiting method :DOWN of class TRACED with result: :DONE Exiting method :DOWN of class TRACED with result: :DONE")
                  (trace-output (lambda () (setf result ($send it :down 1)))))
    (expect-equal :done result)
    (untrace$method (traced :down))
    (expect (not (is-traced$method (traced :down))))
    (expect-equal '() (trace-output (lambda () (setf result ($send it :down 1)))))
    (expect-equal :done result)))

(deftest tracing-demons
    (:suite traces :claim "tracing a message with demons counts them, and changes neither result nor effect")
  (let ((it (make-$instance 'traced)) (result nil))
    (expect-equal '(22 20) (list ($send it :demons 2) ($send it :n)))
    (mcs-trace traced :demons)
    (expect-equal (words "Entering method :DEMONS of class TRACED Executing 1 before methods Executing 1 after methods Exiting method :DEMONS of class TRACED with result: 33")
                  (trace-output (lambda () (setf result ($send it :demons 3)))))
    (expect-equal '(33 30) (list result ($send it :n)))
    (expect (mcs-is-traced traced :demons))
    (mcs-untrace traced :demons)
    (expect-equal '() (trace-output (lambda () ($send it :demons 3))))))

(deftest traces-belong-to-one-flavor
    (:suite traces :claim "a trace covers direct instances of its flavor and no others")
  (trace$method (traced-child :down))
  (expect (is-traced$method (traced-child :down)))
  (expect (not (is-traced$method (traced :down))))
  (expect-equal '() (trace-output (lambda () ($send (make-$instance 'traced) :down 0))))
  (expect (trace-output (lambda () ($send (make-$instance 'traced-child) :down 0))))
  (untrace$method (traced-child :down)))

(deftest tracing-by-message
    (:suite traces :claim "a flavor traces and untraces several messages on request")
  (expect ($send traced :trace-methods :down :demons))
  (expect (is-traced$method (traced :down)))
  (expect (is-traced$method (traced :demons)))
  (expect ($send traced :untrace-methods :down :demons))
  (expect (not (is-traced$method (traced :down))))
  (expect (not (is-traced$method (traced :demons)))))

(defwhopper (traced :wrapped) (a) (list :wrapped (continue-whopper (1+ a))))
(def$method (traced :wrapped) (a) a)
(def$method (traced :before :wrapped) (a) (setf n a))

(deftest tracing-whoppers
    (:suite traces :claim "tracing a message with whoppers counts them, and changes neither result nor effect")
  (let ((it (make-$instance 'traced)) (result nil))
    (expect (trace$method (traced :wrapped)))
    (expect (is-traced$method (traced :wrapped)))
    (expect-equal (words "Entering method :WRAPPED of class TRACED Executing 1 around methods Exiting method :WRAPPED of class TRACED with result: (:WRAPPED 2)")
                  (trace-output (lambda () (setf result ($send it :wrapped 1)))))
    (expect-equal '((:wrapped 2) 2) (list result ($send it :n)))
    (untrace$method (traced :wrapped))
    (expect (not (is-traced$method (traced :wrapped))))
    (expect-equal '() (trace-output (lambda () ($send it :wrapped 1))))))

(deftest tracing-unknown-messages
    (:suite traces :claim "tracing a message without a method does nothing")
  (expect (null (trace$method (traced :fly))))
  (expect (null (is-traced$method (traced :fly))))
  (expect (null (untrace$method (traced :fly)))))

(deftest traces-twice
    (:suite traces :claim "tracing twice, or untracing what isn't traced, changes nothing")
  (trace$method (traced :down))
  (trace$method (traced :down))
  (expect-equal 1 (count "Entering" (trace-output (lambda () ($send (make-$instance 'traced) :down 0)))
                         :test #'string=))
  (untrace$method (traced :down))
  (untrace$method (traced :down))
  (expect-equal '() (trace-output (lambda () ($send (make-$instance 'traced) :down 0)))))
