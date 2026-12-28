;;;; test/kernel.lisp -- the Meta Class System below the exported interface.

;;;; Copyright (c) 2026, the FMCS Authors.  MIT License; see LICENSE.

(in-package #:fmcs/test)

;;; BABYLON and the manual's section on metaclasses use these forms, which
;;; FMCS doesn't export.

(defvar plain-parent)
(defvar plain)
(defvar counted-class)
(defvar counted)

(fmcs::defclass plain-parent ((a 1)) ())
(fmcs::defclass plain ((b 2) c) (plain-parent))

(fmcs::defmethod (plain-parent :sum) (more)
  (+ more (fmcs::get-slot 'a)))

(fmcs::defmethod (plain :sum) (more)
  (list (fmcs::call-next-method) more))

(fmcs::defmetaclass counted-class ((count 0)) ())

(fmcs::defmethod (counted-class :new) (&rest inits)
  (fmcs::send-self :set-count (1+ (fmcs::get-slot 'count)))
  (fmcs::call-next-method))

(fmcs::defclass counted ((a 1)) () :metaclass counted-class)

(fmcs::defmethod (counted :class-slots) ()
  (list (eq (fmcs::get-class) counted)
        (fmcs::get-class-slot 'count)
        (fmcs::get-class-slot 'fmcs::name)
        (eq (fmcs::get-class-slot 'fmcs::isit) counted-class)
        (length (fmcs::get-class-slot 'fmcs::supers))
        (length (fmcs::get-class-slot 'fmcs::cplist))
        (length (fmcs::get-class-slot 'fmcs::all-slots))
        (functionp (fmcs::get-class-slot 'fmcs::basicnew-fn))))

(deftest slots-of-the-class
    (:suite kernel :claim "a method of the kernel can read every slot of its class")
  (setf (fmcs::slot-value counted 'count) 5)
  (expect-equal '(t 5 counted t 1 2 2 t)
                ($send (fmcs::make-instance 'counted) :class-slots)))

(deftest instance-makers-with-chosen-keys
    (:suite kernel :claim "a class asked to make its instances from some slots only takes keywords for those, and gives the rest their defaults")
  (define '(def$flavor chosen ((a 1) (b 2) c) ()))
  (let ((chosen (flavor 'chosen)))
    (expect ($send chosen :compute-basicnew-fn 'c 'a))
    (expect-equal '(5 2 6) (let ((it ($send chosen :new :a 5 :c 6)))
                             (list ($send it :a) ($send it :b) ($send it :c))))
    (expect-equal '(1 2 nil) (let ((it ($send chosen :new)))
                               (list ($send it :a) ($send it :b) ($send it :c))))
    (expect-signals error (lexpr-$send chosen :new '(:b 1)))))

(deftest kernel-classes
    (:suite kernel :claim "classes, methods and instances of the kernel work without flavors")
  (let ((it (fmcs::make-instance 'plain :c 3)))
    (expect-equal '(1 2 3) (mapcar (lambda (slot) (fmcs::slot-value it slot)) '(a b c)))
    (setf (fmcs::slot-value it 'a) 10)
    (expect-equal '(15 5) ($send it :sum 5))
    (expect-equal '(fmcs::standard-object)
                  (flavor-names (fmcs::slot-value plain-parent 'fmcs::supers)))
    (expect-equal 1 (fmcs::slot-value (fmcs::make-instance plain-parent) 'a))))

(deftest metaclasses
    (:suite kernel :claim "a metaclass gives its classes slots and methods of their own")
  (let ((before (fmcs::slot-value counted 'count)))
    (expect-equal 1 (fmcs::slot-value ($send counted :new) 'a))
    (expect-equal (1+ before) (fmcs::slot-value counted 'count))
    (expect ($send counted-class :metaclass-p))
    (expect (not ($send counted :metaclass-p)))
    (expect-equal '(fmcs::standard-class) (flavor-names (fmcs::slot-value counted-class 'fmcs::supers)))))

(deftest roots
    (:suite kernel :claim "STANDARD-CLASS is an instance of itself, and STANDARD-OBJECT is above everything")
  (expect (eq fmcs::standard-class ($send fmcs::standard-class :isit)))
  (expect-equal '(fmcs::standard-class fmcs::standard-object)
                (flavor-names (fmcs::slot-value fmcs::standard-class 'fmcs::cplist)))
  (expect-equal '() (fmcs::slot-value fmcs::standard-object 'fmcs::supers))
  (expect-signals error (fmcs::slot-value fmcs::standard-class 'no-such-slot))
  (expect-signals error (fmcs::slot-value ($send fmcs::standard-object :new) 'no-such-slot)))

(defvar rootless)

(deftest objects-without-a-default-handler
    (:suite kernel :claim "an unknown message to an object without a :DEFAULT-HANDLER is an error that names the message")
  ;; A class below nothing, which the kernel can make and flavors can't.
  (setf rootless (fmcs::make-mcsobject :env (copy-seq (fmcs::mcs-env point))))
  (setf (fmcs::slot-value rootless 'fmcs::cplist) (list rootless)
        (fmcs::slot-value rootless 'fmcs::methods) (make-hash-table :test #'eq))
  (let ((text (handler-case
                  ($send (fmcs::make-mcsobject :env (vector rootless 0 0)) :fly 1)
                (error (condition) (words (princ-to-string condition)))
                (:no-error (&rest values) (declare (ignore values)) '()))))
    (expect (find "POINT" text :test #'search))
    (expect (find "FLY" text :test #'search))))

(deftest printed-objects
    (:suite kernel :claim "an instance prints with its flavor's name, and a flavor with its own")
  (expect-equal (words "(#<mcs-instance of POINT> #<mcs-class POINT> #<mcs-class FMCS::FLAVOR-CLASS>)")
                (printed (lambda ()
                           (prin1 (list (make-$instance 'point) point fmcs::flavor-class))))))

(deftest describing-objects
    (:suite kernel :claim "DESCRIBE-MCS describes an object of the kernel, and leaves others to DESCRIBE")
  (expect-equal (words "#<mcs-instance of POINT>, an object of class POINT, has instance variable values: FMCS::ISIT: #<mcs-class POINT> X: 0 Y: 0")
                (printed (lambda () (fmcs::describe-mcs (make-$instance 'point)))))
  (expect (printed (lambda () (fmcs::describe-mcs 'point)))))

(deftest combining-by-hand
    (:suite kernel :claim "combining a class's method reports whether there was one")
  (expect (search "has been combined" (fmcs::combine-class-method point :sum)))
  (expect (search "No Method" (fmcs::combine-class-method point :fly))))
