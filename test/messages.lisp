;;;; test/messages.lisp -- sending, and the messages that every object answers.

;;;; Copyright (c) 2026, the FMCS Authors.  MIT License; see LICENSE.

(in-package #:fmcs/test)

(def$flavor proxy ((target nil)) ())

(def$method (proxy :default-handler) (selector &rest arguments)
  (lexpr-$send target selector arguments))

(deftest sending
    (:suite messages :claim "$SEND and LEXPR-$SEND evaluate and pass on all arguments")
  (let ((it (make-$instance 'point)) (message :move))
    ($send it message (+ 1 1) 3)
    (lexpr-$send it message 1 '(1))
    (expect-equal '(3 4) (list ($send it :x) ($send it :y)))))

(deftest sending-to-other-objects
    (:suite messages :claim "a message to anything but an instance returns a string that describes the mistake")
  (expect-equal "ERROR in SEND: SEND can't be applied on 12" ($send 12 :sum)))

(deftest objects-of-other-kinds
    (:suite messages :trials 150 :evidence (:max-failure-rate 1/50)
     :claim "any object of Lisp's own can be sent to and asked about without an error, and is told from an instance")
  (with-factors ((object (one-of (list nil t 'point :point 0 -1/2 1.5 #\a "" "point" '(point)
                                       '(1 . 2) #(1 2) (make-hash-table) #'car
                                       (find-package '#:fmcs) *standard-output*)))
                 (selector (one-of '(:sum :isit :describe :fly nil)))
                 (type (one-of '(list symbol number string function point named-point))))
    (expect (stringp ($send object selector 1 2)))
    (expect-equal nil (flavor-instancep object))
    (expect-equal (type-of object) (flavor-type-of object))
    (expect-equal (and (not (member type '(point named-point))) (typep object type))
                  (flavor-typep object type))))

(deftest unknown-messages
    (:suite messages :claim "a message without a method is an error that names the flavor and the message")
  (let ((text (handler-case ($send (make-$instance 'point) :fly 1 2)
                (error (condition) (words (princ-to-string condition)))
                (:no-error (&rest values) (declare (ignore values)) '()))))
    (expect (find "POINT" text :test #'search))
    (expect (find "FLY" text :test #'search))))

(deftest default-handlers
    (:suite messages :claim "a flavor's own :DEFAULT-HANDLER gets the message and all its arguments")
  (let* ((point (make-$instance 'point)) (proxy (make-$instance 'proxy :target point)))
    (expect (eq point ($send proxy :move 1 2)))
    (expect-equal 3 ($send proxy :sum))
    (expect (eq point ($send proxy :target)))))

(def$flavor circle ((radius 1) area log) (point))

(def$method (circle :after :init) (&rest values)
  (setf log values
        area (* radius radius 3)))

(deftest initialization
    (:suite messages :claim "a new instance gets :INIT with the values of its slots, in order")
  (let ((it (make-$instance 'circle :radius 2 :y 5)))
    (expect-equal 12 ($send it :area))
    (expect-equal '(0 5 2 nil nil) ($send it :log))))

(deftest operations
    (:suite messages :claim "an instance knows which messages it handles")
  (let ((it (make-$instance 'named-point :x 1 :y 2)))
    (dolist (selector '(:sum :set-x :label :describe))
      (expect ($send it :operation-handled-p selector) (string selector))
      (expect (member selector ($send it :which-operations)) (string selector)))
    (expect (not ($send it :operation-handled-p :fly)))
    (expect (not (member :fly ($send it :which-operations))))
    (expect-equal 3 ($send it :send-if-handles :sum))
    (expect-equal 4 ($send it :send-if-handles :set-x 4))
    (expect-equal nil ($send it :send-if-handles :fly 1 2))
    (expect-equal '(:label :set-label) (sort ($send it :apropos "lAbE") #'string<))
    (expect-equal '() ($send it :apropos "no such message"))))

(defparameter *other-messages*
  '(:add :arguments :backquote :backquoted-send :behave :quoted-data :read :write)
  "The messages of NAMED-POINT for the tests of method bodies.")

(deftest protocols
    (:suite messages :claim "a flavor lists its own messages, and with those it inherits")
  (expect-equal '(:label :name :nested :set-label :set-name :set-x :set-y :x :y)
                (remove-if (lambda (s) (member s *other-messages*))
                           (sort ($send named-point :get-local-protocol) #'string<)))
  (let ((protocol ($send named-point :get-protocol)))
    (expect-equal (length protocol) (length (remove-duplicates protocol)))
    (expect-equal '() (set-difference ($send named-point :get-local-protocol) protocol))
    (expect (member :sum protocol))
    (expect (member :how-combined protocol))))

(deftest identity-messages
    (:suite messages :claim "an object knows its flavor, and whether it is a flavor or a metaclass")
  (let ((it (make-$instance 'point)))
    (expect (eq point ($send it :isit)))
    (expect-equal 'point ($send it :class-name))
    (expect-equal '(nil t t) (mapcar (lambda (o) ($send o :class-p))
                                     (list it point fmcs::flavor-class)))
    (expect-equal '(nil nil t t) (mapcar (lambda (o) ($send o :metaclass-p))
                                         (list it point fmcs::flavor-class
                                               fmcs::standard-class)))))

(deftest descriptions
    (:suite messages :claim "the describing messages print the flavor and every slot with its value")
  (let ((it (make-$instance 'point :x 3)))
    (expect-equal (words "#<mcs-instance of POINT>, an object of class POINT, has instance variable values: FMCS::ISIT: #<mcs-class POINT> X: 3 Y: 0")
                  (printed (lambda () ($send it :describe))))
    (expect-equal (words "an object of class POINT with instance variable values: ((X 3) (Y 0))")
                  (printed (lambda () ($send it :describe-short))))))

(def$flavor after () ())
(def$flavor explained () (after))
(def$method (after :after :explained) ())
(def$method (explained :explained) ())
(defwhopper (explained :explained) () (continue-whopper))
(def$method (explained :before :explained) ())
(def$method (after :before :partly) ())
(def$method (explained :partly) ())

(deftest how-messages-are-combined
    (:suite messages :claim ":HOW-COMBINED says which flavors' methods run")
  (let ((it (make-$instance 'named-point)))
    (expect-equal (words "selector :EXPLAINED has combination type: FMCS::STANDARD-METHOD-COMBINATION around methods are defined in class: EXPLAINED before methods are defined in class: EXPLAINED primary methods are defined in class: EXPLAINED after methods are defined in class: AFTER")
                  (printed (lambda () ($send (make-$instance 'explained) :how-combined :explained))))
    (expect-equal (words "selector :SUM has combination type: FMCS::SIMPLE-METHOD-COMBINATION primary methods are defined in class: POINT")
                  (printed (lambda () ($send it :how-combined :sum))))
    (expect-equal (words "selector :PARTLY has combination type: FMCS::DEMON-METHOD-COMBINATION before methods are defined in class: AFTER primary methods are defined in class: EXPLAINED")
                  (printed (lambda () ($send (make-$instance 'explained) :how-combined :partly))))
    (expect-equal (words "illegal combination, missing primary method after methods are defined in class: AFTER")
                  (printed (lambda () ($send (make-$instance 'after) :how-combined :explained))))
    (expect-equal (words "no method, :default-handler is called selector :DEFAULT-HANDLER has combination type: FMCS::SIMPLE-METHOD-COMBINATION primary methods are defined in class: FMCS::STANDARD-OBJECT")
                  (printed (lambda () ($send it :how-combined :fly))))))
