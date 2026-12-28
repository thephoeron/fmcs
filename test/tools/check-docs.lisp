;;;; test/tools/check-docs.lisp

;;;; Copyright (c) 2026, the FMCS Authors.
;;;; Released under the MIT License. See fmcs/LICENSE for more information.

;;;; Evaluates the examples in the manual and compares them with what it says. From
;;;; the root of the repository, on SBCL:
;;;;   sbcl --non-interactive --no-userinit --load test/tools/check-docs.lisp
;;;; In a block marked lisp, a line that starts with => holds what the form above it
;;;; returns, ;; prints: a line that it prints, ;; signals the type of its error, and
;;;; ;; warns says that it warns. Blank space doesn't count. Every page is read in a
;;;; package of its own. The script exits with 1 when an example does something else.

(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))
(push (uiop:getcwd) asdf:*central-registry*)
(ql:quickload "fmcs" :silent t)

(defpackage #:fmcs-docs
  (:use #:cl))

(in-package #:fmcs-docs)

(defun lines-of (file)
  "The lines of FILE, without the carriage returns that may end them."
  (with-open-file (in file :external-format :utf-8)
    (loop for line = (read-line in nil)
          while line
          collect (string-right-trim '(#\Return #\Space) line))))

(defun lisp-blocks (file)
  "The blocks marked lisp in FILE, each a list of lines."
  (let ((blocks '()) (block '()) (inside nil))
    (dolist (line (lines-of file) (nreverse blocks))
      (cond ((and inside (string= line "```"))
             (push (nreverse block) blocks)
             (setf inside nil))
            (inside (push line block))
            ((string= line "```lisp") (setf inside t block '()))))))

(defun starts-with-p (prefix line)
  "True when LINE starts with PREFIX."
  (eql 0 (search prefix line)))

(defun note-p (line)
  "True when LINE says what an example does."
  (some (lambda (prefix) (starts-with-p prefix line))
        '("=>" ";; prints:" ";; signals" ";; warns")))

(defun squeeze (string)
  "STRING without blank space."
  (remove-if (lambda (character) (member character '(#\Space #\Newline #\Tab))) string))

(defun outcome (form)
  "What FORM does: the text of its first value or the condition it signals,
what it prints, and whether it warns."
  (let* ((warned nil)
         (result nil)
         (*print-case* :upcase)
         (printed (with-output-to-string (out)
                    (let ((*standard-output* out) (*trace-output* out)
                          (*error-output* (make-broadcast-stream)))
                      (setf result
                            (handler-case
                                (handler-bind ((warning (lambda (warning)
                                                          (unless (typep warning 'style-warning)
                                                            (setf warned t))
                                                          (muffle-warning warning))))
                                  (prin1-to-string (eval form)))
                              (error (condition) condition)))))))
    (values result printed warned)))

(defun check-notes (form notes)
  "Evaluate FORM and return what it does otherwise than NOTES say, or NIL."
  (multiple-value-bind (result printed warned) (outcome form)
    (flet ((said (prefix)
             (loop for note in notes
                   when (starts-with-p prefix note)
                     collect (subseq note (length prefix)))))
      (let ((value (said "=>")) (signals (said ";; signals")) (prints (said ";; prints:")))
        (cond ((and signals (not (typep result (read-from-string (first signals)))))
               (format nil "signals ~A" result))
              ((and (not signals) (typep result 'condition)) (format nil "signals ~A" result))
              ((and value (string/= (squeeze (first value)) (squeeze result)))
               (format nil "returns ~A" result))
              ((string/= (squeeze (format nil "~{~A~}" prints)) (squeeze printed))
               (format nil "prints ~A" printed))
              ((and notes (not signals) (not (eq warned (and (said ";; warns") t)))) "warns, or doesn't"))))))

(defun check-block (block)
  "Check the examples in BLOCK.  Return how many there are and a list of
what is wrong."
  (let ((count 0) (wrong '()))
    (loop while block
          do (let* ((code (loop while (and block (not (note-p (first block))))
                                collect (pop block)))
                    (notes (loop while (and block (note-p (first block)))
                                 collect (pop block)))
                    (text (format nil "~{~A~%~}" code))
                    (position 0))
               (loop
                 (multiple-value-bind (form next)
                     (read-from-string text nil '%end :start position)
                   (when (eq form '%end) (return))
                   (setf position next)
                   (let* ((last (eq '%end (read-from-string text nil '%end :start next)))
                          (problem (check-notes form (and last notes))))
                     (incf count)
                     (when problem (push (format nil "~S ~A" form problem) wrong)))))))
    (values count (nreverse wrong))))

(defun check-page (file)
  "Check the examples in FILE.  Return how many are wrong."
  (let ((*package* (make-package (format nil "DOCS-~A" (pathname-name file))
                                 :use '(#:cl #:fmcs)))
        (total 0) (failures 0))
    (dolist (block (lisp-blocks file))
      (unless (some (lambda (line) (search "defsystem" line)) block)
        (multiple-value-bind (count wrong) (check-block block)
          (incf total count)
          (incf failures (length wrong))
          (format t "~{~&  WRONG: ~A~%~}" wrong))))
    (format t "~&~A: ~D forms, ~D wrong~%" (file-namestring file) total failures)
    failures))

(let ((failures (loop for file in (directory (merge-pathnames "docs/*.md" (uiop:getcwd)))
                      sum (check-page file))))
  (finish-output)
  (uiop:quit (if (zerop failures) 0 1)))
