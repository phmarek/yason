;; This file is part of yason, a Common Lisp JSON parser/encoder
;;
;; Copyright (c) 2008-2014 Hans Huebner and contributors
;; All rights reserved.
;;
;; Please see the file LICENSE in the distribution.

(in-package :yason)

(defconstant +default-string-length+ 100
  "Default length of strings that are created while reading json input.")

(declaim (type symbol true))
(defvar true 'true
  "Symbol representing the JSON value true.")

(declaim (type symbol false))
(defvar false 'false
  "Symbol representing the JSON value false.")

(defvar *parse-object-key-fn* #'identity
  "Function to call to convert a key string in a JSON array to a key
  in the CL hash produced.")

(defvar *parse-json-arrays-as-vectors* nil
  "If set to a true value, JSON arrays will be parsed as vectors, not
  as lists.")

(defvar *parse-json-booleans-as-symbols* nil
  "If set to a true value, JSON booleans will be read as the symbols
  TRUE and FALSE, not as T and NIL, respectively.  The actual symbols
  can be customized via the TRUE and FALSE special variables.")

(defvar *parse-json-null-as-keyword* nil
  "If set to a true value, JSON nulls will be read as the keyword :NULL, not as NIL.")

(defvar *parse-object-as* :hash-table
  "Set to either :hash-table, :plist or :alist to determine the data
  structure that objects are parsed to.")

(defvar *parse-object-as-alist* nil
  "DEPRECATED, provided for backward compatibility")

(defun make-adjustable-string ()
  "Return an adjustable empty string, usable as a buffer for parsing strings and numbers."
  (declare (optimize (speed 3) (debug 1) (safety 1)))
  (make-array +default-string-length+
              :adjustable t :fill-pointer 0 :element-type 'character))

(defun parse-number (input)
  ;; would be
  ;; (cl-ppcre:scan-to-strings "^-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+|)(?:[eE][-+]?[0-9]+|)" buffer)
  ;; but we want to operate on streams
  (let ((buffer (make-adjustable-string))
        (*read-default-float-format* 'double-float))
    (loop while (position (peek-char nil input nil) ".0123456789+-Ee")
          do (vector-push-extend (read-char input) buffer))
    (values (read-from-string buffer))))

(defun parse-unicode-escape (input)
  "Read the four hex digits of a \\uXXXX escape and return their code."
  (let ((buffer (make-string 4)))
    (read-sequence buffer input)
    (parse-integer buffer :radix 16)))

(defun lone-surrogate-char (code)
  "The character for CODE; U+FFFD where the Lisp has no such character
(a lone surrogate on some implementations)."
  (or (code-char code) (code-char #xfffd)))

(defun parse-string (input)
  (declare (optimize (speed 3) (debug 1) (safety 1)))
  (let ((output (make-adjustable-string))
        ;; Lead surrogate code waiting for its tail.
        (lead nil))
    (labels ((flush ()
               ;; A lead surrogate without a tail keeps its own code
               ;; point, as JavaScript's JSON.parse does.
               (when lead
                 (vector-push-extend (lone-surrogate-char lead) output)
                 (setf lead nil)))
             (outc (c)
               (flush)
               (vector-push-extend c output))
             (outu (code)
               (cond
                 ((and lead (<= #xdc00 code #xdfff))
                  #-(or cmucl dotcl)
                  (vector-push-extend (code-char (+ #x010000
                                                    (ash (- lead #xd800) 10)
                                                    (- code #xdc00)))
                                      output)
                  ;; Cmucl and dotcl strings use utf-16 encoding.  Keep
                  ;; the two surrogate chars as is.
                  #+(or cmucl dotcl)
                  (progn
                    (vector-push-extend (code-char lead) output)
                    (vector-push-extend (code-char code) output))
                  (setf lead nil))
                 ((<= #xd800 code #xdbff)
                  (flush)
                  (setf lead code))
                 (t
                  (outc (lone-surrogate-char code)))))
             (next ()
               (read-char input))
             (peek ()
               (peek-char nil input)))
      (let* ((starting-symbol (next))
             (string-quoted (equal starting-symbol #\")))
        (unless string-quoted
          (outc starting-symbol))
        (loop for c = (peek)
              do
          (cond
            ((eql c #\")
             (next)
             (flush)
             (return-from parse-string output))
            ((eql c #\\)
             (next)
             (ecase (next)
               (#\" (outc #\"))
               (#\\ (outc #\\))
               (#\/ (outc #\/))
               (#\b (outc #\Backspace))
               (#\f (outc #\Page))
               (#\n (outc #\Newline))
               (#\r (outc #\Return))
               (#\t (outc #\Tab))
               (#\u (outu (parse-unicode-escape input)))))
            ((and (or (whitespace-p (peek))
                      (eql (peek) #\:))
                  (not string-quoted))
             (flush)
             (return-from parse-string output))
            (t
             (outc (next)))))))))

(defun whitespace-p (char)
  (member char '(#\Space #\Newline #\Tab #\Linefeed #\Return)))

(defun skip-whitespaceOLD (input)
  (declare (optimize (speed 3) (debug 1) (safety 1)))
  (check-type input stream)
  (loop for c = (peek-char nil input nil nil)
     while (and c (whitespace-p c))
     do (read-char input)))

(defun skip-whitespace (input)
  (declare (optimize (speed 3) (debug 1) (safety 1)))
  (check-type input stream)
  (loop for c = (read-char input nil nil)
        while (and c (whitespace-p c))
        finally (progn
                  (when c
                    (unread-char c input))
                  (return c))))

(defun peek-char-skipping-whitespace (input &optional (eof-error-p t))
  (skip-whitespace input)
  (peek-char nil input eof-error-p))

(defun parse-constant (input)
  (destructuring-bind (expected-string return-value)
      (find (peek-char nil input nil)
            `(("true" ,(if *parse-json-booleans-as-symbols* true t))
              ("false" ,(if *parse-json-booleans-as-symbols* false nil))
              ("null"  ,(if *parse-json-null-as-keyword* :null nil)))
            :key (lambda (entry) (aref (car entry) 0))
            :test #'eql)
    (loop for char across expected-string
          unless (eql (read-char input nil) char)
            do (error "invalid constant"))
    return-value))

(define-condition cannot-convert-key (error)
  ((key-string :initarg :key-string
               :reader key-string))
  (:report (lambda (c stream)
             (format stream "cannot convert key ~S used in JSON object to hash table key"
                     (key-string c)))))

(define-condition duplicate-key (error)
  ((key-string :initarg :key-string
               :reader key-string))
  (:report (lambda (c stream)
             (format stream "Duplicate dict key ~S"
                     (key-string c)))))


(defun create-container (ht)
  (ecase *parse-object-as*
    ((:plist :alist)
     nil)
    (:hash-table
     ;; Uses hash-table
     ht)))

(defun add-attribute (to key value)
  (ecase *parse-object-as*
    (:plist
     (append to (list key value)))
    (:alist
     (acons key value to))
    (:hash-table
     (setf (gethash key to) value)
     to)))

(define-condition expected-colon (error)
  ((key-string :initarg :key-string
               :reader key-string))
  (:report (lambda (c stream)
             (format stream "expected colon to follow key ~S used in JSON object"
                     (key-string c)))))

(defun parse-object (input)
  (let* ((ht (make-hash-table :test #'equal))
         (return-value (create-container ht)))
    (read-char input)
    (loop
      (when (eql (peek-char-skipping-whitespace input)
                 #\})
        (return))
      (skip-whitespace input)
      (let* ((key-string (parse-string input))
             (key (or (funcall *parse-object-key-fn* key-string)
                      (error 'cannot-convert-key :key-string key-string))))
        (when (nth-value 1 (gethash key ht))
          (error 'duplicate-key :key-string key-string))
        (skip-whitespace input)
        (unless (eql #\: (read-char input))
          (error 'expected-colon :key-string key-string))
        (skip-whitespace input)
        (let ((value (parse input)))
          (setf return-value
                (add-attribute return-value key value))))
      (ecase (peek-char-skipping-whitespace input)
        (#\, (read-char input))
        (#\} nil)))
    (read-char input)
    (values (if (eq *parse-object-as* :alist)
                (nreverse return-value)
                return-value)
            ht)))

(defconstant +initial-array-size+ 20
  "Initial size of JSON arrays read, they will grow as needed.")

(defun %parse-array (input add-element-function)
  "Parse JSON array from input, calling ADD-ELEMENT-FUNCTION for each array element parsed."
  (read-char input)
  (loop
    (when (eql (peek-char-skipping-whitespace input)
               #\])
      (return))
    (funcall add-element-function (parse input))
    (ecase (peek-char-skipping-whitespace input)
      (#\, (read-char input))
      (#\] nil)))
  (read-char input))

(defun parse-array (input)
  (if *parse-json-arrays-as-vectors*
      (let ((return-value (make-array +initial-array-size+ :adjustable t :fill-pointer 0)))
        (%parse-array input
                      (lambda (element)
                        (vector-push-extend element return-value)))
        return-value)
      (let (return-value)
        (%parse-array input
                      (lambda (element)
                        (push element return-value)))
        (nreverse return-value))))

(defgeneric parse% (input)
  (:method ((input stream))
    ;; backward compatibility code
    (assert (or (not *parse-object-as-alist*)
                (eq *parse-object-as* :hash-table))
            () "unexpected combination of *parse-object-as* and *parse-object-as-alist*, please use *parse-object-as* exclusively")
    (let ((*parse-object-as* (if *parse-object-as-alist*
                                 :alist
                                 *parse-object-as*)))
      ;; end of backward compatibility code
      (check-type *parse-object-as* (member :hash-table :alist :plist))
      (ecase (peek-char-skipping-whitespace input nil)
        (nil
          nil)
        (#\"
         (parse-string input))
        ((#\- #\0 #\1 #\2 #\3 #\4 #\5 #\6 #\7 #\8 #\9)
         (parse-number input))
        (#\{
         (parse-object input))
        (#\[
         (parse-array input))
        ((#\t #\f #\n)
         (parse-constant input)))))
  (:method ((input pathname))
    (with-open-file (stream input)
      (parse stream)))
  (:method ((input string))
    (parse (make-string-input-stream input))))

(defun parse (input
              &key
                (object-key-fn *parse-object-key-fn*)
                (object-as *parse-object-as*)
                (json-arrays-as-vectors *parse-json-arrays-as-vectors*)
                (json-booleans-as-symbols *parse-json-booleans-as-symbols*)
                (json-nulls-as-keyword *parse-json-null-as-keyword*))
  "Parse INPUT, which needs to be a string or a stream, as JSON.
  Returns the lisp representation of the JSON structure parsed.  The
  keyword arguments can be used to override the parser settings as
  defined by the respective special variables."
  (let ((*parse-object-key-fn* object-key-fn)
        (*parse-object-as* object-as)
        (*parse-json-arrays-as-vectors* json-arrays-as-vectors)
        (*parse-json-booleans-as-symbols* json-booleans-as-symbols)
        (*parse-json-null-as-keyword* json-nulls-as-keyword))
    (parse% input)))
