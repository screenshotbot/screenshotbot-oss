;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :util/logger
  (:use #:cl)
  (:import-from #:easy-macros
                #:def-easy-macro)
  (:import-from #:alexandria
                #:when-let)
  (:import-from #:util/misc
                #:safe-with-open-file)
  (:export
   #:logger
   #:format-log
   #:with-logger-kept-open
   #:noop-logger))
(in-package :util/logger)

(defclass logger ()
  ((lock :initform (bt:make-lock "logger lock"))
   (file :initarg :file)
   (stream :initform nil
           :documentation "The open stream while inside WITH-LOGGER-KEPT-OPEN, otherwise NIL.")
   (open-count :initform 0
               :documentation "Number of WITH-LOGGER-KEPT-OPEN blocks currently using STREAM.")))

(defclass noop-logger ()
  ())

(defgeneric %keep-logger-open (logger fn)
  (:method (logger fn)
    (funcall fn))
  (:method ((logger logger) fn)
    (with-slots (file lock stream open-count) logger
      (bt:with-lock-held (lock)
        (unless stream
          (setf stream (open file :direction :output
                                  :if-exists :append
                                  :if-does-not-exist :create)))
        (incf open-count))
      (unwind-protect
           (funcall fn)
        (bt:with-lock-held (lock)
          (when (= 0 (decf open-count))
            (let ((old-stream stream))
              ;; Clear the slot even if CLOSE fails (e.g. an NFS error
              ;; while flushing), so later writes reopen the file
              ;; instead of using a dead stream.
              (setf stream nil)
              (close old-stream))))))))

(def-easy-macro with-logger-kept-open (logger &fn fn)
  "Keeps LOGGER's file open while running FN, instead of opening and
closing it for every line.

On NFS (EFS) every open and close is several metadata operations,
and every separate write is metered as at least 32 KiB, so opening the
file per line is far more expensive than the logs themselves. Lines
are still flushed to the OS as they're written (but not fsync'd), so
the log can be read on the same machine while FN is still running."
  (%keep-logger-open logger #'fn))

(def-easy-macro with-logger-stream (logger &binding stream &fn fn)
  (with-slots (file lock (open-stream stream)) logger
   (bt:with-lock-held (lock)
     (cond
       (open-stream
        (fn open-stream)
        (finish-output open-stream))
       (t
        (safe-with-open-file (stream file :if-exists :append :direction :output
                                          :if-does-not-exist :create)
          (fn stream)))))))

(defun format-ts (stream ts)
  (local-time:format-timestring
   stream
   ts :format `("[" (:hour 2) ":" (:min 2) ":" (:sec 2) "] ")))

(defmethod format-log  ((logger logger)
                        level
                        message
                        &rest args)
  (let ((time (format nil "~a" (local-time:now)))
        (str (apply #'format nil message args)))
    (with-logger-stream (logger stream)
      ;; While the log is held, avoid crashes
      (format stream "~a: " level)
      (write-string time stream)
      (write-string " " stream)
      (write-string str stream)
      (format stream "~%"))))

(defmethod format-log  ((logger null)
                        level
                        message
                        &rest args)
  ;; Sanity check to make sure our format args are correct in tests
  (apply #'format nil message args))

(defmethod format-log  ((logger noop-logger)
                        level
                        message
                        &rest args)
  (log:info "~a"
            (apply #'format nil message args)))
