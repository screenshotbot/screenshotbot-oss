;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :util/tests/test-logger
  (:use #:cl
        #:fiveam)
  (:import-from #:util/logger
                #:format-ts
                #:format-log
                #:with-logger-kept-open
                #:noop-logger
                #:logger)
  (:import-from #:fiveam-matchers/strings
                #:contains-string)
  (:import-from #:fiveam-matchers/core
                #:assert-that))
(in-package :util/tests/test-logger)

(util/fiveam:def-suite)

(test simple-logger
  (uiop:with-temporary-file (:pathname p)
    (let ((logger (make-instance 'logger :file p)))
      (format-log logger
                  :info "hello world ~a" 1)
      (assert-that (uiop:read-file-string p)
                   (contains-string "hello world 1"))
      (format-log logger
                  :info "second")
      (assert-that (uiop:read-file-string p)
                   (contains-string (format nil "hello world 1~%")))
      (assert-that (uiop:read-file-string p)
                   (contains-string "second")))))

(test nil-logger
  (is (equal
       "hello world 1"
       (format-log nil
                   :info "hello world ~a" 1))))

(test format-ts
  (let ((local-time:*default-timezone* local-time:+utc-zone+))
    (is (equal "[01:00:11] "
               (format-ts nil (make-instance 'local-time:timestamp
                                             :sec 3611))))))

(test kept-open-logger-is-readable-while-open
  (uiop:with-temporary-file (:pathname p)
    (let ((logger (make-instance 'logger :file p)))
      (format-log logger :info "before")
      (with-logger-kept-open (logger)
        (format-log logger :info "first")
        (assert-that (uiop:read-file-string p)
                     (contains-string "first"))
        (format-log logger :info "second")
        (assert-that (uiop:read-file-string p)
                     (contains-string (format nil "first~%"))
                     (contains-string "second")))
      (is (null (slot-value logger 'util/logger::stream)))
      (format-log logger :info "after")
      (let ((content (uiop:read-file-string p)))
        (is (< (search "before" content)
               (search "first" content)
               (search "second" content)
               (search "after" content)))))))

(test kept-open-logger-nests
  (uiop:with-temporary-file (:pathname p)
    (let ((logger (make-instance 'logger :file p)))
      (with-logger-kept-open (logger)
        (with-logger-kept-open (logger)
          (format-log logger :info "inner"))
        (is (slot-value logger 'util/logger::stream))
        (format-log logger :info "outer"))
      (is (null (slot-value logger 'util/logger::stream)))
      (assert-that (uiop:read-file-string p)
                   (contains-string "inner")
                   (contains-string "outer")))))

(test kept-open-logger-closes-on-error
  (uiop:with-temporary-file (:pathname p)
    (let ((logger (make-instance 'logger :file p)))
      (signals simple-error
        (with-logger-kept-open (logger)
          (format-log logger :info "before error")
          (error "oops")))
      (is (null (slot-value logger 'util/logger::stream)))
      (assert-that (uiop:read-file-string p)
                   (contains-string "before error")))))

(test kept-open-works-with-other-loggers
  (finishes
    (with-logger-kept-open ((make-instance 'noop-logger))
      (format-log (make-instance 'noop-logger) :info "hello")))
  (finishes
    (with-logger-kept-open (nil)
      (format-log nil :info "hello"))))
