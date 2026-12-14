;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :util/tests/test-events
  (:use #:cl
        #:fiveam)
  (:import-from #:util/events
                #:format-ts
                #:event-extras
                #:event-name
                #:flush-counter-events
                #:*counter-events*
                #:push-counter-event
                #:with-tracing
                #:event-engine
                #:with-event
                #:*events*
                #:flush-events
                #:event
                #:insert-events
                #:with-db
                #:push-event
                #:tls-connection-options
                #:db-engine)
  (:import-from #:fiveam-matchers/has-length
                #:has-length)
  (:import-from #:fiveam-matchers/core
                #:is-equal-to
                #:assert-that)
  (:import-from #:fiveam-matchers/described-as
                #:described-as)
  (:import-from #:core/installation/installation
                #:installation-domain
                #:*installation*)
  (:import-from #:fiveam-matchers/lists
                #:has-item
                #:contains)
  (:local-nicknames (#:a #:alexandria)))
(in-package :util/tests/test-events)

(util/fiveam:def-suite)

(defclass fake-installation ()
  ((event-engine :initarg :event-engine
                 :reader event-engine)
   (domain :initform "example.com"
           :reader installation-domain)))


(def-fixture state ()
  (uiop:with-temporary-file (:pathname pathname)
   (cl-mock:with-mocks ()
     (setf *events* nil)
     (setf *counter-events* nil)
     (let* ((*installation*
              (make-instance 'fake-installation
                             :event-engine
                             (make-instance 'db-engine
                                            :connection-spec
                                            `(,(namestring pathname))
                              :database-type :sqlite3))))
       (with-db (db (event-engine *installation*))
         (clsql:query "create table event (name string, extras string, domain, string, hostname string, created_at datetime)"
                      :database db))
       (&body)))))

(defun row-count (db)
  (caar
   (clsql:query "select count(*) from event"
                :database db)))

(test insert-multiple-events
  (with-fixture state ()
    (with-db (db (event-engine *installation*))
      (insert-events
       (list
        (make-instance 'event :name :foo)
        (make-instance 'event :name :bar)
        (make-instance 'event :name :car))
       db)
      (is (= 3
             (row-count db))))))

(test preconditions
  (with-fixture state ()
    (finishes
      (push-event :foobar))
    (with-db (db (event-engine *installation*))
      (is (= 0 (row-count db))))
    (flush-events (event-engine *installation*))
    (with-db (db (event-engine *installation*))
      (is (= 1 (row-count db))))

    (flush-events (event-engine *installation*))
    (with-db (db (event-engine *installation*))
      (assert-that (row-count db)
                   (described-as "We shouln't insert again"
                     (is-equal-to 1))))))

(test with-event
  (with-fixture state ()
    (let ((events))
     (cl-mock:if-called 'push-event
                        (lambda (name)
                          (push name events)))
      (with-event (:test-stuff)
        (values))
      (is (equal '(:test-stuff.success)
                 events))
      (setf events nil)
      (signals error
        (with-event (:test-stuff)
          (error "bad")))
      (is (equal '(:test-stuff.failure)
                 events))
      (is (eql 2 (with-event (:test-stuff)
                   2))))))

(test with-tracing-happy-path
  (with-fixture state ()
   (let ((events))
     (cl-mock:if-called 'push-event
                        (lambda (name &rest args)
                          (push name events)))
     (is (eql 'result
              (with-tracing (:foobar)
                'result)))
     (assert-that events
                  (has-length 1)))))

(test with-tracing-happy-path-with-args
  (with-fixture state ()
   (let ((events))
     (cl-mock:if-called 'push-event
                        (lambda (name &rest args)
                          (push (list* name args) events)))
     (is (eql 'result
              (with-tracing (:foobar :extra-tag 2)
                'result)))
     (assert-that events
                  (has-length 1))
     (assert-that events
                  (contains
                   (has-item :extra-tag))))))

(test counter-events
  (with-fixture state ()
    (push-counter-event :foobar :value 3)
    (assert-that *counter-events*
                 (has-length 1))
    (flush-counter-events)
    (assert-that *counter-events*
                 (has-length 0))
    (assert-that *events*
                 (has-length 1))))

(test counter-events-get-added-up
  (with-fixture state ()
    (push-counter-event :foobar :value 3)
    (push-counter-event :foobar :value 6)
    (flush-counter-events)
    (assert-that *counter-events*
                 (has-length 0))
    (let ((event (first *events*)))
      (is (equal "foobar" (event-name event)))
      (is (equal "{\"value\":9}" (event-extras event))))
    (assert-that *events*
                 (has-length 1))))

(test format-ts-tests
  (let ((time (local-time:parse-timestring "2026-04-05T18:16:26.315579Z")))
    (is (equal
         "2026-04-05 18:16:26.315"
         (format-ts time))))
  (let ((time (local-time:parse-timestring "2026-04-05T18:16:26.015579Z")))
    (is (equal
         "2026-04-05 18:16:26.015"
         (format-ts time))))
  (let ((time (local-time:parse-timestring "2026-04-05T18:16:26.010579Z")))
    (is (equal
         "2026-04-05 18:16:26.010"
         (format-ts time))))
    (let ((time (local-time:parse-timestring "2026-04-05T18:16:26.00000Z")))
    (is (equal
         "2026-04-05 18:16:26.000"
         (format-ts time)))))

(test tls-connection-options
  (let ((options (tls-connection-options)))
    (assert-that (mapcar #'car options)
                 (contains :read-default-file))
    (is (equal (uiop:read-file-string
                (asdf:system-relative-pathname :util/events "events-db.cnf"))
               (uiop:read-file-string
                (cdr (assoc :read-default-file options)))))))
