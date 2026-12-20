;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :auth/test-request
  (:use #:cl
        #:fiveam)
  (:import-from #:util/store/store
                #:with-test-store)
  (:import-from #:util/testing
                #:with-fake-request)
  (:import-from #:auth
                #:no-access-error
                #:with-sessions)
  (:import-from #:core/installation/installation
                #:abstract-installation
                #:*installation*)
  (:import-from #:core/installation/auth
                #:company-for-request)
  (:import-from #:fiveam-matchers/core
                #:has-typep
                #:assert-that)
  (:import-from #:auth/viewer-context
                #:viewer-context-user
                #:viewer-context-company
                #:logged-in-with-company-viewer-context
                #:sso-viewer-context
                #:normal-viewer-context)
  (:import-from #:auth/request
                #:account-from-script-name))
(in-package :auth/test-request)

(util/fiveam:def-suite)

(def-fixture state ()
  (with-test-store ()
    (with-fake-request ()
      (with-sessions ()
        (&body)))))

(test authenticate-request-happy-path
  (with-fixture state ()
   (let ((request (make-instance 'auth:authenticated-request
                                 :uri "/foo"
                                 :headers-in nil)))
     (finishes
       (auth:authenticate-request request)))))

(defclass my-installation (abstract-installation)
  ())

(defmethod company-for-request ((self my-installation) request)
  nil)

(test authenticates-users-from-session
  (with-fixture state ()
    (let ((*installation* (make-instance 'my-installation)))
      (let ((request (make-instance 'auth:authenticated-request
                                    :uri "/foo"
                                    :headers-in nil)))
        (setf (auth:session-value :user) :foobar)
        (auth:authenticate-request request)
        (is (equal :foobar
                   (auth:request-user request)))
        (assert-that
         (auth:viewer-context request)
         (has-typep 'normal-viewer-context))))))

(defmethod auth:can-viewer-view ((vc sso-viewer-context) (obj (eql 'my-comp)))
  t)

(test creates-an-sso-viewer-context-when-needed
  (with-fixture state ()
    (let ((*installation* (make-instance 'my-installation)))
      (let ((request (make-instance 'auth:authenticated-request
                                    :uri "/foo"
                                    :headers-in nil)))
        (setf (auth:session-value :user) 'foobar)
        (setf (auth:session-value :sso-company) 'my-comp)
        (auth:authenticate-request request)
        (is (eql  'foobar
                  (auth:request-user request)))
        (roles:ensure-has-role 'my-comp 'foobar 'roles:standard-member)
        (assert-that
         (auth:viewer-context request)
         (has-typep 'sso-viewer-context))
        (is (eql 'my-comp
                 (auth:request-account request)))))))

(defclass request-with-forced-account (auth:authenticated-request)
  ())

(defmethod account-from-script-name ((request request-with-forced-account))
  :forced-account)

(defmethod auth:can-viewer-view ((vc logged-in-with-company-viewer-context)
                                 (company (eql :forced-account)))
  (roles:has-role-p :forced-account
                    (viewer-context-user vc)
                    'roles:standard-member))

(test creates-a-logged-in-with-company-viewer-context
  (with-fixture state ()
    (let ( (*installation* (make-instance 'my-installation)))
     (let ((request (make-instance 'request-with-forced-account
                                   :uri "/foo"
                                   :headers-in nil)))
       (setf (auth:session-value :user) :my-user)
       (setf (roles:user-role :forced-account :my-user)
             'roles:standard-member)
       (auth:authenticate-request request)
       (assert-that
        (auth:viewer-context request)
        (has-typep 'logged-in-with-company-viewer-context))
       (is (eql :forced-account
                (viewer-context-company (auth:viewer-context request))))
       (is (eql :my-user
                (viewer-context-user (auth:viewer-context request))))))))


(test 404s-if-the-user-is-not-part-of-the-org
  (with-fixture state ()
    (let ( (*installation* (make-instance 'my-installation)))
      (let ((request (make-instance 'request-with-forced-account
                                    :uri "/foo"
                                    :headers-in nil)))
        (setf (auth:session-value :user) :my-user)
        (signals no-access-error
         (auth:authenticate-request request))))))
