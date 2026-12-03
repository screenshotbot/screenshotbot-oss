;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/phabricator/test-audit-log
  (:use #:cl
        #:fiveam)
  (:import-from #:screenshotbot/phabricator/audit-log
                #:company-phab-instance
                #:conduit-method
                #:conduit-call-audit-log
                #:audit-log)
  (:import-from #:screenshotbot/phabricator/plugin
                #:phab-instance-for-company)
  (:import-from #:screenshotbot/audit-log
                #:audit-log-company
                #:audit-log-error
                #:audit-logs-for-company)
  (:import-from #:screenshotbot/model/company
                #:phabricator-config-for-company
                #:phabricator-url
                #:conduit-api-key
                #:company)
  (:import-from #:util/phabricator/conduit
                #:call-conduit)
  (:import-from #:util/request
                #:http-request)
  (:import-from #:util/store
                #:with-test-store)
  (:import-from #:bknr.datastore
                #:with-transaction)
  (:import-from #:fiveam-matchers/core
                #:assert-that)
  (:import-from #:fiveam-matchers/has-length
                #:has-length)
  (:import-from #:fiveam-matchers/strings
                #:contains-string)
  (:import-from #:fiveam-matchers/misc
                #:is-null)
  (:local-nicknames (#:a #:alexandria)))
(in-package :screenshotbot/phabricator/test-audit-log)

(util/fiveam:def-suite)

(def-fixture state ()
  (with-test-store ()
    (cl-mock:with-mocks ()
      (let ((company (make-instance 'company)))
        (let ((config (phabricator-config-for-company company)))
          (with-transaction ()
            (setf (phabricator-url config) "https://phabricator.example.com")
            (setf (conduit-api-key config) "api-dummy")))
        (&body)))))

(test phab-instance-for-company-is-audited
  (with-fixture state ()
    (let ((phab (phab-instance-for-company company)))
      (is (typep phab 'company-phab-instance)))))

(test successful-call-is-logged
  (with-fixture state ()
    (cl-mock:if-called 'http-request
                       (lambda (&rest args)
                         (declare (ignore args))
                         "{\"result\": {\"phid\": \"PHID-USER-1\"}, \"error_code\": null, \"error_info\": null}"))
    (call-conduit (phab-instance-for-company company)
                  "user.whoami" nil)
    (let ((logs (audit-logs-for-company company 'audit-log)))
      (assert-that logs (has-length 1))
      (let ((log (first logs)))
        (is (typep log 'conduit-call-audit-log))
        (is (eql company (audit-log-company log)))
        (is (equal "user.whoami" (conduit-method log)))
        (assert-that (audit-log-error log)
                     (is-null))))))

(test failed-call-is-logged-with-error
  (with-fixture state ()
    (cl-mock:if-called 'http-request
                       (lambda (&rest args)
                         (declare (ignore args))
                         "{\"result\": null, \"error_code\": \"ERR-CONDUIT-CORE\", \"error_info\": \"Bad revision\"}"))
    (signals error
      (call-conduit (phab-instance-for-company company)
                    "differential.createcomment" nil))
    (let ((logs (audit-logs-for-company company 'audit-log)))
      (assert-that logs (has-length 1))
      (is (equal "differential.createcomment" (conduit-method (first logs))))
      (assert-that (audit-log-error (first logs))
                   (contains-string "Bad revision")))))
