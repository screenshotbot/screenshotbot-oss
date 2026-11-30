;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(pkg:define-package :screenshotbot/api/test-send-tasks
  (:use #:cl
        #:alexandria
        #:bknr.datastore
        #:screenshotbot/model/recorder-run
        #:screenshotbot/model/user
        #:screenshotbot/user-api
        #:screenshotbot/api/promote
        #:screenshotbot/model/screenshot
        #:screenshotbot/promote-api
        #:screenshotbot/model/api-key
        #:screenshotbot/model/channel
        #:screenshotbot/model/company
        #:fiveam)
  (:import-from #:screenshotbot/tasks/common
                #:noop-task-integration
                #:get-enabled-task-integrations)
  (:import-from #:bknr.datastore
                #:persistent-class)
  (:import-from #:screenshotbot/testing
                #:with-test-user)
  (:import-from #:util/store
                #:with-test-store)
  (:import-from #:util/testing
                #:with-fake-request)
  (:import-from #:screenshotbot/model/recorder-run
                #:unchanged-run
                #:make-recorder-run)
  (:import-from #:screenshotbot/api/recorder-run
                #:start-promotion-thread)
  (:import-from #:screenshotbot/model/batch
                #:batch)
  (:import-from #:screenshotbot/model/screenshot-map
                #:make-screenshot-map)
  (:import-from #:screenshotbot/model/image
                #:make-image))

(util/fiveam:def-suite)

(defclass test-company (company)
  ()
  (:metaclass persistent-class))


(defmethod get-enabled-task-integrations ((company test-company) channel)
  (list
   (make-instance 'noop-task-integration
                  :company company)))

(def-fixture state (&key run1-screenshots)
  (with-test-store ()
   (with-fake-request ()
     (auth:with-sessions ()
       (let ((promoter (make-instance 'master-promoter)))
         (with-test-user (:company company
                          :company-name "foobar enterprises"
                          :company-class 'test-company
                          :user user
                          :api-key api-key)
           (let* ((channel (make-instance 'channel :name "dfdfdf"
                                           ;; give a repo, just in case we
                                           ;; have a bug and we're actually
                                           ;; hitting github
                                           :github-repo "https://github.com/tdrhq/screenshotbot-example"
                                           :branch "master"))
                  (run1 (make-recorder-run
                         :was-promoted-p t
                         :channel channel
                         :company company
                         :screenshots (loop for name in run1-screenshots
                                            collect
                                            (make-instance 'screenshot :name name))
                         :commit-hash "car"
                         :trunkp t))
                  (screenshot (make-instance 'screenshot
                                             :run nil
                                             :name "foo"))
                  (run2 (make-recorder-run
                         :channel channel
                         :commit-hash "car2"
                         :was-promoted-p t
                         :screenshots (list screenshot)
                         :previous-run run1
                         :trunkp t
                         :company company)))
             (&body))))))))

(test happy-path
  (with-fixture state ()
    (is-false (company-reports company))
    (%maybe-send-tasks run2)
    (is-true (company-reports company))
    #+nil
    (is (equal "http://foo/1"
               (github-task (car (company-reports company)))))))

(test no-screenshots-no-task
  (with-fixture state ()
    (with-transaction ()
      (setf (run-screenshot-map run1)
            (make-screenshot-map channel nil))
      (setf (run-screenshot-map run2)
            (make-screenshot-map channel nil)))
    (%maybe-send-tasks run2)
    (is-false (company-reports company))))

(test happy-path-for-first-task
  (with-fixture state ()
    (%maybe-send-tasks run1)
    ;; Since there were no screenshots in run1 
    (is-false (company-reports company))))

(test we-send-a-report-for-the-first-run
  (with-fixture state (:run1-screenshots '("bar"))
    (%maybe-send-tasks run1)
    ;; Since there were no screenshots in run1
    (is-true (company-reports company))))

(test master-promoter-sends-tasks-after-promotion
  (with-fixture state ()
    (let ((promotedp nil))
      (cl-mock:with-mocks ()
        (cl-mock:if-called 'maybe-promote-run
                           (lambda (run &rest args)
                             (declare (ignore args))
                             (is (eql run2 run))
                             ;; Tasks must not have been sent yet
                             (is-false (company-reports company))
                             (setf promotedp t)))
        (maybe-promote promoter run2)
        (is-true promotedp)
        (is-true (company-reports company))))))

(test master-promoter-sends-tasks-even-if-promotion-crashes
  (with-fixture state ()
    (cl-mock:with-mocks ()
      (cl-mock:if-called 'trivial-backtrace:print-backtrace
                         (lambda (e &rest args)
                           (declare (ignore e args))))
      (cl-mock:if-called 'maybe-promote-run
                         (lambda (run &rest args)
                           (declare (ignore run args))
                           (error "promotion crashed")))
      (finishes
        (maybe-promote promoter run2))
      (is-true (company-reports company)))))

(def-fixture send-tasks-mock ()
  (let ((sent-tasks-p nil))
    (cl-mock:with-mocks ()
      (cl-mock:if-called '%maybe-send-tasks
                         (lambda (run)
                           (declare (ignore run))
                           (setf sent-tasks-p t)))
      (&body))))

(test master-promoter-does-not-send-tasks-for-unchanged-run
  (with-fixture state ()
    (with-fixture send-tasks-mock ()
      (let ((unchanged-run (make-instance 'unchanged-run
                                          :channel channel
                                          :commit "abcd")))
        (maybe-promote promoter unchanged-run)
        (is-false sent-tasks-p)))))

(test master-promoter-does-not-send-tasks-for-batch
  (with-fixture state ()
    (with-fixture send-tasks-mock ()
      (let ((batch (make-instance 'batch
                                  :company company
                                  :commit "abcd"
                                  :name "my-batch")))
        (maybe-promote promoter batch)
        (is-false sent-tasks-p)))))

(test start-promotion-thread-sends-tasks-exactly-once
  (with-fixture state ()
    (let ((sent-runs nil))
      (cl-mock:with-mocks ()
        (cl-mock:if-called 'list-promoters
                           (lambda ()
                             (list (make-instance 'master-promoter))))
        (cl-mock:if-called 'maybe-promote-run
                           (lambda (run &rest args)
                             (declare (ignore run args))))
        (cl-mock:if-called '%maybe-send-tasks
                           (lambda (run)
                             ;; This is called on the thread of the
                             ;; delegate, where we can't use IS.
                             (push run sent-runs)))
        (start-promotion-thread run2)
        (is (equal (list run2) sent-runs))))))
