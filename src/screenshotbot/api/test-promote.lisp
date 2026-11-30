;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/api/test-promote
  (:use #:cl
        #:alexandria
        #:bknr.datastore
        #:fiveam
        #:screenshotbot/api/promote
        #:screenshotbot/model/recorder-run
        #:screenshotbot/model/channel
        #:screenshotbot/model/company
        #:screenshotbot/model/user
        #:screenshotbot/git-repo
        #:screenshotbot/user-api
        #:screenshotbot/model/api-key)
  (:import-from #:bknr.datastore
                #:persistent-class)
  (:import-from #:screenshotbot/testing
                #:with-test-user)
  (:import-from #:util/store
                #:with-test-store)
  (:import-from #:util/testing
                #:with-fake-request)
  (:import-from #:fiveam-matchers/described-as
                #:described-as)
  (:import-from #:fiveam-matchers/core
                #:has-typep
                #:equal-to
                #:assert-that)
  (:import-from #:screenshotbot/git-repo
                #:generic-git-repo
                #:commit-graph)
  (:import-from #:screenshotbot/sdk/git
                #:git-repo)
  (:import-from #:screenshotbot/model/recorder-run
                #:gitlab-merge-request-iid
                #:assert-no-loops
                #:make-recorder-run
                #:not-fast-forward-promotion-warning
                #:recorder-run-warnings)
  (:import-from #:fiveam-matchers/lists
                #:contains)
  (:import-from #:screenshotbot/api/promote
                #:estimate-wait-timeout
                #:find-complete-run
                #:work-branch-matches-p
                #:*current-logger*
                #:with-log-errors
                #:delegating-promoter)
  (:import-from #:screenshotbot/promote-api
                #:maybe-promote)
  (:import-from #:util/logger
                #:format-log)
  (:import-from #:screenshotbot/api/recorder-run
                #:*synchronous-promotion*)
  (:import-from #:core/config/api
                #:config))
(in-package :screenshotbot/api/test-promote)

(util/fiveam:def-suite)

(defun make-dag (commits)
  (let ((dag (make-instance 'dag:dag)))
    (loop for (key . parent) in commits
          do
             (dag:add-commit dag
                             (make-instance 'dag:commit
                                            :sha key
                                            :parents (list
                                                      parent))))
    dag))

(defparameter *tree* `(("a4" . "a2")
                       ("a5" . "a3")
                       ("a7" . "a6")
                       ("a3" . "a2")
                       ("a2" . "a1")))

(defclass dummy-repo (generic-git-repo)
  ((commits :initform *tree*)
   (dag :initform (make-dag *tree*)
        :reader repo-dag)))

(defclass test-commit-graph ()
  ((dag :initarg :dag
        :reader commit-graph-dag)))

(defmethod commit-graph ((repo dummy-repo))
  (make-instance 'test-commit-graph
                 :dag (repo-dag repo)))

(defclass test-channel (channel)
  ((%repo :initform (make-instance 'dummy-repo)
          :reader channel-repo))
  (:metaclass persistent-class))

(defmethod public-repo-p ((repo dummy-repo))
  nil)

(def-fixture state ()
  (with-test-store ()
   (with-fake-request ()
     (auth:with-sessions ()
       (with-test-user (:company company
                        :user user)
         (let* ((channel (make-instance 'test-channel :name "foo")))
           (with-transaction ()
             (push channel (company-channels company)))
           (flet ((make-run (&rest args)
                    (let ((run (apply #'make-recorder-run
                                      (append
                                       args
                                       (list
                                        :channel channel
                                        :github-repo "foo"
                                        :commit-hash nil
                                        :branch "master"
                                        :branch-hash "a1"
                                        :trunkp t
                                        :company company)))))
                      (with-transaction ()
                        (push run (company-runs company)))
                      run)))
            (let* ((run1 (make-run :commit-hash "a1"
                                   :branch "master"
                                   :branch-hash "a1"))
                   (run2 (make-run :commit-hash "a2"
                                   :branch "master"
                                   :branch-hash "a2")))
              (&body)))))))))

(defun %maybe-promote-run (run channel &key (wait-timeout 1))
  (maybe-promote-run run
                     :channel channel
                     :wait-timeout wait-timeout)
  (with-transaction ()
    (setf (promotion-complete-p run) channel)))

(test simple-promote-with-no-runs
  (with-fixture state ()
    (is-false (activep run1))
    (%maybe-promote-run run1 channel)
    (is-true (activep run1))
    (is-true (activep run1))

    ;; verify that run2 is untouched
    (is-false (activep run2))))

(test promote-second-run
  (with-fixture state ()
    (%maybe-promote-run run1 channel)
    (%maybe-promote-run run2 channel)

    (is-true (activep run2))
    (is-false (activep run1))
    (is (eql
         run1
         (recorder-previous-run run2)))))

(test dont-promote-a-run-with-a-merge-request
  (with-fixture state ()
    (setf (slot-value run2 'gitlab-merge-request-iid) 3443)
    (%maybe-promote-run run1 channel)
    (%maybe-promote-run run2 channel)

    (is-false (activep run2))
    (is-true (activep run1))))

(test dont-promote-a-run-with-a-pull-request
  (with-fixture state ()
    (setf (slot-value run2 'screenshotbot/model/recorder-run::pull-request) "https://github.com/tdrhq/fast-example/pull/2")
    (%maybe-promote-run run1 channel)
    (%maybe-promote-run run2 channel)

    (is-false (activep run2))
    (is-true (activep run1))))

(test ignore-an-invalid-pull-request-url
  (with-fixture state ()
    (setf (slot-value run2 'screenshotbot/model/recorder-run::pull-request) "https://github.com/tdrhq/fast-example/pull/")
    (%maybe-promote-run run1 channel)
    (%maybe-promote-run run2 channel)

    (is-true (activep run2))
    (is-false (activep run1))))

(test dont-promote-run-with-identical-hash
  (with-fixture state ()
    (with-transaction ()
     (setf (recorder-run-commit run2) (recorder-run-commit run1)))
    (%maybe-promote-run run1 channel)
    (%maybe-promote-run run2 channel)

    (is-true (activep run1))
    (is-false (activep run2))))

(test dont-promote-older-hash
  (with-fixture state ()
    (%maybe-promote-run run2 channel :wait-timeout 0)
    (%maybe-promote-run run1 channel)
    (is-true (activep run2))
    (is-false (activep run1))))

(test wait-timeout-nil-happy-path
  (cl-mock:with-mocks ()
   (with-fixture state ()
     (cl-mock:if-called 'estimate-wait-timeout
                        (lambda (channel)
                          0))
     (finishes
       (%maybe-promote-run run2 channel :wait-timeout nil)))) ())

(test estimate-wait-timeout-happy-path
  (with-fixture state ()
    (is (eql 1 (estimate-wait-timeout channel)))))

(test estimate-wait-timeout-without-override-config
  (with-fixture state ()
    (setf (config "promotion.wait-timeout") "15")
    (is (eql 15 (estimate-wait-timeout channel)))))

(test invoking-estimation-happy-path
  (with-fixture state ()
    (%maybe-promote-run run2 channel :wait-timeout 0)
    (%maybe-promote-run run1 channel)
    (is-true (activep run2))
    (is-false (activep run1))))

(test unrelated-branch
  "If somebody `git push -f`-ed a new commit, then we'll get into this
situation. Can also happen on a developer branch."
  (with-fixture state ()
    (%maybe-promote-run run1 channel :wait-timeout 0)
    (let ((new-master-run (make-run :branch "master"
                                    :commit-hash "a6"
                                    :branch-hash "a6")))
      (%maybe-promote-run run2 channel :wait-timeout 0)
      (assert-that (activep run2)
                   (described-as "Sanity check"
                     (equal-to t)))

      (log:info "Starting next run")
      (%maybe-promote-run new-master-run channel :wait-timeout 0)

      (is-false (activep run2))
      (is-true (activep new-master-run))

      (assert-that (recorder-run-warnings new-master-run)
                   (contains
                    (has-typep 'not-fast-forward-promotion-warning))))))


(test work-branch-must-match-master-if-set
  "T1690"
  (with-fixture state ()
    (%maybe-promote-run run1 channel :wait-timeout 0)
    (let ((run2 (make-run :branch "master"
                                    :work-branch "foobar"
                                    :commit-hash "a6"
                                    :branch-hash "a6")))
      (%maybe-promote-run run2 channel :wait-timeout 0)
      (is-false (work-branch-matches-p run2))
      (assert-that (activep run2)
                   (described-as "should not have been promoted"
                     (equal-to nil))))))

(test unrelated-branch-does-not-create-a-loop
  "When promoting unrelated branches, you could sometimes create a loop in
the promotion history."
  (with-fixture state ()
    (%maybe-promote-run run1 channel :wait-timeout 0)
    (let ((new-master-run (make-run :branch "master"
                                    :commit-hash "a6"
                                    :branch-hash "a6")))
      (%maybe-promote-run run2 channel :wait-timeout 0)
      (assert-that (activep run2)
                   (described-as "Sanity check"
                     (equal-to t)))

      (log:info "Starting next run")
      (%maybe-promote-run new-master-run channel :wait-timeout 0)

      (is-false (activep run2))
      (is-true (activep new-master-run))

      (%maybe-promote-run run2 channel :wait-timeout 0)
      (assert-no-loops run2))))

(defclass fake-promoter ()
  ((invokedp :initform nil
             :accessor invokedp)))

(defmethod maybe-promote ((Self fake-promoter) run)
  (setf (invokedp self)  t))

(test delegating-promoter-delegates
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run (make-recorder-run :channel channel
                                   :screenshots nil))
           (delegate (make-instance 'fake-promoter))           
           (dp (make-instance 'delegating-promoter
                              :delegates (list
                                          delegate))))
      (finishes
        (maybe-promote dp run))
      (is-true (invokedp delegate)))))

(defclass crashing-promoter ()
  ((invokedp :initform nil
             :accessor invokedp)))

(defmethod maybe-promote ((Self crashing-promoter) run)
  (error "should be logged"))

(test delegating-promoter-logs-errors
  (with-fixture state ()
    (let* ((*synchronous-promotion* t)
           (channel (make-instance 'channel))
           (run (make-recorder-run :channel channel
                                   :screenshots nil))
           (delegate (make-instance 'crashing-promoter))           
           (dp (make-instance 'delegating-promoter
                              :delegates (list
                                          delegate)))
           (loggedp nil))
      (cl-mock:with-mocks ()
        (cl-mock:if-called 'trivial-backtrace:print-backtrace
                           (lambda (e &rest args)))
        (cl-mock:if-called 'format-log
                           (lambda (logger level &rest args)
                             (let ((str (apply #'format  nil args)))
                               (if (str:containsp "should be logged" str)
                                   (setf loggedp t)))))
        (finishes
          (maybe-promote dp run))
        (is-true loggedp)))))

(defclass barrier ()
  ((lock :initform (bt:make-lock "barrier")
         :reader lock)
   (cv :initform (bt:make-condition-variable)
       :reader cv)
   (arrived :initform 0
            :accessor arrived))
  (:documentation "Lets a delegate wait until the other delegates are running too."))

(defclass barrier-promoter ()
  ((barrier :initarg :barrier
            :reader barrier)
   (expected :initarg :expected
             :reader expected)
   (saw-everyone-p :initform nil
                   :accessor saw-everyone-p)))

(defmethod maybe-promote ((self barrier-promoter) run)
  (let ((barrier (barrier self))
        (deadline (+ (get-universal-time) 30)))
    (bt:with-lock-held ((lock barrier))
      (incf (arrived barrier))
      (bt:condition-notify (cv barrier))
      (loop until (or (>= (arrived barrier) (expected self))
                      (> (get-universal-time) deadline))
            do (bt:condition-wait (cv barrier) (lock barrier) :timeout 1))
      (setf (saw-everyone-p self)
            (>= (arrived barrier) (expected self)))
      ;; Each waiter wakes up the next one
      (bt:condition-notify (cv barrier)))))

(test delegating-promoter-runs-delegates-in-parallel
  "Each delegate blocks until all of them have started, so this only
passes if they're running at the same time."
  (with-fixture state ()
    (let* ((barrier (make-instance 'barrier))
           (delegates (loop repeat 3
                            collect (make-instance 'barrier-promoter
                                                   :barrier barrier
                                                   :expected 3)))
           (dp (make-instance 'delegating-promoter
                              :delegates delegates)))
      (finishes
        (maybe-promote dp run1))
      (is (equal '(t t t) (mapcar #'saw-everyone-p delegates))))))

(defclass slow-promoter (fake-promoter)
  ())

(defmethod maybe-promote ((self slow-promoter) run)
  ;; If the nursery gets cancelled, then this exits without setting
  ;; INVOKEDP
  (nursery:nursery-sleep 0.5)
  (setf (invokedp self) t))

(test delegating-promoter-waits-for-all-delegates
  (with-fixture state ()
    (let* ((delegate (make-instance 'slow-promoter))
           (dp (make-instance 'delegating-promoter
                              :delegates (list delegate))))
      (maybe-promote dp run1)
      (is-true (invokedp delegate)))))

(test crashing-delegate-does-not-cancel-the-other-delegates
  (with-fixture state ()
    (let* ((slow (make-instance 'slow-promoter))
           (dp (make-instance 'delegating-promoter
                              :delegates (list
                                          (make-instance 'crashing-promoter)
                                          slow))))
      (cl-mock:with-mocks ()
        (cl-mock:if-called 'trivial-backtrace:print-backtrace
                           (lambda (e &rest args)
                             (declare (ignore e args))))
        (finishes
          (maybe-promote dp run1))
        (is-true (invokedp slow))))))

(defclass logger-recording-promoter ()
  ((logger :initform nil
           :accessor logger)))

(defmethod maybe-promote ((self logger-recording-promoter) run)
  (setf (logger self) *current-logger*))

(test delegates-see-the-promotion-log
  "The master-promoter logs to *CURRENT-LOGGER*, which WITH-PROMOTION-LOG
binds on the thread that calls the delegating promoter."
  (with-fixture state ()
    (let* ((delegate (make-instance 'logger-recording-promoter))
           (dp (make-instance 'delegating-promoter
                              :delegates (list delegate))))
      (with-promotion-log (run1)
        (maybe-promote dp run1))
      (is (eql run1 (logger delegate))))))

(Define-condition logged-error (error)
  ())

(test with-log-errors-happy-integration-path
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run (make-recorder-run :channel channel
                                   :screenshots nil)))
      (signals logged-error
        (with-log-errors (run)
          (error 'logged-error))))))

(test find-complete-run-with-no-runs
  (with-fixture state ()
    (is (eql nil
         (find-complete-run channel "a1")))))

(test find-complete-run-with-incomplete-run
  (with-fixture state ()
    (%maybe-promote-run run1 channel)
    ;; Don't mark as promotion-complete
    (with-transaction ()
      (setf (promotion-complete-p run1) nil))
    (is (eql
         nil
         (find-complete-run channel "a1")))))

(test find-complete-run-with-complete-run
  (with-fixture state ()
    (%maybe-promote-run run1 channel)
    ;; run1 should be marked as promotion-complete by %maybe-promote-run
    (is (eql run1 (find-complete-run channel "a1")))))

(test find-complete-run-with-multiple-runs
  (with-fixture state ()
    (%maybe-promote-run run1 channel)
    (%maybe-promote-run run2 channel)
    ;; run2 should be the complete run for "a2"
    (is (eql run2 (find-complete-run channel "a2")))
    ;; I should still be able to find run1, since it was promoted in
    ;; the past
    (is
     (eql run1 (find-complete-run channel "a1")))))

(test find-complete-run-returns-nil-when-production-run-for-returns-nil
  (with-fixture state ()
    (cl-mock:with-mocks ()
      (is (eql nil
               (find-complete-run channel "ca"))))))

(test parent-not-ready-handler-waits-for-parent
  "Test that parent-not-ready condition triggers wait-for-run with correct arguments.
This test ensures that when a parent commit is not ready, the handler-case catches
the parent-not-ready condition and calls wait-for-run with the proper wait-timeout."
  (with-fixture state ()
    ;; First promote run1 (parent commit "a1") and run2 (parent "a2")
    (%maybe-promote-run run1 channel :wait-timeout 0)
    (%maybe-promote-run run2 channel :wait-timeout 0)

    ;; Mark run2 as NOT promotion-complete, so run3 will wait for it
    (with-transaction ()
      (setf (promotion-complete-p run2) nil))

    ;; Create run3 with commit "a3" which has parent "a2"
    (let* ((run3 (make-run :commit-hash "a3"
                           :branch "master"
                           :branch-hash "a3"))
           (wait-for-run-called-with nil))

      ;; Mock the wait-for-run function to capture what happens
      ;; when the parent-not-ready condition is handled
      (cl-mock:with-mocks ()
        (cl-mock:if-called 'screenshotbot/api/promote::wait-for-run
                           (lambda (channel commit &optional amount unit)
                             (setf wait-for-run-called-with
                                   (list channel commit amount unit))
                             ;; After being called, mark run2 as complete to prevent infinite recursion
                             (with-transaction ()
                               (setf (promotion-complete-p run2) channel))
                             ;; Return t to indicate parent was found
                             t))

        ;; This should trigger the parent-not-ready condition
        ;; which should be caught by handler-case and call wait-for-run
        ;; with wait-timeout of 1 and unit :minute
        (%maybe-promote-run run3 channel :wait-timeout 1)

        ;; Verify that wait-for-run was called with the correct arguments
        (is-true wait-for-run-called-with
                 "wait-for-run should have been called via the handler-case")

        ;; Verify the arguments: channel, parent-commit "a2", amount 1, unit :minute
        (when wait-for-run-called-with
          (destructuring-bind (chan commit amount unit) wait-for-run-called-with
            (is (eql channel chan) "Channel should match")
            (is (equal "a2" commit) "Parent commit should be a2")
            (is (eql 1 amount) "Wait timeout should be 1")
            (is (eql :minute unit) "Unit should be :minute")))))))




