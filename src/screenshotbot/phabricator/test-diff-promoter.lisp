;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/phabricator/test-diff-promoter
  (:use #:cl
        #:fiveam)
  (:import-from #:screenshotbot/promote-api
                #:plugin-promoter)
  (:import-from #:screenshotbot/phabricator/plugin
                #:phabricator-plugin)
  (:import-from #:screenshotbot/phabricator/diff-promoter
                #:diff-base-revision
                #:phabricator-promoter)
  (:import-from #:screenshotbot/phabricator/plugin
                #:phab-instance-for-company)
  (:import-from #:util/phabricator/conduit
                #:call-conduit
                #:phab-instance)
  (:import-from #:fiveam-matchers/core
                #:has-typep
                #:assert-that)
  (:import-from #:screenshotbot/phabricator/builds
                #:*build-info-index*
                #:build-info)
  (:import-from #:util/store
                #:with-test-store)
  (:import-from #:screenshotbot/model/recorder-run
                #:make-recorder-run
                #:recorder-run)
  (:import-from #:screenshotbot/abstract-pr-promoter
                #:pr-merge-base
                #:push-remote-check
                #:promoter-pull-id)
  (:import-from #:screenshotbot/model/company
                #:company)
  (:local-nicknames (#:a #:alexandria)))
(in-package :screenshotbot/phabricator/test-diff-promoter)


(util/fiveam:def-suite)

(def-fixture state ()
  (let ((*build-info-index* (make-hash-table :test #'equal)))
   (with-test-store ()
     (cl-mock:with-mocks ()
       (let ((promoter (make-instance 'phabricator-promoter))
             (company (make-instance 'company)))
         (&body))))))

(def-fixture diff-base (&key conduit-error)
  (let ((conduit-calls 0)
        (phab (make-instance 'phab-instance :url "https://phab.example.com"
                                            :api-key "dummy")))
    (cl-mock:if-called 'phab-instance-for-company
                       (lambda (c)
                         (declare (ignore c))
                         phab))
    (cl-mock:if-called 'call-conduit
                       (lambda (phab name params)
                         (declare (ignore phab params))
                         (incf conduit-calls)
                         (when conduit-error
                           (error "conduit is down"))
                         (assert (equal "differential.diff.search" name))
                         (json:decode-json-from-string
                          (uiop:read-file-string
                           (asdf:system-relative-pathname
                            :screenshotbot
                            "phabricator/fixture/diff-search.json")))))
    (let ((run (make-recorder-run
                :company company
                :commit-hash "ffff0000"
                :merge-base "client0000"
                :phabricator-diff-id 39196)))
      (&body))))

(test plugin-promoter-happy-path
  (with-fixture state ()
   (assert-that
    (plugin-promoter (make-instance 'phabricator-plugin))
    (has-typep 'phabricator-promoter))))

(test promoter-pull-id-for-phabricator
  (with-fixture state ()
    (make-instance 'build-info
                   :company company
                   :diff 20
                   :revision 5)
    (let ((run (make-recorder-run
                :company company
                :phabricator-diff-id "20")))
      (is (eql 5 (promoter-pull-id promoter run))))))

(test push-remote-check-succeeds-quietly-if-no-diff-id-is-presnt
  (with-fixture state ()
    (let ((run (make-recorder-run
                :commit-hash "abcd"
                :company company
                :phabricator-diff-id nil))
          (check (make-instance 'screenshotbot/abstract-pr-promoter::check
                                :sha "abcd"
                                :status :accepted
                                :key "test-check"
                                :title "Test Check")))
      (finishes
        (push-remote-check promoter run check)))))

(test diff-base-revision-reads-the-conduit-response
  (with-fixture state ()
    (with-fixture diff-base ()
      (is (equal "abcd0000" (diff-base-revision phab 39196))))))

(test pr-merge-base-uses-the-diff-base
  (with-fixture state ()
    (with-fixture diff-base ()
      (is (equal "abcd0000" (pr-merge-base promoter run)))
      (is (equal "abcd0000" (pr-merge-base promoter run)))
      (is (eql 1 conduit-calls)))))

(test pr-merge-base-falls-back-if-conduit-fails
  (with-fixture state ()
    (with-fixture diff-base (:conduit-error t)
      (is (equal "client0000" (pr-merge-base promoter run)))
      (is (equal "client0000" (pr-merge-base promoter run)))
      (is (eql 1 conduit-calls)))))

(test pr-merge-base-without-a-diff-id
  (with-fixture state ()
    (with-fixture diff-base ()
      (let ((run (make-recorder-run
                  :company company
                  :commit-hash "ffff0000"
                  :merge-base "client0000")))
        (is (equal "client0000" (pr-merge-base promoter run)))
        (is (eql 0 conduit-calls))))))

(test pr-merge-base-with-a-string-diff-id
  (with-fixture state ()
    (with-fixture diff-base ()
      (let ((run (make-recorder-run
                  :company company
                  :commit-hash "ffff0000"
                  :merge-base "client0000"
                  :phabricator-diff-id "39196")))
        (is (equal "abcd0000" (pr-merge-base promoter run)))))))
