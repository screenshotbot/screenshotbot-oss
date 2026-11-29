;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/model/test-recorder-run
  (:use #:cl
        #:fiveam)
  (:import-from #:screenshotbot/model/recorder-run
                #:bulk-delete-runs
                #:recorder-run-base-branch
                #:%base-branch
                #:recorder-run-base-branch-hash
                #:%base-branch-hash
                #:recorder-run-channel
                #:recorder-run-directory
                #:recorder-run-company
                #:tx-populate-run-id
                #:recorder-run-id
                #:find-run-by-run-id
                #:%override-commit-hash
                #:override-commit-hash
                #:recorder-run-uname
                #:delete-old-unchanged-runs
                #:%run-build-url
                #:run-build-url
                #:clean-up-old-shards
                #:find-shards
                #:shard
                #:unchanged-run-other-commit
                #:unchanged-run
                #:runs-for-channel
                #:delete-run
                #:runs-for-company
                #:recorder-run-author
                #:%author
                #:assert-no-loops
                #:runs-for-tag
                #:make-recorder-run
                #:recorder-run-flags
                #:backfill-run-flags
                #:use-plain-string-for-override-commit-hash
                #:+explicit-merge-base+
                #:explicit-merge-base-p
                #:pull-request-id
                #:transient-promotion-log
                #:promotion-log
                #:recorder-run
                #:push-run-warning
                #:recorder-run-warnings
                #:%recorder-run-warnings
                #:not-fast-forward-promotion-warning
                #:%run
                #:%runs-for-override-commit-hash)
  (:import-from #:util/store
                #:with-test-store)
  (:import-from #:fiveam-matchers/core
                #:is-equal-to
                #:equal-to
                #:has-typep
                #:assert-that)
  (:import-from #:bknr.datastore
                #:delete-object
                #:class-instances
                #:with-transaction)
  (:import-from #:bknr.datastore
                #:blob-pathname)
  (:import-from #:fiveam-matchers/lists
                #:contains-in-any-order
                #:has-item
                #:contains)
  (:import-from #:screenshotbot/user-api
                #:user
                #:recorder-previous-run
                #:recorder-run-commit
                #:channel)
  (:import-from #:fiveam-matchers/has-length
                #:has-length)
  (:import-from #:screenshotbot/model/channel
                #:production-run-for)
  (:import-from #:screenshotbot/model/company
                #:find-or-create-channel
                #:company)
  (:import-from #:screenshotbot/model/api-key
                #:api-key)
  (:import-from #:auth/viewer-context
                #:api-viewer-context)
  (:import-from #:fiveam-matchers/described-as
                #:described-as)
  (:import-from #:core/api/model/api-key
                #:cli-api-key)
  (:import-from #:screenshotbot/model/constant-string
                #:constant-string)
  (:import-from #:util/store/slot-subsystem
                #:externalized-slot-value)
  (:local-nicknames (#:a #:alexandria)))
(in-package :screenshotbot/model/test-recorder-run)

(util/fiveam:def-suite)

(def-fixture state (&key (api-key-roles :both))
  (dolist (api-key-roles
           (ecase api-key-roles
             (:both
              '(gk:enable gk:disable))
             (:disable
              '(gk:disable))
             (:enable
              '(gk:enable))))
    (with-test-store ()
      (gk:create :api-key-roles)
      (funcall api-key-roles :api-key-roles)
      (let* ((run (make-recorder-run))
             (company (make-instance 'company))
             (promotion-log (make-instance 'promotion-log)))
        (&body)))))


(test promotion-log-for-new
  (with-fixture state ()
    (assert-that (promotion-log run)
                 (has-typep 'transient-promotion-log))
    (is (pathnamep
         (blob-pathname (promotion-log run))))))

(test pull-request-id
  (with-fixture state ()
    (let ((run2 (make-recorder-run
                 :pull-request "https://foo/bar/20")))
      (is (eql nil (pull-request-id run)))
      (is (eql 20 (pull-request-id run2))))))

(test pull-request-id-with-bad-urls
  (with-fixture state ()
    (let ((run2 (make-recorder-run
                 :pull-request "https://foo/bar/")))
      (is (eql nil (pull-request-id run2))))
    (let ((run2 (make-recorder-run
                 :pull-request "https://foo/bar")))
      (is (eql nil (pull-request-id run2))))))

(test maintains-channel-runs
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run (make-recorder-run
                 :commit-hash "bleh2"
                 :channel channel
                 :trunkp t)))
      (assert-that (production-run-for channel :commit "car")
                   (has-length 0))
      (assert-that (fset:convert 'list (runs-for-channel channel))
                   (contains run))
      (assert-that (production-run-for channel :commit "bleh2")
                   (is-equal-to run))
      (bknr.datastore:delete-object run)
      (assert-that (fset:convert 'list (runs-for-channel channel))
                   (has-length 0))
      (assert-that (production-run-for channel :commit "bleh2")
                   (has-length 0)))))

(test if-commit-is-not-present-try-override-commit
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run (make-recorder-run
                 :company company
                 :override-commit-hash "bleh")))
      (is (equal "bleh" (recorder-run-commit run))))))

(test override-commit-hash-is-stored-as-a-plain-string
  (with-fixture state ()
    (let ((run (make-recorder-run
                :company company
                :override-commit-hash "bleh")))
      (is (typep (%override-commit-hash run) 'string))
      (is (equal "bleh" (override-commit-hash run))))))

(test override-commit-hash-can-still-be-a-constant-string
  "Runs created before override-commit-hash went back to being a plain
string still hold a constant-string."
  (with-fixture state ()
    (let ((run (make-recorder-run
                :company company)))
      (setf (%override-commit-hash run) (constant-string "bleh"))
      (is (equal "bleh" (override-commit-hash run)))
      (is (equal "bleh" (recorder-run-commit run))))))

(test if-both-commit-and-override-commit-is-not-present
  "Then we return nil without failing"
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run (make-recorder-run
                 :company company)))
      (is (equal nil (recorder-run-commit run))))))

(test finding-runs-by-tags
  (with-fixture state ()
    (let* ((company2 (make-instance 'company))
           (run1 (make-recorder-run
                     :company company
                     :tags (list "foo" "bar")))
           (run2 (make-recorder-run
                  :company company
                  :tags (list "bar")))
           (run3 (make-recorder-run
                  :company company))
           (run4 (make-recorder-run
                  :company company2
                  :tags (list "foo"))))
      (assert-that (runs-for-tag company "foo")
                   (contains run1))
      (assert-that (runs-for-tag company "bar")
                   (has-item run1)
                   (has-item run2)))))

(test assert-no-loops
  (with-fixture state ()
    (let ((run (make-recorder-run
                :previous-run (make-recorder-run
                               :previous-run (make-recorder-run
                                              :previous-run nil)))))
      (finishes (assert-no-loops run))
      (setf (recorder-previous-run (recorder-previous-run (recorder-previous-run run)))
            run)
      (signals simple-error
        (assert-no-loops run)))
    (let ((run (make-recorder-run
                :previous-run (make-recorder-run
                               :previous-run nil))))
      (finishes (assert-no-loops run)))))

(test unbound-slot-for-author
  (with-fixture state ()
    (let ((run (make-recorder-run)))
      (slot-makunbound run '%author)
      (is (eql nil (recorder-run-author run))))))


(test base-branch-happy-path
  (with-fixture state ()
    (is (eql nil (recorder-run-base-branch (make-recorder-run))))
    (is (equal "parent-pr"
               (recorder-run-base-branch
                (make-recorder-run :base-branch "parent-pr"))))))

(test unbound-slot-for-base-branch
  "This is the state of existing runs after a hot reload"
  (with-fixture state ()
    (let ((run (make-recorder-run :base-branch "parent-pr")))
      (slot-makunbound run '%base-branch)
      (is (eql nil (recorder-run-base-branch run))))))

(test base-branch-hash-happy-path
  (with-fixture state ()
    (is (eql nil (recorder-run-base-branch-hash (make-recorder-run))))
    (let ((run (make-recorder-run :base-branch-hash "abcd")))
      (is (equal "abcd" (recorder-run-base-branch-hash run)))
      ;; The state of existing runs after a hot reload
      (slot-makunbound run '%base-branch-hash)
      (is (eql nil (recorder-run-base-branch-hash run))))))

(test delete-run-happy-path
  (with-fixture state ()
    (let ((run (make-recorder-run :company company)))
      (assert-that (fset:convert 'list (runs-for-company company))
                   (contains run))
      (delete-run run)
      (assert-that (fset:convert 'list (runs-for-company company))
                   (contains))
      (finishes
        (delete-run run)))))

(test bulk-delete-runs-happy-path
  (with-fixture state ()
    (let ((run (make-recorder-run :company company)))
      (assert-that (fset:convert 'list (runs-for-company company))
                   (contains run))
      (bulk-delete-runs (list run))
      (assert-that (fset:convert 'list (runs-for-company company))
                   (contains))
      (finishes
        (delete-run run)))))

(test bulk-delete-runs-can-be-replayed-from-the-transaction-log
  "bulk-delete-runs goes through tx-bulk-mapc, which records the name
of the function in the transaction log."
  (tmpdir:with-tmpdir (dir)
    (let (run-id)
      (with-test-store (:dir dir)
        (let* ((company (make-instance 'company))
               (run (make-recorder-run :company company)))
          (bulk-delete-runs (list run))
          (is (null (recorder-run-company run)))
          (setf run-id (bknr.datastore:store-object-id run))))
      (with-test-store (:dir dir)
        (is (null (recorder-run-company
                   (bknr.datastore:store-object-with-id run-id))))))))

(test runs-for-company-happy-path
  (with-fixture state ()
    (is (fset:equal? (fset:empty-set)
                     (runs-for-company company)))
    (let ((run (make-recorder-run :company company)))
      (is (fset:equal? (fset:with (fset:empty-set) run)
                       (runs-for-company company))))))


(test can-save-and-restore-unchanged-runs
  (tmpdir:with-tmpdir (dir)
    (with-test-store (:dir dir)
      (make-instance 'unchanged-run
                     :commit "foo"
                     :other-commit "bar"
                     :channel (find-or-create-channel (make-instance 'company) "bleh" ))
      (bknr.datastore:snapshot))
    (with-test-store (:dir dir)
      (is (equal "bar"
                 (unchanged-run-other-commit (car
                                              (class-instances 'unchanged-run))))))))


(test can-save-and-restore-recorder-runs
  (tmpdir:with-tmpdir (dir)
    (with-test-store (:dir dir)
      (make-recorder-run
       :commit-hash "foo"
       :channel (find-or-create-channel (make-instance 'company) "bleh"))
      (bknr.datastore:snapshot))
    (with-test-store (:dir dir)
      (is (equal "foo"
                 (recorder-run-commit (car
                                       (class-instances 'recorder-run))))))))

(test can-replay-transaction-logs-with-removed-initargs
  "Older transaction logs create recorder-runs with initargs for slots
that are now transient or removed."
  (tmpdir:with-tmpdir (dir)
    (with-test-store (:dir dir)
      (make-recorder-run
       :commit-hash "foo"
       :channel (find-or-create-channel (make-instance 'company) "bleh")
       :release-branch-p t
       :cleanp t
       :activep nil))
    (with-test-store (:dir dir)
      (is (equal "foo"
                 (recorder-run-commit (car
                                       (class-instances 'recorder-run))))))))

(test api-viewer-context-can-only-see-runs-in-the-company
  (with-fixture state ()
    (let* ((other-company (make-instance 'company))
           (user (make-instance 'user))
           (api-key (make-instance 'api-key
                                   :user user
                                   :permissions '(:full)
                                   :company other-company))
           (other-channel (make-instance 'channel
                                         :company other-company))
           (other-run (make-recorder-run
                       :channel other-channel
                       :company other-company))
           (channel (make-instance 'channel
                                         :company company))
           (run (make-recorder-run
                       :channel channel
                       :company company)))
      (roles:ensure-has-role company user 'roles:standard-member)
      (roles:ensure-has-role other-company user 'roles:standard-member)
      (assert-that
       (auth:can-viewer-view
        (make-instance
         'api-viewer-context
         :user user
         :api-key (make-instance 'api-key
                                 :user user
                                 :permissions '(:full)
                                 :company other-company))
        other-run)
       (described-as "Can view runs in the same company"
         (is-equal-to t)))
      (assert-that
       (auth:can-viewer-view
        (make-instance
         'api-viewer-context
         :user user
         :api-key api-key)
        run)
       (described-as "Cannot view runs in the other company"
         (is-equal-to nil))))))

(def-fixture can-viewer-view-fixture (&key (permissions '(:ci)))
  (let* ((channel (make-instance 'channel :company company))
           (user (make-instance 'user))
           (run (make-recorder-run
                 :channel channel
                 :company company))
           (api-key (make-instance 'api-key
                                   :permissions permissions
                                   :user user
                                   :company company)))
      (roles:ensure-has-role company user 'roles:standard-member)
    (&body)))

(test api-viewer-context-cant-view-run-if-only-ci-permissions
  (with-fixture state (:api-key-roles :enable)
    (with-fixture can-viewer-view-fixture ()
      (assert-that
       (auth:can-viewer-view
        (make-instance
         'api-viewer-context
         :user user
         :api-key api-key)
        run)
       (is-equal-to nil)))))

(test api-viewer-context-can-view-if-full-permissions
  (with-fixture state (:api-key-roles :enable)
    (with-fixture can-viewer-view-fixture (:permissions '(:full))
      (assert-that
       (auth:can-viewer-view
        (make-instance
         'api-viewer-context
         :user user
         :api-key api-key)
        run)
       (is-equal-to t)))))


(test api-viewer-context-can-view-if-gk-is-disabled
  (with-fixture state (:api-key-roles :disable)
    (with-fixture can-viewer-view-fixture ()
      (assert-that
       (auth:can-viewer-view
        (make-instance
         'api-viewer-context
         :user user
         :api-key api-key)
        run)
       (is-equal-to t)))))

(test api-viewer-context-can-view-runs-from-cli-api-key
  (with-fixture state (:api-key-roles :enable)
    (with-fixture can-viewer-view-fixture ()
      (let ((api-key (make-instance 'cli-api-key
                                    :user user
                                    :company company)))
        (assert-that
         (auth:can-viewer-view
          (make-instance
           'api-viewer-context
           :user user
           :api-key api-key)
          run)
         (is-equal-to t))))))

(test lookup-shards
  (with-fixture state ()
    (let* ((company-2 (make-instance 'company))
           (channel (make-instance 'channel
                                   :company company))
           (channel-2 (make-instance 'channel
                                     :company company-2)))
      (make-instance 'shard
                     :channel channel-2
                     :key "foo")
      (make-instance 'shard
                     :channel channel
                     :key "foo")
      (make-instance 'shard
                     :channel channel
                     :key "foo")
      (make-instance 'shard
                     :channel channel                     
                     :key "bar")
      (assert-that (find-shards channel "foo")
                   (has-length 2)))))

(test clean-up-old-shards
  (with-fixture state ()
   (let ((shard1 (make-instance 'shard
                                :ts 100))
         (shard2 (make-instance 'shard)))
     (clean-up-old-shards)
     (assert-that (class-instances 'shard)
                  (contains shard2)))))


(test build-url-for-recorder-run
  (with-fixture state ()
    (let* ((company (make-instance 'company))
           (channel (make-instance 'channel
                                   :company company))
           (run (make-recorder-run
                 :channel channel
                 :screenshots nil
                 :build-url "foobar")))
      (is (equal "foobar" (run-build-url run)))
      (is (typep (%run-build-url run) 'constant-string)))))

(test delete-old-unchanged-runs
  (with-fixture state ()
    (let* ((now 1000000000)
           (one (make-instance 'unchanged-run :created-at 1000000))
           (two (make-instance 'unchanged-run :created-at 2000000))
           (three (make-instance 'unchanged-run :created-at 999999000))
           (four (make-instance 'unchanged-run :created-at 999999999)))
      (delete-old-unchanged-runs :now now)
      (assert-that (bknr.datastore:class-instances 'unchanged-run)
                   (contains-in-any-order
                    three four)))))

(test uname
  (with-fixture state ()
    (let ((one (make-recorder-run
                :metadata `(("foo" . "bar")
                            ("uname" . "carbar")))))
      (is (equal "carbar"
                 (recorder-run-uname one))))))

(test push-run-warning-sets-run-slot
  (with-fixture state ()
    (push-run-warning run 'not-fast-forward-promotion-warning)
    (let ((warning (first (recorder-run-warnings run))))
      (is (not (null warning)))
      (is (eq run (slot-value warning '%run))))))

(test push-run-warning-does-not-write-the-deprecated-list
  (with-fixture state ()
    (push-run-warning run 'not-fast-forward-promotion-warning)
    (is (eql nil (%recorder-run-warnings run)))
    (assert-that (recorder-run-warnings run)
                 (has-length 1))))

(test recorder-run-warnings-reads-from-index
  (with-fixture state ()
    (let ((one (make-instance 'not-fast-forward-promotion-warning :run run))
          (two (make-instance 'not-fast-forward-promotion-warning :run run)))
      (make-instance 'not-fast-forward-promotion-warning
                     :run (make-recorder-run))
      (is (equal (list two one)
                 (recorder-run-warnings run))))))

(test recorder-run-warnings-is-empty-by-default
  (with-fixture state ()
    (is (eql nil (recorder-run-warnings run)))))

(test flags-is-zero-by-default
  (with-fixture state ()
    (is (eql 0 (recorder-run-flags run)))))

(test flags-can-be-set
  (with-fixture state ()
    (let ((run (make-recorder-run :flags 5)))
      (is (eql 5 (recorder-run-flags run)))
      (setf (recorder-run-flags run) 3)
      (is (eql 3 (recorder-run-flags run))))))

(test explicit-merge-base-p
  (with-fixture state ()
    (is-false (explicit-merge-base-p run))
    (is-true (explicit-merge-base-p
              (make-recorder-run :flags +explicit-merge-base+)))
    (is-true (explicit-merge-base-p
              (make-recorder-run :flags (logior 2 +explicit-merge-base+))))
    (is-false (explicit-merge-base-p
               (make-recorder-run :flags 2)))
    (slot-makunbound run 'screenshotbot/model/recorder-run::flags)
    (is-false (explicit-merge-base-p run))))

(test backfill-run-flags
  (with-fixture state ()
    (let ((run-with-flags (make-recorder-run :flags 5)))
      (slot-makunbound run 'screenshotbot/model/recorder-run::flags)
      (backfill-run-flags)
      (is (eql 0 (recorder-run-flags run)))
      (is (eql 5 (recorder-run-flags run-with-flags))))))

(test use-plain-string-for-override-commit-hash
  (with-fixture state ()
    (let ((old-run (make-recorder-run
                    :company company))
          (new-run (make-recorder-run
                    :company company
                    :override-commit-hash "new")))
      (setf (%override-commit-hash old-run) (constant-string "old"))
      (use-plain-string-for-override-commit-hash)
      (is (typep (%override-commit-hash old-run) 'string))
      (is (equal "old" (override-commit-hash old-run)))
      (is (equal "new" (override-commit-hash new-run)))
      (is (eql nil (%override-commit-hash run)))
      (finishes
        (use-plain-string-for-override-commit-hash))
      (is (equal "old" (override-commit-hash old-run))))))

(test find-run-by-run-id
  (with-fixture state ()
    (let ((run (make-recorder-run
                :company company)))
      (is (eql run (find-run-by-run-id
                    company
                    1 #| since this is the first run |#))))))

(test tx-populate-run-id
  (with-fixture state ()
    (let ((run1 (make-recorder-run
                 :company company))
          (run2 (make-recorder-run
                 :run-id 22
                 :company company))
          (run3 (make-recorder-run)))
      (tx-populate-run-id (list run1 run2 run3))
      (is (eql 1 (recorder-run-id run1))))))


(test commit-map-serialized-index
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run1 (make-recorder-run
                  :channel channel
                  :commit-hash "abcd"
                  :screenshots nil)))
      (is (fset:equal?
           (fset:convert 'fset:map
                         `(("abcd" . ,(fset:convert 'fset:set (list run1)))))
           (externalized-slot-value channel '%r::commit-map))))))

(test commit-map-serialized-index-multiple-runs
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run1 (make-recorder-run
                  :channel channel
                  :commit-hash "abcd"
                  :screenshots nil))
           (run2 (make-recorder-run
                  :channel channel
                  :commit-hash "carbar"
                  :screenshots nil)))
      (is (fset:equal?
           (fset:convert 'fset:map
                         `(("abcd" . ,(fset:convert 'fset:set (list run1)))
                           ("carbar" . ,(fset:convert 'fset:set (list run2)))))
           (externalized-slot-value channel '%r::commit-map))))))

(test commit-map-serialized-index-always-picks-everything
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run1 (make-recorder-run
                  :channel channel
                  :commit-hash "abcd"
                  :screenshots nil))
           (run2 (make-recorder-run
                  :channel channel
                  :commit-hash "abcd"
                  :screenshots nil)))
      (is (fset:equal?
           (fset:convert 'fset:map
                         `(("abcd" . ,(fset:convert 'fset:set (list run1 run2)))))
           (externalized-slot-value channel '%r::commit-map))))))

(test delete-run-removes-from-commit-map
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run1 (make-recorder-run
                  :channel channel
                  :commit-hash "abcd"
                  :screenshots nil))
           (run2 (make-recorder-run
                  :channel channel
                  :commit-hash "abcd"
                  :screenshots nil)))
      (is (fset:equal?
           (fset:convert 'fset:map
                         `(("abcd" . ,(fset:convert 'fset:set (list run1 run2)))))
           (externalized-slot-value channel '%r::commit-map)))
      (bknr.datastore:delete-object run2)
      (is (fset:equal?
           (fset:convert 'fset:map
                         `(("abcd" . ,(fset:convert 'fset:set (list run1)))))
           (externalized-slot-value channel '%r::commit-map))))))

(test maintains-run-id-map
  (with-fixture state ()
    (let* ((run1 (make-recorder-run
                  :company company
                  :screenshots nil)))
      (is (fset:equal?
           (fset:convert 'fset:map
                         `((1 . ,run1)))
           (externalized-slot-value company '%r::run-id-map))))))

(test maintains-run-id-map-for-two-runs
  (with-fixture state ()
    (let* ((run1 (make-recorder-run
                  :company company
                  :screenshots nil))
           (run2 (make-recorder-run
                  :company company
                  :screenshots nil))
           (run3 (make-recorder-run
                  :company (make-instance 'company)
                  :screenshots nil)))
      (is (fset:equal?
           (fset:convert 'fset:map
                         `((1 . ,run1)
                           (2 . ,run2)))
           (externalized-slot-value company '%r::run-id-map))))))

(test deletes-from-run-id-map
  (with-fixture state ()
    (let* ((run1 (make-recorder-run
                  :company company
                  :screenshots nil))
           (run2 (make-recorder-run
                  :company company
                  :screenshots nil))
           (run3 (make-recorder-run
                  :company (make-instance 'company)
                  :screenshots nil)))
      (delete-object run1)
      (is (fset:equal?
           (fset:convert 'fset:map
                         `((2 . ,run2)))
           (externalized-slot-value company '%r::run-id-map))))))

(test deletes-from-run-id-map-when-company-is-set-to-NIL
  (with-fixture state ()
    (let* ((run1 (make-recorder-run
                  :company company
                  :screenshots nil))
           (run2 (make-recorder-run
                  :company company
                  :screenshots nil))
           (run3 (make-recorder-run
                  :company (make-instance 'company)
                  :screenshots nil)))
      (setf (recorder-run-company run1) nil)
      (is (fset:equal?
           (fset:convert 'fset:map
                         `((2 . ,run2)))
           (externalized-slot-value company '%r::run-id-map))))))


(test recorder-run-directory
  (with-fixture state ()
    (let* ((run1 (make-recorder-run
                  :company company
                  :screenshots nil)))
      (is (eql nil (recorder-run-directory run1)))
      (setf (recorder-run-directory run1) "/foo/bar/")
      (is (equal "/foo/bar/" (recorder-run-directory run1))))))

(test recorder-run-directory-set-with-directory-keyword
  (with-fixture state ()
    (let* ((run1 (make-recorder-run
                  :company company
                  :screenshots nil
                  :directory "/foo/bar/")))
      (is (equal "/foo/bar/" (recorder-run-directory run1))))))


(test make-recorder-run-should-not-take-stupid-args
  (with-fixture state ()
    (signals #+lispworks conditions:unknown-keyword-error #-lispworks error
     (make-recorder-run
      :company company
      :screenshots nil
      :stupid-non-existant-arg nil))))

(test maintains-persisted-channel-runs
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (other-channel (make-instance 'channel))
           (run1 (make-recorder-run
                  :channel channel
                  :screenshots nil))
           (run2 (make-recorder-run
                  :channel channel
                  :screenshots nil))
           (run3 (make-recorder-run
                  :channel other-channel
                  :screenshots nil)))
      (assert-that (fset:convert 'list (runs-for-channel channel))
                   (contains run1 run2))
      (assert-that (fset:convert 'list (runs-for-channel other-channel))
                   (contains run3)))))

(test deletes-from-persisted-channel-runs
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (run1 (make-recorder-run
                  :channel channel
                  :screenshots nil))
           (run2 (make-recorder-run
                  :channel channel
                  :screenshots nil)))
      (delete-object run1)
      (assert-that (fset:convert 'list (runs-for-channel channel))
                   (contains run2)))))

(test persisted-channel-runs-when-channel-is-changed
  (with-fixture state ()
    (let* ((channel (make-instance 'channel))
           (other-channel (make-instance 'channel))
           (run1 (make-recorder-run
                  :channel channel
                  :screenshots nil))
           (run2 (make-recorder-run
                  :channel channel
                  :screenshots nil)))
      (with-transaction ()
        (setf (recorder-run-channel run1) other-channel))
      (assert-that (fset:convert 'list (runs-for-channel channel))
                   (contains run2))
      (assert-that (fset:convert 'list (runs-for-channel other-channel))
                   (contains run1))
      (with-transaction ()
        (setf (recorder-run-channel run2) nil))
      (is (fset:empty? (runs-for-channel channel))))))

(test persisted-channel-runs-is-empty-for-new-channel
  (with-fixture state ()
    (is (fset:empty? (runs-for-channel (make-instance 'channel))))))

(test override-commit-hash-index
  (with-fixture state ()
    (let ((run1 (make-recorder-run
                 :company company
                 :override-commit-hash "head"))
          (run2 (make-recorder-run
                 :company company
                 :override-commit-hash "head")))
      (make-recorder-run
       :company company
       :override-commit-hash "other-head")
      (assert-that (%runs-for-override-commit-hash "head")
                   (contains-in-any-order run1 run2))
      (is (eql nil (%runs-for-override-commit-hash "missing")))
      (is (eql nil (%runs-for-override-commit-hash nil))))))

(test override-commit-hash-index-after-delete
  (with-fixture state ()
    (let ((run1 (make-recorder-run
                 :company company
                 :override-commit-hash "head"))
          (run2 (make-recorder-run
                 :company company
                 :override-commit-hash "head")))
      (delete-object run1)
      (assert-that (%runs-for-override-commit-hash "head")
                   (contains run2)))))

(test override-commit-hash-index-after-migrating-to-plain-strings
  (with-fixture state ()
    (let ((run (make-recorder-run
                :company company)))
      (setf (%override-commit-hash run) (constant-string "old"))
      (is (eql nil (%runs-for-override-commit-hash "old")))
      (use-plain-string-for-override-commit-hash)
      (assert-that (%runs-for-override-commit-hash "old")
                   (contains run)))))
