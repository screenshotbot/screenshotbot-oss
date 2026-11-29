;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(uiop:define-package :screenshotbot/model/recorder-run
  (:use #:cl
        #:alexandria
        #:screenshotbot/model/core
        #:screenshotbot/model/view)
  (:nicknames #:%r)
  (:import-from #:bknr.datastore
                #:in-transaction-p
                #:deftransaction
                #:class-instances
                #:persistent-class
                #:with-transaction
                #:store-object-id
                #:store-object
                #:store-objects-with-class)
  (:import-from #:util
                #:object-with-oid)
  (:import-from #:screenshotbot/user-api
                #:user
                #:recorder-run-screenshots
                #:recorder-run-channel
                #:recorder-previous-run
                #:pull-request-url
                #:recorder-run-commit
                #:activep)
  (:import-from #:util/store
                #:location-for-oid
                #:with-class-validation)
  (:import-from #:util/object-id
                #:oid
                #:oid-array)
  (:import-from #:screenshotbot/model/view
                #:can-edit)
  (:import-from #:alexandria
                #:remove-from-plist
                #:when-let)
  (:import-from #:screenshotbot/model/core
                #:ensure-slot-boundp
                #:non-root-object)
  (:import-from #:util/store/store
                #:nsort-store-objects
                #:validate-index-values
                #:defindex)
  (:import-from #:util/store/fset-index
                #:fset-unique-index
                #:fset-many-to-many-index
                #:fset-set-index)
  (:import-from #:util/store/store-migrations
                #:def-store-migration)
  (:import-from #:util/events
                #:push-event
                #:with-tracing)
  (:import-from #:util/misc
                #:?.)
  (:import-from #:auth/viewer-context
                #:viewer-context-api-key
                #:api-viewer-context
                #:viewer-context-user
                #:logged-in-viewer-context
                #:viewer-context)
  (:import-from #:util/store/simple-object-snapshot
                #:simple-object-snapshot)
  (:import-from #:core/api/model/api-key
                #:api-key-company
                #:api-key-user
                #:cli-api-key
                #:api-key-permissions)
  (:import-from #:util/cron
                #:def-cron)
  (:import-from #:screenshotbot/model/constant-string
                #:ensure-slot-constant-string
                #:ensure-slot-plain-string
                #:constant-string
                #:constant-string-string)
  (:import-from #:bknr.indices
                #:should-index-objects-for-class-p
                #:index-get
                #:hash-index)
  (:import-from #:screenshotbot/model/counter
                #:defcounter)
  (:import-from #:util/misc/lists
                #:with-batches)
  (:import-from #:util/store/slot-subsystem
                #:externalized-slot-value)
  (:import-from #:fset
                #:@)
  (:import-from #:easy-macros
                #:def-easy-macro)
  (:import-from #:util/store/unlikely-to-change-snapshot
                #:unlikely-to-change-mixin
                #:*unlikely-to-change*)
  (:import-from #:gatekeeper/gatekeeper
                #:defgk)
  ;; classes
  (:export #:promotion-log
           #:recorder-run
           #:unchanged-run)

  ;; methods
  (:export #:recorder-run-company
           #:recorder-run-merge-base
           #:phabricator-diff-id
           #:recorder-run-channel
           #:recorder-run-commit
           #:run-build-url
           #:github-repo
           #:activep
           #:screenshot-get-canonical ;; forward declaration
           #:cleanp
           #:promotion-complete-p
           #:recorder-previous-run
           #:finalize-promotion
           #:trunkp
           #:channel-runs
           #:promotion-log
           #:publicp
           #:active-run
           #:gitlab-merge-request-iid
           #:pull-request-url
           #:recorder-run-branch
           #:recorder-run-branch-hash
           #:recorder-run-commit
           #:create-github-issue-p
           #:recorder-run-screenshots
           #:master-branch)
  (:export
   #:periodic-job-p
   #:override-commit-hash
   #:unpromote-run
   #:pull-request-id
   #:compared-against
   #:compare-threshold
   #:compare-tolerance
   #:not-fast-forward-promotion-warning
   #:run-screenshot-map
   #:make-recorder-run
   #:runs-for-company
   #:recorder-run-work-branch
   #:recorder-run-base-branch
   #:recorder-run-base-branch-hash
   #:recorder-run-batch
   #:recorder-run-repo-url
   #:group-separator
   #:recorder-run-author
   #:abstract-run
   #:delete-run
   #:was-promoted-p
   #:find-shards
   #:shard-number
   #:shard-count
   #:shard-screenshots
   #:shard-key
   #:recorder-run-metadata
   #:recorder-run-flags
   #:+explicit-merge-base+
   #:explicit-merge-base-p
   #:recorder-run-uname
   #:find-run-by-run-id
   #:commit-map
   #:do-runs-for-company)
  (:local-nicknames (#:screenshot-map #:screenshotbot/model/screenshot-map)))
(in-package :screenshotbot/model/recorder-run)

(defgk :sharing-runs-allowed
  :enabledp t)

(with-class-validation ()
 (defclass promotion-log (bknr.datastore:blob)
   ()
   (:metaclass persistent-class)))

(defclass transient-promotion-log ()
  ((oid-array :initarg :oid-array
              :reader oid-array)))

(defvar *lock* (bt:make-lock))

(defindex +tags-index-v2+
  'fset-many-to-many-index
  :slot-name 'tags)

(defclass bknr-or-archived-run-mixin ()
  ()
  (:documentation "A class that's mixed into both RECORDER-RUN and ARCHIVED-RUN, so that
we can write methods that are generic to both."))

(defclass abstract-run (store-object)
  ()
  (:metaclass persistent-class))

(defmethod should-index-objects-for-class-p ((class (eql (find-class 'abstract-run))))
  nil)

(defindex +override-commit-hash-index+
  'hash-index
  :test #'equal
  :slot-name 'override-commit-hash)

(defindex +shard-key-index+
  'fset-set-index
  :slot-name '%key)

(with-class-validation ()
  (defclass shard (store-object)
    ((%screenshots :initarg :screenshots
                   :reader shard-screenshots)
     (%company :initarg :company
               :reader shard-company)
     (%key :initarg :key
           :reader shard-key
           :index +shard-key-index+
           :index-reader %shards-for-key)
     (%number :initarg :number
              :reader shard-number)
     (%count :initarg :count
             :reader shard-count)
     (%channel :initarg :channel
               :reader shard-channel)
     (%ts :initarg :ts
          :reader shard-ts))
    (:metaclass persistent-class)
    (:default-initargs :ts (get-universal-time)
                       :channel nil)))

(defun find-shards (channel key)
  (reverse ;; most recent first
   (loop for shard in (fset:convert 'list (%shards-for-key key))
         if (and
             (eql channel (shard-channel shard)))
           collect shard)))

(defcounter recorder-run-counter ())

(with-class-validation (:deleted-slots (screenshots cleanp activep release-branch-p))
  (defclass recorder-run (object-with-oid abstract-run
                          bknr-or-archived-run-mixin
                          unlikely-to-change-mixin)
    ((%run-id :initarg :run-id
              :reader recorder-run-id)
     (channel
      :initarg :channel
      :initform nil
      :relaxed-object-reference t
      :accessor recorder-run-channel)
     (company
      :initarg :company
      :initform nil
      :accessor recorder-run-company
      :documentation "Heads up! This can be NIL for deleted runs, which might be referenced from non-deleted reports (T1876)")
     (commit-hash
      :initarg :commit-hash
      :initform nil
      :accessor %recorder-run-commit)
     #+screenshotbot-oss
     (promotion-log
      :transient t
      :initform nil
      :accessor %promotion-log
      :documentation "Deprecated, unused. Transient so that older snapshots can still be
restored.")
     (build-url
      :initform nil
      :initarg :build-url
      :accessor %run-build-url)
     (github-repo
      :initform nil
      :initarg :github-repo
      :accessor github-repo
      :accessor recorder-run-repo-url)
     ;; OSS stores might still have snapshots older than store
     ;; version 44 that have these slots. Delete them once
     ;; *min-store-version* is >= 44.
     #+screenshotbot-oss
     (cleanp
      :transient t
      :initform nil
      :documentation "Deprecated, unused. Transient so that older snapshots can still be
restored.")
     #+screenshotbot-oss
     (activep
      :transient t
      :initform nil
      :documentation "Deprecated, unused: ACTIVEP is computed from the channel. Transient
so that older snapshots can still be restored.")
     (branch
      :initarg :branch
      :initform nil
      :accessor recorder-run-branch
      :documentation "The main branch. This is not the branch associated with the
    current pull request!")
     (work-branch
      :initarg :work-branch
      :initform nil
      :accessor recorder-run-work-branch
      :documentation "The branch we're currently working on, which might
    be the same as the main branch, or it might be the current pull
    request branch")
     (%base-branch
      :initarg :base-branch
      :initform nil
      :reader recorder-run-base-branch
      :documentation "The branch that the pull request is being merged into, if
    any. For stacked pull requests, this is different from the main
    branch. This slot will be unbound on older runs. (Don't add this to
    :default-initargs: those are recorded in the transaction log, and
    nodes that are still on the older code during a deploy can't apply
    them.)")
     (%base-branch-hash
      :initarg :base-branch-hash
      :initform nil
      :reader recorder-run-base-branch-hash
      :documentation "The commit hash of the base branch, as reported by the
    CI provider for the pull request. This slot will be unbound on
    older runs, and for the same reason as %BASE-BRANCH shouldn't be
    in :default-initargs.")
     ;; OSS stores might still have snapshots older than store
     ;; version 48 that have this slot. Delete it once
     ;; *min-store-version* is >= 48.
     #+screenshotbot-oss
     (release-branch-p
      :transient t
      :initform nil
      :documentation "Deprecated, unused: the API uses the release-branch-p on the DTO to
pick the branch, but nothing reads it back from the run. Transient so
that older snapshots can still be restored.")
     (branch-hash
      :initarg :branch-hash
      :initform nil
      :accessor %recorder-run-branch-hash
      :documentation "If a --branch is provided, this is the sha of the
    specified branch at the time of run. This might be different from
    the COMMIT-HASH, because the COMMIT-HASH might on, say a Pull
    Request (tied to the branch) or an ancestor of the branch.")
     (merge-base-hash
      :initform nil
      :initarg :merge-base
      :accessor %recorder-run-merge-base
      :documentation "The merge base between branch-hash and commit-hash")
     (pull-request
      :initarg :pull-request
      :initform nil
      :accessor %pull-request-url)
     (gitlab-merge-request-iid
      :initarg :gitlab-merge-request-iid
      :initform nil
      :reader gitlab-merge-request-iid)
     (phabricator-diff-id
      :initarg :phabricator-diff-id
      :initform nil
      :reader phabricator-diff-id)
     (previous-run
      :initform nil
      :initarg :previous-run
      :accessor recorder-previous-run
      :documentation "The previous *ACTIVE* run. Unpromoted runs aren't tracked on the channel, because often the reason it's unpromoted means that we don't understand if it belongs to the channel. If there are multile previous-runs for different branches, this will always point to the previous run on master branch.")
     (create-github-issue-p
      :initform nil
      :initarg :create-github-issue-p
      :accessor create-github-issue-p)
     (trunkp
      :initarg :trunkp
      :accessor trunkp
      :initform nil
      :documentation "whether this is tracking a production branch (as opposed to dev)")
     (periodic-job-p
      :initarg :periodic-job-p
      :initform nil
      :accessor periodic-job-p
      :documentation "Jobs that are done periodically, as opposed to for
    each commit. We will attempt to promote each run. This is mostly
    for taking screenshots of public websites.")
     ;; OSS stores might still have snapshots older than store
     ;; version 43 that have this slot. Delete it once
     ;; *min-store-version* is >= 43.
     #+screenshotbot-oss
     (screenshots
      :transient t
      :initform nil
      :documentation "Deprecated: the old list of screenshots, these days we generate them
from the map. This is transient so that older snapshots can still be
restored.")
     (%screenshot-map
      :initarg :screenshot-map
      :accessor run-screenshot-map)
     (promotion-complete-p
      :initform nil
      :accessor promotion-complete-p)
     (override-commit-hash
      :initform nil
      :initarg :override-commit-hash
      :accessor %override-commit-hash
      :index +override-commit-hash-index+
      :index-reader %runs-for-override-commit-hash
      :documentation "Override the pull request commit hash that will be
    used to update the Pull Request (either GitHub or Bitbucket)

New runs store a plain string. Older runs, snapshots and transaction
logs may still hold a CONSTANT-STRING, so read it through
OVERRIDE-COMMIT-HASH, which accepts both.

Indexed by +OVERRIDE-COMMIT-HASH-INDEX+. The index is keyed by the
slot's raw value, so a run still holding a CONSTANT-STRING (before the
version 51 migration) isn't found by its string. After a hot reload
that adds the index, existing runs aren't in it until the next
restart.")
     (%compare-threshold
      :initform nil
      :initarg :compare-threshold
      :accessor compare-threshold
      :documentation "The comparison threshold in terms of fraction of pixels changed. If
NIL or 0, this will use exact pixel comparisons.")
     (%compare-tolerance
      :initarg :compare-tolerance
      :accessor compare-tolerance)
     (flags
      :initarg :flags
      :accessor recorder-run-flags
      :documentation "Bit flags for the run, as an integer. There's no :initform: new runs
get 0 from :default-initargs, and the version 49 migration set it to 0
on older runs. It can still be unbound on live objects between the hot
reload and the next restart.")
     (%warnings
      :initform nil
      :reader %recorder-run-warnings
      :documentation "Deprecated: no longer written, and only read by the version 37
migration that backfills the %run slot on warnings. Warnings are looked
up through +run-warning-run-index+ instead, see recorder-run-warnings.

This can't be made transient until *min-store-version* >= 37: transient
slots are reset when a snapshot is restored, before migrations run, so
the version 37 migration would see an empty list.")
     (created-at
      :initform nil
      :accessor %created-at)
     (tags
      :initarg :tags
      :accessor recorder-run-tags
      :index +tags-index-v2+
      :index-reader %runs-for-tag)
     (batch :initform nil
            :initarg :batch
            :accessor recorder-run-batch
            :documentation "The batch object associated with this run")
     (%group-separator :initarg :group-separator
                       :reader group-separator)
     (%was-promoted-p :initarg :was-promoted-p
                      :accessor was-promoted-p
                      :documentation "Whether this was ever set as an active run for the run's channel,branch.")
     (%author :initarg :author
              :reader recorder-run-author
              :documentation "The author, or owner of this run. This will be used for logic to ensure that authors cannot review their own runs. See T1056.")
     (%metadata :initarg :metadata
                :reader recorder-run-metadata
                :documentation "An alist of metadata. The keys and values are both strings."))
    (:metaclass has-created-at)
    (:default-initargs :screenshot-map (error "need screenshot-map")
                       :compare-tolerance nil
                       :author nil
                       :metadata nil
                       :tags nil
                       :was-promoted-p nil
                       :flags 0)))

(defmethod should-index-objects-for-class-p ((class (eql (find-class 'recorder-run))))
  nil)

(defconstant +explicit-merge-base+ 1
  "Bit in RECORDER-RUN-FLAGS: the run's MERGE-BASE was given explicitly, so
it takes priority over the merge base the server computes from the
commit graph.")

(defun explicit-merge-base-p (run)
  "True if +EXPLICIT-MERGE-BASE+ is set on RUN. FLAGS can still be unbound
on live objects until the version 49 migration runs, so treat that as
no flags."
  (and (slot-boundp run 'flags)
       (logtest +explicit-merge-base+ (recorder-run-flags run))))

(defun recorder-run-uname (run)
  (assoc-value (recorder-run-metadata run)
               "uname" :test #'equal))

(defmethod pull-request-url ((self recorder-run))
  (constant-string-string (%pull-request-url self)))

(defmethod run-build-url ((self recorder-run))
  (constant-string-string (%run-build-url self)))

(defmethod recorder-run-commit ((self recorder-run))
  (constant-string-string (%recorder-run-commit self)))

(defmethod (setf recorder-run-commit) (val (self recorder-run))
  (setf (%recorder-run-commit self)
        (constant-string val)))

(defmethod recorder-run-branch-hash ((self recorder-run))
  (constant-string-string (%recorder-run-branch-hash self)))

(defmethod recorder-run-merge-base ((self recorder-run))
  (constant-string-string (%recorder-run-merge-base self)))

(defmethod override-commit-hash ((self recorder-run))
  (constant-string-string (%override-commit-hash self)))

(defmethod bknr.datastore:make-object-snapshot-v2 ((self recorder-run)
                                                   next-object-id)
  "TODO: delete"
  (call-next-method))

(defmethod recorder-run-author :around ((run recorder-run))
  (handler-case
      (call-next-method)
    (unbound-slot (e)
      nil)))

(defmethod recorder-run-base-branch :around ((run recorder-run))
  (when (slot-boundp run '%base-branch)
    (call-next-method)))

(defmethod recorder-run-base-branch-hash :around ((run recorder-run))
  (when (slot-boundp run '%base-branch-hash)
    (call-next-method)))

(defun assert-no-loops (recorder-run)
  (flet ((next (run)
           (when run
            (recorder-previous-run run))))
   (when recorder-run
     (labels ((work (slow fast)
                (cond
                  ((not fast)
                   ;; there's no loop here.
                   t)
                  ((eql slow fast)
                   (error "There's a loop in this run history at ~a" slow))
                  (t
                   (work (next slow)
                         (next (next fast)))))))
       (work recorder-run (next recorder-run))))))

(defindex +unchanged-run-index+
  'hash-index
  :test #'equal
  :slot-name 'commit)

(defmethod recorder-run-commit :around (run)
  (or
   (call-next-method)
   (override-commit-hash run)))

(with-class-validation ()
  (defclass unchanged-run (abstract-run
                           unlikely-to-change-mixin)
    ((commit :initarg :commit
             :reader unchanged-run-commit
             :index +unchanged-run-index+
             :index-reader %unchanged-runs-for-commit
             :reader recorder-run-commit)
     (other-commit :initarg :other-commit
                   :reader unchanged-run-other-commit
                   :documentation "The commit that this is going to be a copy of")
     (channel :initarg :channel
              :initform nil
              :reader unchanged-run-channel
              :reader recorder-run-channel)
     (%merge-base :initarg :merge-base
                  :reader recorder-run-merge-base)
     (%override-commit-hash :initarg :override-commit-hash
                            :reader override-commit-hash)
     (%work-branch :initarg :work-branch
                   :reader recorder-run-work-branch)
     (%batch :initarg :batch
             :accessor recorder-run-batch
             :documentation "The batch object associated with this run")
     (%%created-at :initarg :created-at
                   :accessor %created-at)
     (promotion-complete-p
      :initform nil
      :accessor promotion-complete-p))
    (:metaclass persistent-class)
    (:default-initargs :batch nil
                       :override-commit-hash nil
                       :created-at (get-universal-time)
                       :merge-base nil)
    (:documentation "Annotates that this commit should have identical screenshots to the other commit")))

(defmethod initialize-instance :after ((self recorder-run)
                                       ;; Initargs of slots that have since been made
                                       ;; transient or removed. Older transaction logs
                                       ;; still pass these to TX-MAKE-INSTANCE
                                       ;; (FIX-MAKE-INSTANCE-ARGS records the default
                                       ;; initargs too), so accept and ignore them, or
                                       ;; replaying those logs fails.
                                       &key release-branch-p cleanp activep)
  (declare (ignore release-branch-p cleanp activep))
  (%update-commit-map self)
  (%update-run-id-map self)
  (%update-channel-runs self))

(defmethod %update-commit-map ((self recorder-run) &key (removep nil))
  "Update the commit map for run.

REMOVEP is the opposite, it's just a conveience for deleting the run
from the map without too much code duplication"
  (let ((commit-hash (constant-string-string (recorder-run-commit self)))
        (channel (recorder-run-channel self)))
    (when (and channel
               (not (str:emptyp commit-hash)))
      (let ((existing-map (or
                           (externalized-slot-value channel 'commit-map)
                           (fset:empty-map))))
        (let ((old-set (or
                        (@ existing-map commit-hash)
                        (fset:empty-set))))
          (setf
           (externalized-slot-value channel 'commit-map)
           (fset:with existing-map
                      commit-hash
                      (funcall (if removep #'fset:less #'fset:with) old-set self))))))))

(defmethod %update-run-id-map ((run recorder-run) &key (removep nil))
  (assert (in-transaction-p))
  (when-let ((company (recorder-run-company run))
             (run-id (handler-case
                         (recorder-run-id run)
                       (unbound-slot ()
                         nil))))
    (symbol-macrolet ((place (externalized-slot-value company 'run-id-map (fset:empty-map))))
     (cond
       (removep
        (fset:excludef
         place
         run-id))
       (t
        (fset:includef
         place
         run-id
         run))))))

(defmethod %update-channel-runs ((run recorder-run) &key (removep nil))
  "Maintains the set of runs for a channel, see T2462. This is persisted,
unlike a bknr index, so it doesn't need to be rebuilt on snapshot load."
  (assert (in-transaction-p))
  (when-let ((channel (recorder-run-channel run)))
    (symbol-macrolet ((place (externalized-slot-value channel 'runs (fset:empty-set))))
      (cond
        (removep
         (fset:excludef place run))
        (t
         (fset:includef place run))))))


(defmethod should-index-objects-for-class-p ((class (eql (find-class 'unchanged-run))))
  nil)

(defun unchanged-run-for-commit (channel commit)
  (let ((runs
          ;; Backward compatibility for a migration from
          ;; fset-set-index to hash-index.
          (fset:convert 'fset:set
                        (%unchanged-runs-for-commit commit))))
    (fset:do-set (ur runs)
      (when (eql channel (unchanged-run-channel ur))
        (return-from unchanged-run-for-commit ur))))
  nil)

(defmethod bknr.datastore:make-object-snapshot-v2 ((self unchanged-run) next-object-id)
  (call-next-method))

(defun make-recorder-run (&rest args &key screenshots channel
                                       pull-request
                                       build-url
                                       commit-hash
                                       company
                                       branch-hash
                                       merge-base
                                       override-commit-hash
                                       directory
                          &allow-other-keys)
  (let ((args (cond
                (company
                 (list*
                  :run-id (next-recorder-run-counter company)
                  args))
                (t
                 args))))
    (let ((run (apply #'make-instance 'recorder-run
                      :pull-request (constant-string pull-request)
                      :build-url (constant-string build-url)
                      :commit-hash (constant-string commit-hash)
                      :branch-hash (constant-string branch-hash)
                      :merge-base (constant-string merge-base)
                      :override-commit-hash override-commit-hash
                      :screenshot-map (screenshot-map:make-screenshot-map channel screenshots)
                      (remove-from-plist args :screenshots :directory))))
      (setf (recorder-run-directory run) directory)
      run)))

(defmethod print-object ((o recorder-run) stream)
  (format stream "#<RECORDER-RUN ~a>" (ignore-errors (oid o))))

(defmethod pull-request-id (run)
  (when-let ((url (pull-request-url run)))
    (multiple-value-bind (start end)
        (cl-ppcre:scan "/(\\d+)$" url)
      (when start
        (parse-integer url :start (1+ start) :end end)))))

(defun unpromote-run (run)
  (let ((previous-run (recorder-previous-run run))
        (channel (recorder-run-channel run))
        (branch (recorder-run-branch run)))
    (assert (eql run (active-run channel branch)))
    (with-transaction ()
     (setf (recorder-previous-run run) nil))
    (setf (active-run channel branch) previous-run)))

(defmethod promotion-log ((run recorder-run))
  (make-instance 'transient-promotion-log
                 :oid-array (oid-array run)))

;; TODO: delete
(defmethod bknr.datastore:initialize-transient-instance :after ((run recorder-run)))

(defmethod bknr.datastore::destroy-object :before ((run recorder-run))
  (when-let ((channel (recorder-run-channel run)))
    (unless (bknr.datastore::object-destroyed-p channel)
      (%update-commit-map run :removep t)
      (tx-update-channel-runs run :removep t)))
  (tx-update-run-id-map run :removep t))

(deftransaction tx-update-run-id-map (run &key removep)
  (%update-run-id-map run :removep removep))

(deftransaction tx-update-channel-runs (run &key removep)
  (%update-channel-runs run :removep removep))

(defmethod auth:can-view ((run bknr-or-archived-run-mixin) user)
  (auth:can-view-with-normal-viewer-context
   user run))

(defmethod auth:can-view ((run recorder-run) user)
  ;; TODO: delete
  (call-next-method))

(defmethod auth:can-viewer-view (vc (run bknr-or-archived-run-mixin))
  (or
   (publicp (recorder-run-channel run))
   (auth:can-viewer-view vc (recorder-run-channel run))))

(defmethod auth:can-viewer-view (vc (run recorder-run))
  ;; TODO: delete
  (call-next-method))

(defmethod can-api-key-view-run-p (api-key run)
  (member :full (api-key-permissions api-key)))

(defmethod can-api-key-view-run-p ((api-key cli-api-key) run)
  "from a cli-api-key, we need to be able to access our runs... but we
might also want to build a feature to check against our current main
branch runs."
  t)

(defmethod auth:can-viewer-view :around ((vc api-viewer-context) (run recorder-run))
  (and
   (or
    (not (gk:check :api-key-roles (recorder-run-company run)))
    (can-api-key-view-run-p (viewer-context-api-key vc) run))
   (call-next-method)))

(defmethod can-public-view ((run recorder-run))
  (publicp (recorder-run-channel run)))

(defmethod auth:can-edit ((run recorder-run) (user user))
  (auth:can-edit-with-normal-viewer-context
   user run))

(defmethod auth:can-viewer-edit ((vc logged-in-viewer-context) (run recorder-run))
  "A member of the run's company, at STANDARD-MEMBER or above.

Was specialized on NORMAL-VIEWER-CONTEXT. Every other logged-in context
reached this same role check anyway, but by way of the CAN-EDIT bridge,
which throws the viewer context away, rebuilds a NORMAL-VIEWER-CONTEXT
out of the user alone, and warns while doing it. Widening the specializer
is also what lets the API method below exist: a method on a subclass can
only refine one that applies to it."
  (roles:has-role-p
   (recorder-run-company run)
   (viewer-context-user vc)
   'roles:standard-member))

(defmethod auth:can-viewer-edit ((vc api-viewer-context) (run recorder-run))
  "An API key is issued for one company, so it may only edit that
company's runs.

The role check alone is not enough. A user can belong to several
companies, and the bridge above kept only the user, so the key's own
company was never consulted on the edit path: a key issued for one
company could edit a run belonging to another, as long as the user behind
it was a member of both. CALL-NEXT-METHOD still applies the role check,
so the key and the user have to agree."
  (and
   (eql (api-key-company (viewer-context-api-key vc))
        (recorder-run-company run))
   (call-next-method)))

(defmethod activep ((run recorder-run))
  (let ((channel (recorder-run-channel run)))
   (eql run
        (active-run channel
                    (master-branch channel)))))

(defmethod (setf activep) (val (run recorder-run))
  (error "Old method, set active-run on channel directly"))

(defmethod recorder-run-screenshots ((run bknr-or-archived-run-mixin))
  (screenshot-map:to-list
   (run-screenshot-map run)))


(defmethod bknr.datastore:blob-pathname ((self transient-promotion-log))
  (ensure-directories-exist
   (location-for-oid #P"promotion-logs/"
                     (oid-array self))))

(defmethod ensure-screenshot-map ((run recorder-run))
  (restart-case
      (when-let ((channel (recorder-run-channel run)))
        (unless (run-screenshot-map run)
          (let ((screenshots (recorder-run-screenshots run)))
            (when (listp screenshots)
             (let ((map
                     (screenshot-map:make-screenshot-map channel
                                                         screenshots)))
               (log:info "Updating ~a" (bknr.datastore:store-object-id run))
               (with-transaction ()
                 (setf (run-screenshot-map run) map)))))))
    (ignore-this-run ()
      (values))))

(defmethod verify-screenshot-map (run)
  (log:info "Verifying ~a" run)
  (when (recorder-run-channel run)
   (let ((screenshots (recorder-run-screenshots run))
         (map (run-screenshot-map run)))
     (when (or screenshots map)
       (let ((screenshot-set (screenshot-map:make-set screenshots)))
         (assert (fset:equal?
                  screenshot-set
                  (screenshot-map:to-map map)))
         (loop for x in (fset:convert 'list screenshot-set)
               for y in (fset:convert 'list (screenshot-map:to-map map))
               do (assert (eql (car x) (car y)))))))))

;; (mapc #'verify-screenshot-map (bknr.datastore:class-instances 'recorder-run))

(defun ensure-all-screenshot-maps ()
  (ensure-slot-boundp 'recorder-run '%screenshot-map)
  (time
   (mapc #'ensure-screenshot-map
         (bknr.datastore:class-instances 'recorder-run))))

;; Migration
#+screenshotbot-oss
(defun convert-old-promotion-logs ()
  (loop for run in (bknr.datastore:store-objects-with-class 'recorder-run)
        for promotion-log = (%promotion-log run)
        if (typep promotion-log 'promotion-log)
          do
             (let ((pathname (bknr.datastore:blob-pathname promotion-log)))
              (restart-case
                  (progn
                    (with-transaction ()
                      (setf (%promotion-log run) nil))
                    (when (path:-e pathname)
                      (rename-file
                       pathname
                       (bknr.datastore:blob-pathname (promotion-log run))))
                    (bknr.datastore:delete-object promotion-log))
                (ignore-this-blob ()
                  (values))))))

(defindex +run-warning-run-index+
  'hash-index
  :slot-name '%run)

(defclass base-run-warning (store-object)
  ((%run :initarg :run
         :index +run-warning-run-index+
         :index-reader warnings-for-run))
  (:metaclass persistent-class))

(with-class-validation ()
 (defclass merge-base-failed-warning (base-run-warning)
   ((%compared-against :initarg :compared-against
                       :reader compared-against))
   (:metaclass persistent-class)
   (:documentation "A warning that when making a pull request comparison, we didn't
compare against the actual merge base.")))

(with-class-validation ()
  (defclass not-fast-forward-promotion-warning (base-run-warning)
    ()
    (:metaclass persistent-class)
    (:documentation "A warning that this was not a fast-forward when the run was promoted")))

(def-store-migration ("Add compare tolerance" :version 7)
  (ensure-slot-boundp 'recorder-run '%compare-tolerance))

(def-store-migration ("Add tags to model" :version 8)
  (ensure-slot-boundp 'recorder-run 'tags))

(defmethod runs-for-tag (company tag)
  (let ((runs (fset:convert 'list (%runs-for-tag tag))))
    (loop for run in runs
          if (eql company (recorder-run-company run))
            collect run)))

(defmethod group-separator :around ((run recorder-run))
  (or (ignore-errors (call-next-method))
      "--"))

(defmethod recorder-run-company ((self unchanged-run))
  (screenshotbot/model/company:company (unchanged-run-channel self)))

(defmethod (setf recorder-run-company) :before ((val null) (self recorder-run))
  (tx-update-run-id-map self :removep t))

(defmethod (setf recorder-run-channel) :before (val (self recorder-run))
  (tx-update-channel-runs self :removep t))

(defmethod (setf recorder-run-channel) :after (val (self recorder-run))
  (tx-update-channel-runs self))

(defmethod recorder-run-repo-url ((self unchanged-run))
  (github-repo (unchanged-run-channel self)))

(def-store-migration ("Ensure :company slot is set to the channel company" :version 17)
  (ensure-slot-boundp 'recorder-run 'company)
  (dolist (run (bknr.datastore:class-instances 'recorder-run))
    (when (and
           (not (recorder-run-company run))
           (recorder-run-channel run)
           (ignore-errors
            (screenshotbot/model/company:company (recorder-run-channel run))))
      (format t "Fixing run: ~a~%" run)
      (setf (recorder-run-company run)
            (screenshotbot/model/company:company (recorder-run-channel run) )))))

(defmethod delete-run (run)
  "Not exactly deleting, but currently just detaching it from the
company as a way of deleting."
  (setf (recorder-run-company run) nil))

(def-store-migration ("Ensure :was-promoted-p is bound" :Version 25)
  (ensure-slot-boundp 'recorder-run '%was-promoted-p))

(defun clean-up-old-shards ()
  (let ((cut-off (- (get-universal-time) (* 24 3600 2))))
    (loop for shard in (class-instances 'shard)
          if (< (shard-ts shard) cut-off)
          do (bknr.datastore:delete-object shard))))

(def-cron clean-up-old-shards (:minute 0 :hour 1)
  (clean-up-old-shards))

(def-store-migration ("Use constant-string for pull-request" :version 26)
  (ensure-slot-constant-string
   (bknr.datastore:class-instances 'recorder-run)
   'pull-request))

(def-store-migration ("Use constant-string for build-url" :version 27)
  (ensure-slot-constant-string
   (bknr.datastore:class-instances 'recorder-run)
   'build-url))

(def-store-migration ("Use constant-string for commits on run" :version 28)
  (loop for slot in '(commit-hash
                      branch-hash
                      merge-base-hash
                      override-commit-hash)
        do
           (ensure-slot-boundp 'recorder-run slot)
           (ensure-slot-constant-string
            (bknr.datastore:class-instances 'recorder-run)
            slot)))

(def-store-migration ("Add new slot for metadata" :version 34)
  "This migration was supposed to be for version 29, but because of a
typo it wasn't being run. I've updated the version."
  (ensure-slot-boundp 'recorder-run '%metadata))

(defun push-run-warning (run type &rest args)
  "Create a run warning of type TYPE with args ARGS for RUN."
  (apply #'make-instance type
         :run run
         args))

(defun delete-old-unchanged-runs (&key (now (get-universal-time)))
  (let ((cutoff (- now (* 3600 24 180))))
    (loop for unchanged-run in (bknr.datastore:class-instances 'unchanged-run)
          if (<
              (handler-case
                  (%created-at unchanged-run)
                (unbound-slot ()
                  0))
              cutoff)
            do
               (bknr.datastore:delete-object unchanged-run))))

(def-cron delete-old-unchanged-runs (:minute 22 :hour 4)
  (delete-old-unchanged-runs))

(defgeneric recorder-run-warnings (run)
  (:documentation "The list of warnings for RUN, newest first."))

(defmethod recorder-run-warnings ((run recorder-run))
  "The %run slot is set for every warning created by push-run-warning,
and backfilled for older warnings by the version 37 migration below."
  (sort (copy-list (warnings-for-run run))
        #'>
        :key #'store-object-id))

(def-store-migration ("Backfill run slot on warnings" :version 37)
  (dolist (run (bknr.datastore:class-instances 'recorder-run))
    (dolist (warning (%recorder-run-warnings run))
      (when (typep warning 'base-run-warning)
        (unless (slot-boundp warning '%run)
          (setf (slot-value warning '%run) run))))))

(defun run-id-to-run-map (company)
  (externalized-slot-value company 'run-id-map (fset:empty-map)))

(defun %count-screenshots (company &key (num-days 30))
  "Used for collecting data for our Pay-as-you-go migration plan. This is
only run on a REPL."
  (let ((time (- (get-universal-time) (* num-days 24 2600))))
   (loop for run in (fset:convert 'list (runs-for-company company))
         if (> (%created-at run) time)
           summing (length (recorder-run-screenshots run)))))

(defun runs-for-channel (channel)
  "The set of runs for CHANNEL, from the persisted index. See T2462."
  (externalized-slot-value channel 'runs (fset:empty-set)))

(defun find-run-by-run-id (company run-id)
  (fset:lookup (run-id-to-run-map company)
               run-id))

(deftransaction tx-populate-run-id (runs)
  (loop for run in runs
        if (recorder-run-company run)
          unless (slot-boundp run '%run-id)
            do
               (setf (slot-value run '%run-id)
                     (next-recorder-run-counter (recorder-run-company run)))))

(defun populate-run-id ()
  (with-batches (runs (bknr.datastore:class-instances 'recorder-run) :batch-size 100)
    (when-let ((runs (loop for run in runs
                           unless (slot-boundp run '%run-id)
                             collect run)))
      (tx-populate-run-id runs))))

(def-store-migration ("Backfill run-id, step 1" :version 38)
  (populate-run-id))

(def-store-migration ("Backfill run-id, step 2" :version 41)
  "Intentionally running this a second time to fill any missed runs"
  (populate-run-id))

(defmethod validate-index-values ((self fset-unique-index) all-elts (slot-name (eql '%run-id)))
  "See T2282"
  nil)

(defmethod validate-index-values ((self fset-set-index) all-elts (slot-name (eql 'company)))
  "See T2282"
  nil)

(defmethod bknr.datastore:class-instances ((name (eql 'recorder-run)))
  (nsort-store-objects
   (loop for obj in (bknr.datastore:all-store-objects)
         if (typep obj 'recorder-run)
           collect obj)))

(defmethod bknr.datastore:class-instances ((name (eql 'unchanged-run)))
  (nsort-store-objects
   (loop for obj in (bknr.datastore:all-store-objects)
         if (typep obj 'unchanged-run)
           collect obj)))

(deftransaction tx-bulk-mapc (fn objs)
  "Call FN on each of OBJS in a single transaction. FN must be a symbol
naming a function, since it's recorded in the transaction log: don't
rename or change the arguments of a function that's been passed here."
  (check-type fn symbol)
  (mapc fn objs))

(def-store-migration ("Add to persistent commit-map index" :version 40)
  (with-batches (runs (bknr.datastore:class-instances 'recorder-run)
                 :batch-size 1000)
    (tx-bulk-mapc '%update-commit-map runs)))

(def-store-migration ("Add to persistent run-id map" :version 42)
  (with-batches (runs (bknr.datastore:class-instances 'recorder-run)
                 :batch-size 1000)
    (tx-bulk-mapc '%update-run-id-map runs)))

(def-store-migration ("Add to persistent channel-runs index" :version 45)
  (with-batches (runs (bknr.datastore:class-instances 'recorder-run)
                 :batch-size 1000)
    (tx-bulk-mapc '%update-channel-runs runs)))

(defun backfill-run-flags ()
  "Set FLAGS to 0 on every run where it's unbound."
  (ensure-slot-boundp 'recorder-run 'flags :value 0))

(def-store-migration ("Set flags to 0 on recorder-runs" :version 49)
  (backfill-run-flags))

(defun use-plain-string-for-override-commit-hash ()
  "Turn OVERRIDE-COMMIT-HASH on every run back into a plain string. The
version 28 migration made it a CONSTANT-STRING."
  (ensure-slot-plain-string
   (bknr.datastore:class-instances 'recorder-run)
   'override-commit-hash))

(def-store-migration ("Use plain strings for override-commit-hash on recorder-runs" :version 51)
  (use-plain-string-for-override-commit-hash))

(def-easy-macro do-runs-for-company (&binding run company &fn fn)
  (fset:do-map (run-id run (run-id-to-run-map company))
    (declare (ignore run-id))
    (fn run)))

(defun runs-for-company (company)
  (warn "runs-for-company being called, this is slow and should not be used in production")
  (fset:range (run-id-to-run-map company)))

(defun recorder-run-directory (company)
  "The directory on the client where this is stored"
  (externalized-slot-value company 'relative-directory))

(defun (setf recorder-run-directory) (value company)
  (setf (externalized-slot-value company 'relative-directory) value))

(deftransaction tx-bulk-delete-runs (runs)
  "Superseded by TX-BULK-MAPC, and no longer called. It's only here to
replay transaction logs written by older code."
  (mapc #'delete-run runs))

(defun bulk-delete-runs (runs)
  (with-batches (runs runs :batch-size 100)
    (tx-bulk-mapc 'delete-run runs)))
