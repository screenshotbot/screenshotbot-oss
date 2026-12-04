;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(uiop:define-package :screenshotbot/api/promote
  (:use #:cl
        #:alexandria
        #:anaphora
        #:screenshotbot/promote-api
        #:screenshotbot/api/core
        #:screenshotbot/model/recorder-run
        #:screenshotbot/model/channel
        #:screenshotbot/git-repo)
  (:shadow #:log)
  (:import-from #:bknr.datastore
                #:with-transaction
                #:store-object-id)
  (:import-from #:screenshotbot/github/access-checks
                #:fix-github-link)
  (:import-from #:screenshotbot/server
                #:register-init-hook
                #:*init-hooks*)
  (:import-from #:util/threading
                #:*extras*
                #:*propagated-symbols*
                #:make-thread
                #:with-extras
                #:ignore-and-log-errors)
  (:import-from #:nursery
                #:start-soon
                #:with-nursery)
  (:import-from #:util/misc
                #:make-mp-hash-table)
  (:import-from #:util/logger
                #:noop-logger
                #:logger
                #:with-logger-kept-open
                #:format-log)
  (:import-from #:bknr.datastore
                #:blob-pathname)
  (:import-from #:screenshotbot/model/recorder-run
                #:recorder-run-work-branch
                #:push-run-warning
                #:gitlab-merge-request-iid
                #:unchanged-run
                #:not-fast-forward-promotion-warning
                #:promotion-log)
  (:import-from #:screenshotbot/model/batch
                #:finalize-batch
                #:batch)
  (:import-from #:easy-macros
                #:def-easy-macro)
  (:import-from #:util/events
                #:push-event)
  (:import-from #:util/store/object-id
                #:oid)
  (:import-from #:core/config/api
                #:config)
  (:export
   #:with-promotion-log
   #:default-promoter)
  ;; forward decls
  (:export
   #:maybe-promote-run
   #:master-promoter
   #:%maybe-send-tasks))
(in-package :screenshotbot/api/promote)

(defvar *current-logger* nil)

(defvar *loggers* (make-mp-hash-table
                   #+lispworks
                   :weak-kind
                   #+lispworks
                   :key)
  "A mapping from runs to a util/logger:LOGGER instance")


(defun log (level message &rest args)
  (cond
    (*current-logger*
     (apply #'format-log *current-logger* level
            message args))
    (t
     (warn "Attempted to call promotion log when no promotion is running: ~a" message))))

(defmethod promotion-logger (run #| or batch! |#)
  (util:or-setf
   (gethash run *loggers*)
   (make-instance 'logger
                  :file (blob-pathname
                         (promotion-log run)))
   :thread-safe t))

(defmethod promotion-logger ((run unchanged-run))
  (make-instance 'noop-logger))

(defmethod promotion-logger ((run recorder-run))
  (call-next-method))

(defmethod format-log (run #| or batch |#
                       level message &rest args)
  (let ((logger (promotion-logger run)))
    (apply #'format-log
           logger
           level
           message
           args)))

(defun %with-promotion-log (run fn)
  (let ((*current-logger* run))
    ;; Keep the log file open for the whole promotion: opening it for
    ;; every line was most of our EFS data access cost.
    (with-logger-kept-open ((promotion-logger run))
      (unwind-protect
           (progn
             ;;(format *current-promotion-stream* "BEGIN~%")
             (log :info "Beginning promotion: ~S" run)
             (funcall fn))
        (log :info "End promotion")))))

;; In order to this this, you need
;;


(defmacro with-promotion-log ((run) &body body)
  `(%with-promotion-log ,run (lambda () ,@body)))

(defun fix-github-link (repo)
  (cond
    ((str:starts-with-p "git@github.com:" repo)
     (cl-ppcre:regex-replace
      "[.]git$"
      (str:replace-all "git@github.com:" "https://github.com/" repo)
      ""))
    (t
     repo)))


(defclass master-promoter (promoter)
  ())

(register-promoter 'master-promoter)

(defmethod maybe-promote :around (promoter run)
  (with-extras (("run" run))
    (call-next-method)))

(defclass delegating-promoter (promoter)
  ((delegates :initarg :delegates
              :accessor delegates)))

(defclass default-promoter (delegating-promoter)
  ((delegates :initform (list-promoters))))

(def-easy-macro with-log-errors (run &fn fn)
  "Logs any errors to the promotion log"
  (handler-bind ((error (lambda (e)
                          (format-log run :error "Promotion error: ~a" e))))
    (fn)))

(defmethod maybe-promote ((promoter master-promoter) run)
  ;; An error in the promotion must not stop us from sending tasks:
  ;; the run might already have been promoted (FINALIZE-PROMOTION
  ;; sets the active-run before it talks to the Git provider to
  ;; check if the repo is public). %MAYBE-SEND-TASKS checks
  ;; WAS-PROMOTED-P itself.
  (ignore-and-log-errors ()
    (with-log-errors (run)
      (maybe-promote-run run)))
  (%maybe-send-tasks run))


(defmethod maybe-promote ((promoter delegating-promoter) run)
  "Runs all the delegates in parallel, and returns once all of them are
complete."
  (restart-case
      ;; A task only sees the dynamic bindings that we propagate here,
      ;; none of the handlers or restarts of this thread.
      (with-nursery (nursery :propagate (list* '*current-logger*
                                               '*extras*
                                               *propagated-symbols*))
        (dolist (delegate (delegates promoter))
          (let ((delegate delegate))
            (start-soon
             nursery
             (lambda ()
               (format-log run :info "Delegating to promoter ~s" delegate)
               ;; We don't let an error escape to the nursery: that
               ;; would cancel the nursery, and a failing delegate
               ;; shouldn't stop the other delegates.
               (ignore-and-log-errors ()
                 (with-log-errors (run)
                   (maybe-promote delegate run))))
             :name (format nil "~a for ~a" delegate run)))))
    (dangerous-restart-all-promotions ()
      (maybe-promote promoter run))))

(defmethod maybe-promote :before (promoter run)
  (format-log run :info "Running promoter: ~s on ~s" promoter run))

(defmethod channel-ancestorp ((channel channel) commit1 commit2)
  "check if COMMIT1 is an ancestor of COMMIT2"
  (log :info "Checking ancestry (channel: ~a): ~a ~a" (store-object-id channel) commit1 commit2)
  (restart-case
      (repo-ancestor-p (channel-repo channel)
                       commit1
                       commit2)
    (retry-channel-ancestor-p ()
      (channel-ancestorp channel commit1 commit2))))


(defmethod %channel-publicp ((channel channel))
  (restart-case
      (let ((publicp (public-repo-p (channel-repo channel))))
        (with-transaction ()
          (setf (publicp channel) publicp)))
    (continue ()
      nil)
    (retry ()
      (%channel-publicp channel))))

(defun work-branch-matches-p (run)
  "If a work branch is present, it must match the main branch identically"
  (let ((work-branch (recorder-run-work-branch run))
        (main-branch (recorder-run-branch run)))
    (or
     (str:emptyp work-branch)
     (equal work-branch main-branch))))

(define-condition parent-not-ready (error)
  ((parent-commit :initarg :parent-commit
                  :reader parent-commit)))

(defmethod estimate-wait-timeout (channel)
  "Returns the timeout in minutes to wait for a previous commit's screenshots"
  (declare  (ignore channel))
  (let ((config (config "promotion.wait-timeout")))
    (cond
      ((str:emptyp config)
       1)
      (t
       (parse-integer config)))))

(defun maybe-promote-run (run &rest args &key channel
                                           wait-timeout
                                           (start-time (get-universal-time)))
  (declare (type recorder-run run)
           (optimize (debug 3) (speed 0)))
  (unless channel
    (setf channel (recorder-run-channel run)))

  (let ((wait-timeout (or wait-timeout
                          (estimate-wait-timeout channel))))
    (restart-case
        (loop for i from 1 to 1000
              do
                 (handler-case
                     (return (promotion-with-lock run channel :start-time start-time :wait-timeout wait-timeout))
                   (parent-not-ready (e)
                     ;; Why don't we just do an exponential backoff here? Well,
                     ;; consider the case that there are 10 commits, and the last
                     ;; nine are done: if the first commit comes in, some of the
                     ;; promotions will be haphazard. (Because with exponential
                     ;; backoff, definitely all 9 commits won't be able to complete
                     ;; in the 5 minutes).
                     (wait-for-run channel (parent-commit e) wait-timeout :minute)))
              finally
                 (error "Promotion didn't succeed after 1000 attempts, we should not be here"))
      (retry-promote ()
        (apply 'maybe-promote-run run args)))))

(defun promotion-with-lock (run channel &key start-time wait-timeout)
  (let ((*channel-repo-overrides*
          (cons
           (cons channel (github-repo run))
           *channel-repo-overrides*)))
    (bt:with-lock-held ((channel-promotion-lock channel))
      (log :info "Inside promotion logic")
      (let ((run-branch (recorder-run-branch run)))
        (log :info "Branch on run: ~a" run-branch)
        (cond
          ((pull-request-id run)
           ;; Note that we looked for pull-request-id, not
           ;; pull-request-url. This is to handle the case of an
           ;; invalid pull-request-url being provided because of
           ;; custom CI scripts.
           (log :error "Looks like there's a Pull Request attached, not promoting"))
          ((not (work-branch-matches-p run))
           (log :error "Work-branch doesn't match main-branch ~a ~a"
                (recorder-run-work-branch run)
                (recorder-run-branch run)))
          ((gitlab-merge-request-iid run)
           (log :error "Looks like there's a GitLab Merge Request attached, not promoting"))
          ((periodic-job-p run)
           (log :info "This is a periodic job, running promotions")
           (finalize-promotion
            run
            (active-run channel (master-branch channel))
            channel
            run-branch))
          ((null run-branch)
           (log :error "No branch set, not promoting"))
          (t
           (maybe-promote-run-on-branch run channel run-branch
                                        :start-time start-time
                                        :wait-timeout wait-timeout)))))))

(defmethod %maybe-promote-run-on-branch ((run recorder-run)
                                         previous-run
                                         (channel channel)
                                         branch)
  (declare (optimize debug))
  (flet ((in-branch-p (commit sbranch)
           (declare (optimize debug))
           (let ((branch-commit
                   (cond
                     ((equal branch sbranch)
                      (recorder-run-branch-hash run))
                     (t
                      sbranch))))
            (channel-ancestorp channel commit branch-commit))))
    (log :info "previous run: ~s" previous-run)

    (when previous-run
      (log :info "Attempting switch: ~a -> ~a"
                (recorder-run-commit previous-run)
                (recorder-run-commit run)))
    (log :info "According to run master has branch-hash ~A"
              (recorder-run-branch-hash run))
    (cond
      ((not (trunkp run))
       (log :info  "not promoting run because it's not production run"))
      ((not (recorder-run-branch-hash run))
       (log :error  "branch-hash not present in run"))
      ((not (in-branch-p (recorder-run-commit run) branch))
       (log :error "The commit ~a is not in branch ~a"
                  (recorder-run-commit run)
                  branch))
      ((and previous-run
            (string= (recorder-run-commit previous-run)
                     (recorder-run-commit run)))
       (log :info "The current promoted run is already on the same commit"))
      ((and previous-run  #| TAG, see below |#
            (channel-ancestorp
             channel
             (recorder-run-commit run)
             (recorder-run-commit previous-run)))
       (log :info  "The current run is an ancestor of the previous run, skipping promotion"))
      (t
       (cond
         ((not (if previous-run
                   (eql previous-run (active-run channel branch))
                   t))
          (log :error "Another run got promoted while we were debating this one."))
         (t
          (flet ((previous-run-is-ancestor-p ()
                   (channel-ancestorp
                    channel
                    (recorder-run-commit previous-run)
                    (recorder-run-commit run)))
                 (call-finalize ()
                   (finalize-promotion run previous-run
                                       channel branch)))
            ;; Because of the check on line marked `TAG`, we know run
            ;; is not an ancestor of previous-run. If the other
            ;; direction is also not true, then we apply the warning
            ;;
            ;; TODO(T1691) avoid non-fast-forwards if we know we can
            ;; fast-forward later?
            (cond
              ((and previous-run (not (previous-run-is-ancestor-p)))
               (cond
                 ((< (store-object-id run)
                     (store-object-id previous-run))
                  (log :info "Not promoting this because this run was created before the previous-run"))
                 (t
                  (add-not-fast-forward-promotion-warning run)
                  (call-finalize))))
              (t
               (call-finalize))))))))))

(defun add-not-fast-forward-promotion-warning (run)
  (push-event :not-fast-forward :run (oid run))
  (push-run-warning run
                    'not-fast-forward-promotion-warning))

(defmethod find-complete-run ((channel channel) commit)
  "A synchronous way to find a run for a channel that is PROMOTION-COMPLETE-P.

(As opposed to wait-for-run, which waits for such a run.)"
  (let ((run (production-run-for channel :commit commit)))
    (when (and run (promotion-complete-p run))
      run)))

(defmethod wait-for-run ((channel channel) commit
                     &optional (amount 15) (unit :minute))
  "Wait AMOUNT time (with UNIT) until there's just a production run on
  channel with commit COMMIT. At the moment we do not wait for the
  promotion to complete on this run."
  (restart-case
      (let ((end-time (local-time:timestamp+ (local-time:now) amount unit)))
        (bt:with-lock-held ((channel-lock channel))
          (loop while (local-time:timestamp<= (local-time:now) end-time)
                do
                   (anaphora:acond
                     ((production-run-for channel :commit commit)
                      (wait-until-run-complete it end-time :lock (channel-lock channel)
                                                           :cv (channel-cv channel))
                      (return t))
                     (t
                      ;; nothing to do. wait on the CV and try again
                      (log :info "Waiting for commit `~a` to be available (best effort, will not fail if it's unavailable)" commit)
                      (bt:condition-wait (channel-cv channel)
                                         (channel-lock channel)
                                         :timeout 15))))))
    (ignore-and-dont-want-for-run ()
      nil)))

(defmethod wait-until-run-complete ((run recorder-run) end-time &key lock cv)
  "Wait until END-TIME for run to be PROMOTION-COMPLETE-P. If we reach
  end time, then we just return"
  (loop while (local-time:timestamp<= (local-time:now) end-time)
        do
           (cond
             ((promotion-complete-p run)
              (return t))
             (t
              (log :info "Waiting for run ~a to be completed" run)
              (bt:condition-wait cv lock :timeout 5)))))

(defun maybe-promote-run-on-branch (run channel branch &key
                                                         (start-time 0)
                                                         wait-timeout)
  (cond
    ((str:emptyp (github-repo run))
     (log :error "No repo link provided, cannot promote"))
    ((null (recorder-run-commit run))
     (log :error "No commit specified, not promoting"))
    (t
     (let ((parent-commit (get-parent-commit
                           (channel-repo channel)
                           (recorder-run-commit run))))
       (cond
        (parent-commit
         (unless (find-complete-run channel parent-commit)
           (cond
             ((or
               (< start-time (- (get-universal-time) wait-timeout))
               ;; For testing, to ensure that it can be synchronous
               (eql 0 wait-timeout))
              (log :info "Not waiting for the parent anymore")
              (values))
             (t
              (error 'parent-not-ready :parent-commit parent-commit)))))
        (t
         (log :info "No parent commit at all, first commit in the repo?")))
       ;; TODO: Just because we found a run for the parent commit
       ;; doesn't mean that it's the previous-run! Ideally, we want to
       ;; wait a bit more until the commit of the previous-run matches
       ;; parent-commit. For example, this might happen because of a
       ;; merge-queue run: the merge queue triggers a run on the same
       ;; commit which will be complete by the time it's on the main
       ;; branch.
       (let* ((previous-run
                (active-run channel branch)))
         (%maybe-promote-run-on-branch
          run
          previous-run
          channel
          branch))))))

(auto-restart:with-auto-restart ()
 (defun finalize-promotion (run previous-run channel branch)
   (log :info "All checks passed, promoting run")
   (when previous-run
     (assert (equal branch
                    (recorder-run-branch run)))
     (when (or (not (recorder-previous-run run))
               (equal (master-branch channel)
                      branch))
       (with-transaction ()
         (setf (recorder-previous-run run)
               previous-run))))

   (unless (equal branch (master-branch channel))
     (with-transaction ()
       (setf (master-branch channel)
             branch)))

   (with-transaction ()
     (setf (active-run channel branch)
           run)
     (setf (github-repo channel)
           (github-repo run)))

   (let ((publicp (%channel-publicp channel)))
     (with-transaction ()
       (setf (publicp channel) publicp)))))

(defmethod finalize-batch ((self batch)))

(defmethod maybe-promote ((promoter master-promoter) (batch batch))
  ;; Do nothing!
  (values))

(defmethod maybe-promote ((promoter master-promoter) (run unchanged-run))
  ;; Do nothing!
  (values))
