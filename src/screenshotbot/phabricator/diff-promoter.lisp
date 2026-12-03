;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(uiop:define-package :screenshotbot/phabricator/diff-promoter
  (:use #:cl
        #:alexandria
        #:util/phabricator/conduit
        #:screenshotbot/model/company
        #:screenshotbot/model/recorder-run
        #:screenshotbot/promote-api)
  (:import-from #:screenshotbot/phabricator/plugin
                #:phab-instance-for-company
                #:phabricator-git-repo
                #:phabricator-plugin)
  (:import-from #:util/phabricator/conduit
                #:make-phab-instance-from-arcrc)
  (:import-from #:screenshotbot/abstract-pr-promoter
                #:check-key
                #:promoter-pull-id
                #:check-title
                #:make-promoter-for-acceptable
                #:details-url
                #:check-status
                #:push-remote-check
                #:plugin-installed?
                #:make-acceptable
                #:abstract-pr-acceptable
                #:pr-merge-base
                #:valid-repo?
                #:abstract-pr-promoter)
  (:import-from #:bknr.datastore
                #:persistent-class)
  (:import-from #:screenshotbot/phabricator/builds
                #:build-info-revision
                #:update-diff-status
                #:target-phid
                #:build-phid
                #:find-build-info)
  (:import-from #:screenshotbot/model/recorder-run
                #:phabricator-diff-id
                #:recorder-run-company)
  (:import-from #:screenshotbot/report-api
                #:report)
  (:import-from #:alexandria
                #:when-let)
  (:import-from #:util/logger
                #:format-log)
  (:export #:phabricator-promoter))
(in-package :screenshotbot/phabricator/diff-promoter)


(defmethod diff-to-revision ((phab phab-instance) diff-id)
  (parse-integer
   (assoc-value
    (cdar
     (cdar
      (call-conduit phab "differential.querydiffs"
                    `(("ids" . ,(vector diff-id))))))
    :revision-+id+)))

(defmethod diff-base-revision ((phab phab-instance) diff-id)
  "The commit that DIFF-ID was created against: the base ref arc records
when it creates the diff. For a stacked diff that's the head of the
branch it was diffed against, i.e. the diff below it in the stack. NIL
if Phabricator doesn't know it (e.g. a diff pasted in the web UI).

We use differential.diff.search rather than differential.querydiffs,
since the latter includes the local commit messages, and PHP escapes
emoji in those as UTF-16 surrogate pairs, which cl-json can't decode."
  (let* ((diff (first (search-conduit phab "differential.diff.search"
                                      :constraints `(("ids" . ,(vector diff-id)))
                                      :limit 1)))
         (refs (assoc-value (assoc-value diff :fields) :refs)))
    (loop for ref in refs
          for identifier = (assoc-value ref :identifier)
          if (and (equal "base" (assoc-value ref :type))
                  (not (str:emptyp identifier)))
            return identifier)))

(defmethod create-comment ((phab phab-instance) revision-id message)
  (call-conduit phab "differential.createcomment"
                `(("revision_id" . ,revision-id)
                  ("message" . ,message))))

#+nil
(diff-to-revision (make-phab-instance-from-arcrc "https://phabricator.tdrhq.com/") 7821)
#+nil
(create-comment *phab* 3498 "hello world")

(defclass phabricator-promoter (abstract-pr-promoter)
  ((%diff-base-cache :initform nil
                     :accessor %diff-base-cache
                     :documentation "(DIFF-ID . BASE) from the last Conduit lookup, so
PR-MERGE-BASE, which is called several times per run, only asks
Phabricator once.")))

(defclass diff-acceptable (abstract-pr-acceptable)
  ()
  (:metaclass persistent-class))

(defmethod maybe-promote ((promoter phabricator-promoter) run)
  (call-next-method))

(defun parse-diff-id (diff-id)
  "The CLI sends the diff id as an integer, but older runs (and the old
API) may have stored it as a string."
  (etypecase diff-id
    (null nil)
    (integer diff-id)
    (string (parse-integer diff-id :junk-allowed t))))

(defun diff-base-for-run (promoter run)
  "The base commit of RUN's Phabricator diff, or NIL if we can't tell."
  (when-let ((diff-id (parse-diff-id (phabricator-diff-id run))))
    (let ((cache (%diff-base-cache promoter)))
      (if (eql diff-id (car cache))
          (cdr cache)
          (let ((base
                  (when-let ((phab (phab-instance-for-company
                                    (recorder-run-company run))))
                    (handler-case
                        (diff-base-revision phab diff-id)
                      (error (e)
                        (format-log run :warn
                                    "Could not fetch the base commit of diff ~a from Phabricator: ~a"
                                    diff-id e)
                        nil)))))
            (setf (%diff-base-cache promoter) (cons diff-id base))
            base)))))

(defmethod pr-merge-base ((promoter phabricator-promoter)
                          (run recorder-run))
  "Use the base commit of the Phabricator diff as the merge base. This is
what makes stacked diffs compare against the diff below them instead of
against the main branch."
  (or
   (diff-base-for-run promoter run)
   (call-next-method)))

(defmethod valid-repo? ((promoter phabricator-promoter) (repo phabricator-git-repo))
  t)

(defmethod valid-repo? ((promoter phabricator-promoter) repo)
  nil)

(defmethod make-acceptable ((promoter phabricator-promoter) report
                            &rest args)
  (apply #'make-instance 'diff-acceptable
         :report report
         args))

(defmethod plugin-installed? ((promoter phabricator-promoter) company repo-url)
  (let ((ret (phabricator-config-for-company company)))
    ret))

(defmethod push-remote-check ((promoter phabricator-promoter) run check)
  (cond
    ((not (phabricator-diff-id run))
     (format-log run :warn "No diff-id, please provide a --phabricator-diff-id"))
    (t
     (update-diff-status
      (recorder-run-company run)
      (phabricator-diff-id run)
      (ecase (check-status check)
        (:accepted "pass")
        (:rejected "fail")
        (:success "pass")
        (:failed "fail")
        (:failure "fail")
        (:pending "work")
        (:action-required "fail"))
      :name (check-key check)
      :details
      (format nil "~a~%~a"
              (check-title check)
              (details-url check))))))

(defmethod make-promoter-for-acceptable ((self diff-acceptable))
  (make-instance 'phabricator-promoter))

;; TODO: also add a `previous-reviews :before` to wait until the run
;; gets a revision ID.
(defmethod promoter-pull-id ((promoter phabricator-promoter) run)
  (when-let ((build-info (find-build-info
                          (recorder-run-company run)
                          (phabricator-diff-id run))))
    (build-info-revision build-info)))

(defmethod add-comment ((promoter phabricator-promoter) comment)
  (error "TODO: Obsolete, delete"))

(unregister-promoter 'phabricator-promoter)

(defmethod plugin-promoter ((plugin phabricator-plugin))
  (make-instance 'phabricator-promoter))
