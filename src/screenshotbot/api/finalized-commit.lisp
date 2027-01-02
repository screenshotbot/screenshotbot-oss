;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/api/finalized-commit
  (:use #:cl)
  (:import-from #:screenshotbot/api/model
                #:decode-json)
  (:import-from #:screenshotbot/model/finalized-commit
                #:find-finalized-commits
                #:finalized-commit-company
                #:finalized-commit-hash
                #:finalized-commit
                #:find-or-create-finalized-commit)
  (:import-from #:screenshotbot/user-api
                #:current-company)
  (:import-from #:screenshotbot/api/core
                #:api-error
                #:defapi)
  (:import-from #:screenshotbot/model/batch
                #:finalize-batch
                #:find-batches-for-commit)
  (:local-nicknames (#:dto #:screenshotbot/api/model)))
(in-package :screenshotbot/api/finalized-commit)

(defun %parse-body ()
  (let ((body (hunchentoot:raw-post-data :force-text t)))
    (decode-json body 'dto:finalized-commit)))

(defmethod to-dto ((self finalized-commit))
  (make-instance 'dto:finalized-commit
                 :commit (finalized-commit-hash self)))

(defapi (%post-finalized-commit :uri "/api/finalized-commit" :method :post
                                :use-yason t :ci t) ()
  (assert (current-company))
  (let ((input (%parse-body)))
    (unless (dto:finalized-commit-hash input)
      (api-error "`commit` field not present"))
    (let ((finalized-commit (find-or-create-finalized-commit
                             (current-company)
                             (dto:finalized-commit-hash input))))
      (trigger-callbacks finalized-commit)
      (to-dto finalized-commit))))

(defapi (%list-finalized-commit :uri "/api/finalized-commit" :method :get
         :wrap-success nil
                                :use-yason t)
        (commit)
  (auth:can-view! (current-company))
  (mapcar #'to-dto
   (find-finalized-commits (current-company) commit)))

(defun trigger-callbacks (finalized-commit)
  (loop for batch in (find-batches-for-commit
                      :commit (finalized-commit-hash finalized-commit)
                      :company (finalized-commit-company finalized-commit))
        do (finalize-batch batch)))
