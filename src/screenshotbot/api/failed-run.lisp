;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/api/failed-run
  (:use #:cl)
  (:import-from #:screenshotbot/api/core
                #:api-error
                #:*dtd*
                #:defapi)
  (:import-from #:screenshotbot/model/failed-run
                #:failed-runs-for-company
                #:failed-run-commit
                #:failed-run-channel
                #:failed-run)
  (:import-from #:screenshotbot/user-api
                #:channel-name
                #:current-company)
  (:import-from #:json-mop
                #:json-serializable-class)
  (:import-from #:screenshotbot/model/company
                #:find-or-create-channel)
  (:local-nicknames (#:dto #:screenshotbot/api/model)))
(in-package :screenshotbot/api/failed-run)

(defun parse-body (class-name)
  (let ((body (hunchentoot:raw-post-data :force-text t)))
    (json-mop:json-to-clos body class-name)))

(defun to-dto (ret)
  (make-instance 'dto:failed-run
                 :id (bknr.datastore:store-object-id ret)
                 :channel (channel-name (failed-run-channel ret))
                 :commit (failed-run-commit ret)))

(defapi (%put-failed-run :uri "/api/failed-run" :method :put
         :use-yason t :ci t) ()
  (assert (current-company))
  (let ((input (parse-body 'dto:failed-run)))
    (let ((ret
            (make-instance 'failed-run
                           :channel (find-or-create-channel
                                     (current-company)
                                     (dto:failed-run-channel input))
                           :company (current-company)
                           :commit (dto:failed-run-commit input))))
      (to-dto ret))))

(defapi (%list-failed-runs :uri "/api/failed-run" :method :get
                           :use-yason t
                           :listp t) ()
  (let ((runs (failed-runs-for-company (current-company))))
    (loop for run in runs
          collect (to-dto run))))
