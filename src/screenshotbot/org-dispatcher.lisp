;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/org-dispatcher
  (:use #:cl)
  (:import-from #:screenshotbot/server
                #:no-access-error-page
                #:request
                #:org-dispatcher)
  (:import-from #:gk
                #:defgk)
  (:import-from #:auth
                #:no-access-error)
  (:import-from #:auth/request
                #:account-from-script-name)
  (:import-from #:screenshotbot/model/company
                #:company
                #:company-for-slug)
  (:import-from #:util/store/object-id
                #:find-by-oid))
(in-package :screenshotbot/org-dispatcher)

(defgk :org-url)

(define-condition not-found-error (error)
  ())

(defun %split-script-name (script-name)
  (cond
    ((str:starts-with-p "/org/" script-name)
     (let ((parts (str:split "/" script-name :limit 4)))
       (values (format nil "/~a" (fourth parts))
               (third parts))))
    (t
     script-name)))

(defmethod hunchentoot:script-name ((request request))
  (let ((script-name (call-next-method)))
    (%split-script-name script-name)))

(defmethod get-company-from-name (org-name)
  (or
    (when (cl-ppcre:scan "^[a-f0-9]{24}$" org-name)
      (let ((company (find-by-oid org-name)))
        (when (typep company 'company)
          company)))
    (company-for-slug org-name)))

(defmethod account-from-script-name ((request request))
  (multiple-value-bind (script-name org-name)
      (hunchentoot:script-name request)
    (declare (ignore script-name))
    (let ((company (get-company-from-name org-name)))
      (cond
        ((and org-name (not company))
         (error 'not-found-error))
        (company
         (when (gk:check :org-url company)
           company))
        (t
         nil)))))

(defmethod hunchentoot:acceptor-dispatch-request :around ((self org-dispatcher)
                                                          request)
  (handler-case
      (call-next-method)
    (not-found-error (e)
      (setf (hunchentoot:return-code*) hunchentoot:+http-not-found+)
      (hunchentoot:abort-request-handler))
    (no-access-error (e)
      ;; This same code is also in %HANDLER-WRAP, but that is "nicer"
      ;; because it has context of the current user, which can be used
      ;; to give people ways to switch orgs, or the site admin to
      ;; escalate permissions. We probably need to add those to this
      ;; access page in the future.
      (markup:write-html
       (no-access-error-page)))))

