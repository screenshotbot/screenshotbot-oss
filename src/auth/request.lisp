;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :auth/request
  (:use #:cl
        #:auth)
  (:import-from #:core/installation/installation
                #:*installation*)
  (:import-from #:core/installation/auth
                #:company-for-request)
  (:import-from #:auth/viewer-context
                #:logged-in-with-company-viewer-context
                #:sso-viewer-context)
  (:local-nicknames (#:viewer-context #:auth/viewer-context)))
(in-package :auth/request)

(defclass abstract-authenticated-request ()
  ((user :initarg :user
         :initform nil
         :accessor request-user)
   (%viewer-context :initarg :viewer-context
                    :initform (make-instance 'viewer-context:anonymous-viewer-context)
                    :accessor auth:viewer-context)
   (account :initarg :account
            :initform nil
            :accessor request-account
            :documentation "In screenshotbot this is called a `company`. But this is any account
 object that the user is accessing.")))

(defclass authenticated-request (abstract-authenticated-request
                                 hunchentoot:request)
  ())

(defmethod authenticate-request (request))

(defmethod hunchentoot:acceptor-dispatch-request :around
    (acceptor
     (request authenticated-request))
  (auth:with-sessions ()
    (authenticate-request request)
    (call-next-method)))

(defgeneric account-from-script-name (request)
  (:documentation "If the URL forces a specific account, return it here.")
  (:method (request)
    nil))

(defmethod auth:authenticate-request ((request authenticated-request))
  (unless (auth:request-user request) ;; Might happen in tests
    (alexandria:when-let ((user (auth:session-value :user)))
      (let ((sso-company (auth:session-value :sso-company))
            (account-from-script-name (account-from-script-name request)))
        (let ((vc
                (cond
                  (account-from-script-name
                   ;; TODO: site-admin?
                   (let ((vc (make-instance 'logged-in-with-company-viewer-context
                                            :company account-from-script-name
                                            :user user)))
                     (cond
                       ((auth:can-viewer-view vc account-from-script-name)
                        vc)
                       (t
                        (error 'no-access-error :obj account-from-script-name
                               :user user)))))
                  (sso-company
                   (make-instance 'sso-viewer-context
                                  :company sso-company
                                  :user user))
                  (t
                   (make-default-viewer-context
                    request user)))))
          (setf (auth:request-user request) user)
          (setf (auth:viewer-context request)
                vc)
          (unless (auth:request-account request)
            (alexandria:when-let ((company (or
                                            (company-for-request *installation* request)
                                            sso-company)))
              (cond
                ((auth:can-viewer-view vc company)
                 (setf (auth:request-account request) company))
                (t
                 (warn "Could not set company for user: ~a, ~a"
                       company
                       user))))))))))


(defun current-user ()
  (and
   (boundp 'hunchentoot:*request*)
   (auth:request-user hunchentoot:*request*)))

(defmethod make-default-viewer-context (request user)
  (make-instance 'viewer-context:normal-viewer-context
                 :user user))

(defun (setf current-user) (user &key expires-in
                                   viewer-context)
  (maybe-reset-session user)
  (setf (auth:session-value :user :expires-in expires-in) user)
  (setf (auth:request-user hunchentoot:*request*) user)
  (setf (auth:viewer-context hunchentoot:*request*)
        (or
         viewer-context
         (make-default-viewer-context
          hunchentoot:*request*
          user)))
  user)

(defun maybe-reset-session (user)
  ;; If the user has not changed, don't reset-sessions. This avoids
  ;; race conditions when a user has two separate OAuth flows
  ;; happening in parallel.
  
  (unless (equal user
                 (auth:session-value :user))
    (auth:reset-session)))

(defun logged-in-p ()
  (auth:current-user))
