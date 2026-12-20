;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :auth/viewer-context
  (:use #:cl)
  (:export
   #:viewer-context-user
   #:viewer-context
   #:api-viewer-context
   #:normal-viewer-context
   #:anonymous-viewer-context
   #:email-viewer-context
   #:viewer-context-api-key
   #:sso-viewer-context
   #:recovery-viewer-context
   #:viewer-context-recovery-token
   #:viewer-context-company))
(in-package :auth/viewer-context)

(defclass abstract-viewer-context ()
  ()
  (:documentation "The same viewer might view the object through different contexts. For
example a viewer viewer via API or browser should have different
permissions. Or a super-admin might not want to browse with
super-admin priviledges by default."))

(defclass logged-in-viewer-context (abstract-viewer-context)
  ((user :initarg :user
         :reader viewer-context-user)))

(defclass logged-in-with-company-viewer-context (logged-in-viewer-context)
  ((company :initarg :company
            :reader viewer-context-company))
  (:documentation "The company is forced to a specific company, for instance if the URL
or domain points to this company. In this VC, the user cannot see
objects of other companies even if they are member of that other
company."))

(defclass api-viewer-context (logged-in-viewer-context)
  ((api-key :initarg :api-key
            :reader viewer-context-api-key)))

(defclass normal-viewer-context (logged-in-viewer-context)
  ())

(defclass sso-viewer-context (logged-in-viewer-context)
  ((company :initarg :company
            :reader viewer-context-company)))

(defclass viewer-context (normal-viewer-context)
  ())

(defclass anonymous-viewer-context (abstract-viewer-context)
  ())

(defclass recovery-viewer-context (abstract-viewer-context)
  ((company :initarg :company
            :reader viewer-context-company)
   (recovery-token :initarg :recovery-token
                   :reader viewer-context-recovery-token
                   :documentation "The recovery token that was redeemed, e.g. for audit logs."))
  (:documentation "A session that redeemed a recovery token for COMPANY, e.g. because
its SSO is broken. Nobody is logged in, so there's no user."))

(defclass site-admin-viewer-context (normal-viewer-context)
  ())

(defclass email-viewer-context (logged-in-viewer-context)
  ((user :initarg :user
         :reader viewer-context-user))
  (:documentation "Information being sent over an email. Technically not a 'logged-in'
viewer context, but I suppose the user is logged in to their email
address so it's logged in in that sense."))
