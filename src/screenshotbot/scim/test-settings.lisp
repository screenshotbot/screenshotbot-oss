;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/scim/test-settings
  (:use #:cl
        #:fiveam)
  (:import-from #:screenshotbot/scim/settings
                #:company-scim-page
                #:recovery-scim-page-url
                #:scim-settings-page
                #:scim-principal
                #:scim-return-url
                #:%create-token-flow
                #:show-new-token
                #:%delete-config)
  (:import-from #:screenshotbot/scim/model
                #:scim-config
                #:scim-configs-for-company)
  (:import-from #:screenshotbot/testing
                #:with-installation
                #:with-test-user)
  (:import-from #:util/testing
                #:screenshot-static-page
                #:with-fake-request)
  (:import-from #:util/store/store
                #:with-test-store)
  (:import-from #:util/store/object-id
                #:oid)
  (:import-from #:screenshotbot/model/company
                #:company)
  (:import-from #:screenshotbot/login/recovery-token
                #:make-recovery-token)
  (:import-from #:auth/viewer-context
                #:recovery-viewer-context)
  (:import-from #:screenshotbot/scim/model
                #:scim-token-audit-log)
  (:import-from #:screenshotbot/audit-log
                #:audit-logs-for-company
                #:activity-log-actor)
  (:import-from #:screenshotbot/scim/model
                #:scim-token-audit-log-action
                #:scim-config-token)
  (:import-from #:screenshotbot/dashboard/audit-log
                #:describe-audit-log)
  (:import-from #:screenshotbot/model/user
                #:make-user))
(in-package :screenshotbot/scim/test-settings)

(util/fiveam:def-suite)

(def-fixture recovery (&key (enabled t))
  (with-test-store ()
    (with-installation ()
      (with-fake-request ()
        (auth:with-sessions ()
          (let* ((company (make-instance 'company))
                 (recovery-token (make-recovery-token company)))
            (gk:create :scim-allowed)
            (when enabled
              (gk:allow :scim-allowed company))
            (flet ((use-recovery-viewer-context (&key (company company))
                     (setf (auth:viewer-context hunchentoot:*request*)
                           (make-instance 'recovery-viewer-context
                                          :company company
                                          :recovery-token recovery-token))))
              (&body))))))))

(defun render (company)
  "The rendered SCIM page, or NIL if we got something else, e.g. a login
page or a redirect."
  (let ((res (catch 'hunchentoot::handler-done
               (handler-case (company-scim-page :oid (oid company))
                 (hex:redirected () nil)))))
    (when res
      (markup:write-html res))))

(test recovery-session-sees-the-scim-page
  (with-fixture recovery ()
    (use-recovery-viewer-context)
    (make-instance 'scim-config :company company :token "abcdefgh1234")
    (let ((html (render company)))
      (is (str:containsp "Create a SCIM token" html))
      (is (str:containsp "********1234" html))
      (is (not (str:containsp "abcdefgh" html))))))

(test recovery-session-is-only-for-its-company
  (with-fixture recovery ()
    (let ((other (make-instance 'company)))
      (gk:allow :scim-allowed other)
      (use-recovery-viewer-context :company other)
      (is (eql nil (scim-principal company)))
      ;; Not logged in, so this is the login page, not the SCIM page
      (is (not (str:containsp "Create a SCIM token" (or (render company) "")))))))

(test recovery-session-without-the-gatekeeper
  (with-fixture recovery (:enabled nil)
    (use-recovery-viewer-context)
    (is (str:containsp "SCIM is currently disabled" (render company)))
    (signals error
      (%create-token-flow company))))

(test anonymous-cant-change-scim
  (with-fixture recovery ()
    (signals error
      (%create-token-flow company))
    (is (fset:empty? (scim-configs-for-company company)))))

(test recovery-session-can-create-and-delete-tokens
  (with-fixture recovery ()
    (use-recovery-viewer-context)
    (signals hex:redirected
      (%create-token-flow company))
    (let ((config (fset:arb (scim-configs-for-company company))))
      (is-true config)
      (finishes (%delete-config config company)))
    (is (equal (recovery-scim-page-url company)
               (scim-return-url company)))))

(test logged-in-admins-see-the-settings-page
  (with-test-store ()
    (with-test-user (:user user :company company :logged-in-p t)
      (setf (roles:user-role company user) 'roles:admin)
      (gk:create :scim-allowed)
      (gk:allow :scim-allowed company)
      (is (str:containsp "Create a SCIM token" (markup:write-html (scim-settings-page))))
      (is (equal "/settings/scim" (scim-return-url company)))
      (signals hex:redirected
        (company-scim-page :oid (oid company))))))

(test logged-in-non-admins-cant-change-scim
  (with-test-store ()
    (with-test-user (:user user :company company :logged-in-p t)
      (setf (roles:user-role company user) 'roles:standard-member)
      (gk:create :scim-allowed)
      (gk:allow :scim-allowed company)
      (is (str:containsp "You must be an organization Admin"
                         (markup:write-html (scim-settings-page))))
      (signals error
        (%create-token-flow company)))))

(test new-token-page-shows-the-token-to-the-recovery-session
  (with-fixture recovery ()
    (use-recovery-viewer-context)
    (let ((config (make-instance 'scim-config :company company :token "abcdefgh1234")))
      (is (str:containsp "abcdefgh1234" (markup:write-html (show-new-token config company))))
      (is (equal "no-store" (hunchentoot:header-out :cache-control))))))

(test new-token-page-needs-access-when-its-opened
  (with-fixture recovery ()
    (let ((config (make-instance 'scim-config :company company :token "abcdefgh1234")))
      ;; e.g. the recovery session expired, or someone else is using
      ;; the browser
      (signals error
        (show-new-token config company)))))

(test new-token-page-is-only-for-its-company
  (with-fixture recovery ()
    (use-recovery-viewer-context)
    (let ((config (make-instance 'scim-config :company (make-instance 'company))))
      (signals error
        (show-new-token config company)))))

(test describe-scim-token-audit-log
  (with-fixture recovery ()
    (is (equal "SCIM token ********1234 created by a recovery token"
               (describe-audit-log
                (make-instance 'scim-token-audit-log
                               :company company
                               :actor recovery-token
                               :action :created
                               :token-suffix "1234"))))
    (is (equal "SCIM token ********1234 deleted by admin@example.com"
               (describe-audit-log
                (make-instance 'scim-token-audit-log
                               :company company
                               :actor (make-user :email "admin@example.com")
                               :action :deleted
                               :token-suffix "1234"))))))

(test token-changes-are-audit-logged
  (with-fixture recovery ()
    (use-recovery-viewer-context)
    (signals hex:redirected
      (%create-token-flow company))
    (let* ((config (fset:arb (scim-configs-for-company company)))
           (suffix (str:substring -4 nil (scim-config-token config))))
      (destructuring-bind (log) (audit-logs-for-company company 'scim-token-audit-log)
        (is (eql :created (scim-token-audit-log-action log)))
        (is (eql recovery-token (activity-log-actor log))))
      (is (str:containsp (format nil "SCIM token ********~a created by a recovery token" suffix)
                         (render company))))))

(def-fixture screenshot-state (&key (role 'roles:admin) (enabled t))
  (with-test-store ()
    (with-test-user (:user user :company company :logged-in-p t)
      (setf (roles:user-role company user) role)
      (gk:create :scim-allowed)
      (when enabled
        (gk:allow :scim-allowed company))
      (&body))))

(test screenshot-settings-page
  (with-fixture screenshot-state ()
    ;; Fixed tokens, so the screenshot doesn't change
    (make-instance 'scim-config :company company :token "token-aaaaaaaa1234")
    (make-instance 'scim-config :company company :token "token-bbbbbbbb5678")
    (screenshot-static-page
     :screenshotbot
     "scim-settings-page"
     (scim-settings-page))))

(test screenshot-settings-page-without-tokens
  (with-fixture screenshot-state ()
    (screenshot-static-page
     :screenshotbot
     "scim-settings-page-without-tokens"
     (scim-settings-page))))

(test screenshot-settings-page-for-non-admins
  (with-fixture screenshot-state (:role 'roles:standard-member)
    (screenshot-static-page
     :screenshotbot
     "scim-settings-page-for-non-admins"
     (scim-settings-page))))

(test screenshot-settings-page-when-disabled
  (with-fixture screenshot-state (:enabled nil)
    (screenshot-static-page
     :screenshotbot
     "scim-settings-page-when-disabled"
     (scim-settings-page))))

(test screenshot-recovery-page
  (with-fixture recovery ()
    (use-recovery-viewer-context)
    (make-instance 'scim-config :company company :token "token-aaaaaaaa1234")
    (screenshot-static-page
     :screenshotbot
     "scim-recovery-page"
     (company-scim-page :oid (oid company)))))

(test settings-page-shows-the-idp-settings
  (with-fixture recovery ()
    (use-recovery-viewer-context)
    (let ((html (render company)))
      (is (str:containsp "/scim/v2" html))
      (is (str:containsp "userName" html))
      (is (str:containsp "documentation/single-sign-on/scim" html)))))
