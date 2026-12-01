(defpackage #:screenshotbot/scim/settings
  (:use #:cl)
  (:import-from #:screenshotbot/settings-api
                #:defsettings
                #:settings-template)
  (:import-from #:screenshotbot/scim/model
                #:scim-configs-for-company
                #:scim-config-company
                #:scim-token-audit-log
                #:scim-token-audit-log-action
                #:scim-token-audit-log-token-suffix
                #:scim-config-token
                #:scim-config)
  (:import-from #:nibble
                #:nibble)
  (:import-from #:core/ui/simple-card-page
                #:simple-card-page
                #:confirmation-page)
  (:import-from #:util/copying
                #:copying)
  (:import-from #:screenshotbot/model/company
                #:company
                #:company-admin-p)
  (:import-from #:screenshotbot/server
                #:defhandler)
  (:import-from #:screenshotbot/template
                #:app-template)
  (:import-from #:screenshotbot/login/common
                #:with-login)
  (:import-from #:auth/viewer-context
                #:viewer-context-company
                #:viewer-context-recovery-token
                #:recovery-viewer-context)
  (:import-from #:util/store/object-id
                #:find-by-oid
                #:oid)
  (:import-from #:screenshotbot/audit-log
                #:activity-log-actor)
  (:import-from #:screenshotbot/dashboard/audit-log
                #:render-audit-logs
                #:describe-audit-log)
  (:import-from #:screenshotbot/login/recovery-token
                #:recovery-token))
(in-package #:screenshotbot/scim/settings)

(named-readtables:in-readtable markup:syntax)

(defsettings scim-settings
             :name "scim"
             :section :organization
             :title "SCIM"
             :handler (lambda ()
                        (scim-settings-page)))

(defun settings-scim-page-url ()
  "/settings/scim")

(defun recovery-scim-page-url (company)
  "The SCIM page for a recovery session. The recovery menu in
saml/settings.lisp links here too."
  (hex:make-url "/company/:oid/scim" :oid (oid company)))

(defun company-recovery-viewer-context (company)
  "The request's RECOVERY-VIEWER-CONTEXT, if it's for COMPANY."
  (let ((vc (auth:viewer-context hunchentoot:*request*)))
    (when (and (typep vc 'recovery-viewer-context)
               (eql company (viewer-context-company vc)))
      vc)))

(defun scim-principal (company)
  "Who is changing COMPANY's SCIM configuration: a company admin, or the
recovery token from a recovery session. NIL if neither."
  (let ((user (auth:current-user)))
    (cond
      (user
       (when (company-admin-p company user)
         user))
      (t
       (let ((vc (company-recovery-viewer-context company)))
         (when vc
           (viewer-context-recovery-token vc)))))))

(defun check-principal! (company)
  "Nibbles re-check access, since admin rights could have changed (or the
recovery session expired) since the page was rendered."
  (assert (gk:check :scim-allowed company))
  (or (scim-principal company)
      (error "You must be an admin to configure SCIM")))

(defun scim-return-url (company)
  (cond
    ((auth:current-user)
     (settings-scim-page-url))
    (t
     (recovery-scim-page-url company))))

(defun scim-settings-page ()
  (let ((company (auth:current-company)))
    <settings-template>
      <scim-config-card company=company />
    </settings-template>))

(defhandler (company-scim-page :uri "/company/:oid/scim") (oid)
  "The SCIM page for a recovery session. Logged in users go to Settings."
  (let ((company (find-by-oid oid)))
    (check-type company company)
    (cond
      ((and (not (auth:current-user))
            (company-recovery-viewer-context company))
       <app-template title= "Screenshotbot: SCIM" >
         <scim-config-card company=company />
       </app-template>)
      (t
       (with-login ()
         (hex:safe-redirect (settings-scim-page-url)))))))

(markup:deftag scim-config-card (&key company)
  (cond
   ((not (gk:check :scim-allowed company))
    <div class="alert alert-warning">
      <strong>SCIM is currently disabled.</strong>
      Please <a href="/ticket/create">contact us</a> to enable SCIM for this organization
    </div>)
   ((not (scim-principal company))
    <div class="alert alert-info">
      You must be an organization Admin to update the SCIM configuration
    </div>)
   (t
    <markup:merge-tag>
    <div class="card">
      <div class="card-header">
        <h3>SCIM</h3>
      </div>

      <div class="card-body">
        <h4>Bearer tokens</h4>

        <table class="table border">
          <thead>
            <th>Token</th>
            <th>Actions</th>
          </thead>
        ,@(loop for config in (fset:convert 'list (scim-configs-for-company company))
                collect
                <tr>
                  <td>
                  Bearer ,(last-four (scim-config-token config))
                  </td>
                  <td>
                    <form method="post" action=(copying (config) (nibble () (%delete-config config company))) >
                      <input type="submit" value="Delete" class="btn btn-danger" />
                    </form>
                  </td>
                </tr>)
        </table>
        <form method="post" action= (nibble () (%create-token-flow company))>
          <input type="submit" value="Create Token" class="btn btn-secondary"/>
        </form>
      </div>

      <div class="card-footer">
        <input type="submit" value="Save" class="btn btn-primary" />
      </div>
    </div>
    <render-audit-logs type= 'scim-token-audit-log
                       company=company
                       title= "Token changes" />
    </markup:merge-tag>)))

(defun %create-token-flow (company)
  (check-principal! company)
  (let ((config (make-instance 'scim-config :company company)))
    (log-token-change config company :created)
    ;; :ONCE, so the token can't be read again later from the
    ;; browser's history: a nibble made in a recovery session has no
    ;; user, so anyone using this browser session could open it.
    (hex:safe-redirect
     (nibble (:once t)
       (show-new-token config company)))))

(defun show-new-token (config company)
  ;; Re-check, e.g. the recovery session might have expired.
  (check-principal! company)
  (assert (eql company (scim-config-company config)))
  (setf (hunchentoot:header-out :cache-control) "no-store")
  <simple-card-page>
    <div class="mb-1">
      <label for="token" class="form-label">
        Your new SCIM token
      </label>
      <input type="text" disabled="disabled" value=(scim-config-token config) class="form-control" />
    </div>
    <div class="card-footer">
      <a href= (scim-return-url company) class="btn btn-primary">Done</a>
    </div>
  </simple-card-page>)

(defun log-token-change (config company action)
  (make-instance 'scim-token-audit-log
                 :company company
                 :actor (check-principal! company)
                 :action action
                 :token-suffix (str:substring -4 nil (scim-config-token config))))

(defun go-home (company)
  (hex:safe-redirect (scim-return-url company)))

(defun %delete-config (config company)
  "COMPANY is captured when the page renders, since CONFIG might already
be deleted (e.g. a double click)."
  (check-principal! company)
  (confirmation-page
   :yes (nibble ()
          (check-principal! company)
          (unless (bknr.indices:object-destroyed-p config)
            (assert (eql company (scim-config-company config)))
            (log-token-change config company :deleted)
            (bknr.datastore:delete-object config))
          (go-home company))
   :no (nibble ()
         (go-home company))
   "Delete this token? Any SCIM clients using this token will start failing."))

(defun last-four (str)
  (format nil "********~a"
          (str:substring (- (length str) 4) nil str)))

(defmethod describe-audit-log ((self scim-token-audit-log))
  (format nil "SCIM token ********~a ~a by ~a"
          (scim-token-audit-log-token-suffix self)
          (string-downcase (scim-token-audit-log-action self))
          (let ((actor (activity-log-actor self)))
            (typecase actor
              (recovery-token "a recovery token")
              (null "unknown")
              (t (auth:user-email actor))))))
