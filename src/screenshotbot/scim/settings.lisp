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
        <p class="text-muted">
          SCIM lets your Identity Provider (IdP), such as Okta or Microsoft Entra ID, manage who has access to Screenshotbot. When you assign someone to Screenshotbot in your IdP, they get access, and when you unassign or deactivate them, they lose it. SCIM only manages users: users still sign in with SAML or your other sign-in method.
          <a href= (docs-url) >Read the documentation</a>
        </p>

        <h4>Step 1: Create a SCIM token</h4>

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
        <p class="text-muted mt-2">
          You can create more than one token. To rotate a token, create a new one, update your IdP to use it, and then delete the old one. Once a token is deleted, any IdP still using it will start failing.
        </p>

        <h4 class="mt-4">Step 2: Set up provisioning in your IdP</h4>

        <copyable-value label= "SCIM base URL"
                        value= (scim-base-url) />
        <ul>
          <li><strong>Authentication</strong>: HTTP header, with the token from Step 1 as the Bearer token</li>
          <li><strong>Unique identifier for users</strong>: <tt>userName</tt>, which must be the user's email address</li>
        </ul>

        <p>In Okta, enable SCIM provisioning on the app you created for SAML, then on the <em>Provisioning</em> tab:</p>
        <ol>
          <li>Under <em>Integration</em>, enter the values above. For <em>Supported provisioning actions</em>, choose <em>Push New Users</em> and <em>Push Profile Updates</em>. Click <em>Test Connector Configuration</em>, then <em>Save</em>.</li>
          <li>Under <em>To App</em>, enable <em>Create Users</em>, <em>Update User Attributes</em> and <em>Deactivate Users</em>.</li>
        </ol>

        <h4 class="mt-4">What gets synced</h4>
        <ul>
          <li><strong>New users</strong>: when you assign a user in your IdP, Screenshotbot creates them as a member of your organization.</li>
          <li><strong>Existing users</strong>: users who were already in your organization are matched by email address.</li>
          <li><strong>Names</strong>: changes to a user's name are synced.</li>
          <li><strong>Deactivation</strong>: when you deactivate or unassign a user, they lose access to your organization. Screenshotbot doesn't delete users, so their history is kept. If you reactivate them, they get their access back.</li>
        </ul>
        <p class="mb-1">Some things aren't synced:</p>
        <ul class="mb-0">
          <li>Groups aren't supported. Don't enable <em>Push Groups</em>.</li>
          <li>Changes to a user's email address aren't synced.</li>
          <li>Organization Owners can't be deactivated through SCIM. <a href= "/ticket/create">Contact us</a> if you need to remove an Owner.</li>
        </ul>
      </div>
    </div>
    <render-audit-logs type= 'scim-token-audit-log
                       company=company
                       title= "Token changes" />
    </markup:merge-tag>)))

(defun docs-url ()
  ;; Not every installation serves the documentation.
  "https://screenshotbot.io/documentation/single-sign-on/scim")

(defun scim-base-url ()
  (hex:make-full-url hunchentoot:*request* "/scim/v2"))

(markup:deftag copyable-value (&key label value)
  ;; Like the one on the SSO page, which this can't use: the SAML
  ;; module isn't loaded everywhere.
  <div class="mb-2">
    <label class="form-label">,(progn label)</label>
    <div class="input-group">
      <input type="text" class="form-control font-monospace" readonly="readonly" value=value />
      <button type="button" class="btn btn-outline-secondary"
              onclick="navigator.clipboard.writeText(this.parentElement.querySelector('input').value)" >Copy</button>
    </div>
  </div>)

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
      <div class="text-muted mb-2">
        Copy the token now, since you won't be able to see it again. Use it as the Bearer token in your IdP.
      </div>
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
