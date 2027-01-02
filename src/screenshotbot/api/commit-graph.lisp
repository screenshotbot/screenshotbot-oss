;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(uiop:define-package :screenshotbot/api/commit-graph
  (:use #:cl
        #:alexandria
        #:screenshotbot/api/core
        #:screenshotbot/model/commit-graph
        #:screenshotbot/user-api)
  (:import-from #:util/events
                #:push-event
                #:with-tracing)
  (:import-from #:screenshotbot/model/commit-graph
                #:commit-graph-refs
                #:commit-graph-set-ref
                #:merge-dag-into-commit-graph)
  (:local-nicknames (#:dto #:screenshotbot/api/model)))
(in-package :screenshotbot/api/commit-graph)

(defun %merge-dags (repo-url new-dag)
  (log:info "Updating commit graph for ~S and ~S" (current-company) repo-url)
  (with-tracing (:merge-dags :repo-url repo-url)
    (let* ((commit-graph (find-or-create-commit-graph
                          (current-company)
                          repo-url)))
      (merge-dag-into-commit-graph commit-graph
                                   new-dag))))


(auto-restart:with-auto-restart ()
 (defun %update-commit-graph-v2 (repo-url graph-json)
   (%merge-dags repo-url (dag:read-from-stream (make-string-input-stream graph-json)))))

(defun update-commit-graph-for-text (repo-url data)
  (%merge-dags repo-url
               (dag:read-from-stream
                (make-string-input-stream data)
                :format :text)))

(defapi (update-commit-graph :uri "/api/commit-graph" :method :post :ci t) (repo-url graph-json format
                                                                               refs)
  ;; do nothing with this for the moment
  (cond
    ((string-equal "text" format)
     (update-commit-graph-for-text repo-url
                                   (hunchentoot:raw-post-data :want-stream nil
                                                              :force-text t)))
    (t
     (%update-commit-graph-v2 repo-url graph-json)
     
     (cond
       ((str:non-empty-string-p refs)
        (log:info "Using new commit graph api")
        (push-event :commit-graph-api-with-refs :company (format nil "~a" (auth:current-company)))
        (update-refs :repo-url repo-url
                     :refs refs))
       (t
        (push-event :commit-graph-old-flow :session-id (hunchentoot:header-in* :x-cli-session-id)
                                           :branch (hunchentoot:parameter :branch)
                                           :repo-url repo-url
                    :refs refs
                    :client-version (hunchentoot:header-in* :x-client-version))))
     "OK")))

(defvar *max-refs-in-response* 200
  "The most refs GET /api/commit-graph/refs returns. Some repos have
thousands of stored refs (one per branch CI ever ran on), and the
CLI downloads them on every run.")

(defun ref-timestamp (dag sha)
  "When the server first saw SHA, or 0 if it's not in DAG or we don't
know.

Commits stored before timestamps were added (Feb 2025) are restored
with the timestamp slot unbound, since the store doesn't run
initforms."
  (or
   (unless (str:emptyp sha)
     (let ((commit (dag:get-commit dag sha)))
       (when (and commit
                  (slot-boundp commit 'dag::ts))
         (dag:commit-timestamp commit))))
   0))

(defun recent-refs (commit-graph &key (limit *max-refs-in-response*))
  "Up to LIMIT of COMMIT-GRAPH's refs as (name . sha), the ones whose
commits the server saw most recently first.

Returning fewer refs is safe for the CLI: it only uses them to skip
branch tips the server already has (anything else goes through
/check-wants) and as `have` lines for git-upload-pack, where recent
commits are the useful ones."
  (let* ((dag (commit-graph-dag commit-graph))
         (refs (loop for (name . sha) in (fset:convert 'list (commit-graph-refs commit-graph))
                     collect (list (ref-timestamp dag sha) name sha)))
         (refs (stable-sort refs #'> :key #'first)))
    (loop for (nil name sha) in refs
          for i below limit
          collect (cons name sha))))

(defapi (get-refs :uri "/api/commit-graph/refs" :method :get :wrap-success nil :ci t) (repo-url)
  (let ((commit-graph (find-or-create-commit-graph (current-company) repo-url)))
    (or
     (loop for (name . sha) in (recent-refs commit-graph)
           collect (make-instance 'dto:git-ref
                                  :name name
                                  :sha sha))
     #())))


(defapi (update-refs :uri "/api/commit-graph/refs" :method :post) (repo-url refs)
  "This isn't intended to be used in prod at the moment, it's mostly a convenience for testing"
  (let ((commit-graph (find-or-create-commit-graph (current-company) repo-url))
        (refs (dto:decode-json refs '(:list dto:git-ref))))
    (loop for ref in refs
          do (commit-graph-set-ref commit-graph (dto:git-ref-name ref)
                                   (dto:git-ref-sha ref)))))

(defapi (%check-shas :uri "/api/commit-graph/check-wants" :wrap-success nil :ci t) (repo-url shas)
  "Given a set of SHAs, return a list of all SHAs that are not available
in the repo. The `want` is a reference to the git-upload-pack API."
  (let* ((commit-graph (find-or-create-commit-graph (current-company) repo-url))
         (dag (commit-graph-dag commit-graph)))
    (let ((shas (json:decode-json-from-string shas)))
      (unless shas
        (push-event :check-wants-with-empty-shas))
      (loop for sha in shas
            unless (dag:get-commit dag sha)
              collect sha))))
