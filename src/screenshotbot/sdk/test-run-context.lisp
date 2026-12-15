;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/sdk/test-run-context
  (:use #:cl
        #:fiveam)
  (:import-from #:screenshotbot/sdk/run-context
                #:run-directory
                #:try-make-relative-to-git-root
                #:git-repo
                #:fix-commit-hash
                #:run-context-dto
                #:run-context-to-dto
                #:work-branch-is-release-branch-p
                #:run-context-metadata
                #:parse-shard-spec
                #:with-flags-from-run-context
                #:flags-run-context
                #:run-context
                #:env-reader-run-context
                #:invalid-pull-request
                #:validate-pull-request)
  (:import-from #:alexandria
                #:assoc-value)
  (:import-from #:screenshotbot/sdk/env
                #:buildkite-env-reader
                #:github-actions-env-reader
                #:env-reader
                #:make-env-reader)
  (:import-from #:cl-mock
                #:answer
                #:if-called)
  (:import-from #:fiveam-matchers/errors
                #:signals-error-matching
                #:error-with-string-matching)
  (:import-from #:fiveam-matchers/core
                #:is-equal-to
                #:assert-that)
  (:import-from #:fiveam-matchers/has-length
                #:has-length)
  (:import-from #:fiveam-matchers/strings
                #:matches-regex
                #:contains-string)
  (:import-from #:cl-fad
                #:pathname-absolute-p)
  (:import-from #:tmpdir
                #:with-tmpdir)
  (:local-nicknames (#:run-context #:screenshotbot/sdk/run-context)
                    (#:git #:screenshotbot/sdk/git)
                    (#:dto #:screenshotbot/api/model)
                    (#:flags #:screenshotbot/sdk/flags)
                    (#:test-git #:screenshotbot/sdk/test-git)))
(in-package :screenshotbot/sdk/test-run-context)


(util/fiveam:def-suite)

(def-fixture state ()
  (cl-mock:with-mocks ()
   (&body)))

(defvar *env-overrides* nil)

(defun fake-getenv (name)
  (assoc-value *env-overrides* name :test #'equal))

(defmacro with-env (bindings &body body)
  `(util:copying (*env-overrides*)
     ,@ (loop for (name var) in bindings
              collect
              `(push (cons (str:replace-all "-" "_" (string ,name)) ,var)
                     *env-overrides*))
     (cl-mock:if-called 'uiop:getenv #'fake-getenv)
     ,@body))

(test validate-pull-request
  (with-fixture state ()
    (flet ((%run (url)
             (validate-pull-request url)))
      (handler-case
          (%run nil)
        (invalid-pull-request ()
          (fail "Saw warning for nil")))
      (signals invalid-pull-request
        (%run "git@github.com:trhq/fast-example.git"))
      (is (equal nil (%run "git@github.com:tdrhq/fast-example.git")))
      (is (equal "https://github.com/tdrhq/fast-example/pulls/1" (%run "https://github.com/tdrhq/fast-example/pulls/1"))))))

(defclass test-run-context (env-reader-run-context
                            run-context)
  ()
  (:default-initargs :env (make-env-reader)))

(test parse-override-commit-hash-in-run-context
  (with-fixture state ()
    (with-env ((:circle-pull-request "http://foo"))
      (is (equal "http://foo"
                 (run-context:pull-request-url
                  (make-instance 'test-run-context
                                 :env (make-env-reader)))))))
  (with-fixture state ()
    (with-env ((:circle-sha1 "abcdabcdabcdabcdabcdabcdabcdabcdabcdabcd")
               (:circle-pull-request "http://foo"))
      (is (equal "abcdabcdabcdabcdabcdabcdabcdabcdabcdabcd"
                 (run-context:override-commit-hash
                  (make-instance 'test-run-context
                                 :env (make-env-reader)))))))
  (with-fixture state ()
    (with-env ((:circle-sha1 "abcdabcdabcdabcdabcdabcdabcdabcdabcdabcd")
               (:circle-pull-request ""))
      (is (equal "abcdabcdabcdabcdabcdabcdabcdabcdabcdabcd"
                 (run-context:override-commit-hash
                  (make-instance 'test-run-context
                                 :env (make-env-reader))))))))


(test parse-override-commit-hash-with-bitrise
  (with-fixture state ()
    (with-env ((:bitrise-git-commit "abcdabcdabcdabcdabcdabcdabcdabcdabcdabcd")
               (:bitriseio-pull-request-repository-url "https://bitbucket.org/tdrhq/fast-example"))
      (is (equal nil (run-context:pull-request-url
                      (make-instance 'test-run-context))))
      (is (equal "abcdabcdabcdabcdabcdabcdabcdabcdabcdabcd" (run-context:override-commit-hash
                         (make-instance 'test-run-context))))))

  (with-fixture state ()
    (with-env ((:bitrise-git-commit "abcdabcdabcdabcdabcdabcdabcdabcdabcdabcd")
               (:bitrise-pull-request "1")
               (:bitriseio-pull-request-repository-url "https://bitbucket.org/tdrhq/fast-example"))

      (is (equal "https://bitbucket.org/tdrhq/fast-example/pull-requests/1"
                 (run-context:pull-request-url
                  (make-instance 'test-run-context))))

      (is (equal "abcdabcdabcdabcdabcdabcdabcdabcdabcdabcd"
                 (run-context:override-commit-hash
                  (make-instance 'test-run-context)))))))

(defclass my-run-context (run-context
                          env-reader-run-context)
  ())

(test env-reader-happy-paths
  (with-fixture state ()
    (if-called 'git:merge-base
               (lambda (repo main commit)
                 "foo"))
    (let ((self (make-instance 'my-run-context
                               :env (make-instance 'env-reader))))
      (finishes (run-context:build-url self))
      (finishes (run-context:repo-url self))
      (finishes (run-context:work-branch self))
      (finishes (run-context:pull-request-url self))
      (finishes (run-context:channel self))
      (finishes (run-context:main-branch self))
      (finishes (run-context:override-commit-hash self))
      (finishes (run-context:commit-hash self))
      (finishes (run-context:merge-base self))
      (finishes (run-context:repo-clean-p self))
      (finishes (run-context:main-branch-hash self)))))

(test main-branch-hash-for-flags
  (with-fixture state ()
    (let ((flags:*main-branch-commit-hash* "foo"))
      (is (equal "foo"
                 (run-context:main-branch-hash (make-instance 'flags-run-context)))))))

(test with-flags
  (with-fixture state ()
    (let ((rc (make-instance 'run-context
                             :channel "foobar")))
      (with-flags-from-run-context (rc)
        ;; just test one thing for now
        (is (equal "foobar" flags:*channel*))))))

(test copies-work-branch
  (with-fixture state ()
    (let ((flags:*work-branch* "foo"))
      (is (equal "foo"
                 (run-context:work-branch (make-instance 'flags-run-context)))))))

(test parse-shard-spec
  (with-fixture state ()
    (let ((spec (parse-shard-spec "foo:1:3")))
      (is (equal "foo" (dto:shard-spec-key spec)))
      (is (equal 1 (dto:shard-spec-number spec)))
      (is (equal 3 (dto:shard-spec-count spec))))))

(test metadata-happy-path
  (with-fixture state ()
    (let* ((run-context (make-instance 'test-run-context))
           (metadata (run-context-metadata run-context)))
      #-windows
      (assert-that
       metadata
       (has-length 2))
      #+linux
      (assert-that
       (dto:metadata-value (second metadata))
       (contains-string "Linux"))
      #+darwin
      (assert-that
       (dto:metadata-value (second metadata))
       (contains-string "Darwin")))))

(test uname-should-not-crash
  (with-fixture state ()
    (let ((run-context (make-instance 'test-run-context)))
      (if-called 'uiop:run-program
                 (lambda (&rest args)
                   (error "uname crashed!")))
      (assert-that
       (run-context-metadata run-context)
       (has-length 2)))))

(test release-branch-regex-should-fix-main-branch--old-test!
  ;; There was a time before T1667, when we were converting the
  ;; main-branch to release-branch on the CLI side, it should be done
  ;; on the server side now.
  (with-fixture state ()
    (let ((run-context (make-instance 'test-run-context
                                      :main-branch "foo")))
      (is (equal "foo" (run-context:main-branch run-context))))
    (let ((run-context (make-instance 'test-run-context
                                      :main-branch "foo"
                                      :work-branch "bar")))
      (is (equal "foo" (run-context:main-branch run-context))))
    (let ((run-context (make-instance 'test-run-context
                                      :main-branch "foo"
                                      :work-branch "bar"
                                      :release-branch-regex "b.*")))
      (is-true (run-context:work-branch-is-release-branch-p run-context))
      (is (equal "foo" (run-context:main-branch run-context))))

    (let ((run-context (make-instance 'test-run-context
                                      :main-branch "foo"
                                      :work-branch "bar"
                                      :release-branch-regex "c.*")))
      (is-false (run-context:work-branch-is-release-branch-p run-context))      
      (is (equal "foo" (run-context:main-branch run-context))))))

(test work-branch-is-release-branch-p
  (let ((run-context (make-instance 'test-run-context
                                    :work-branch "foo"
                                    :release-branch-regex "b.*")))
    (is-false (work-branch-is-release-branch-p run-context)))
  (let ((run-context (make-instance 'test-run-context
                                    :work-branch "foo"
                                    :release-branch-regex "f.*")))
    (is-true (work-branch-is-release-branch-p run-context)))
  (let ((run-context (make-instance 'test-run-context
                                    :work-branch "foo"
                                    :release-branch-regex "")))
    (is-false (work-branch-is-release-branch-p run-context))))

(test work-branch-is-release-branch-p--matches-full-branch
  (let ((run-context (make-instance 'test-run-context
                                    :work-branch "foo"
                                    :release-branch-regex "o")))
    (is-false (work-branch-is-release-branch-p run-context))))

(test invalid-regex
  (let ((run-context (make-instance 'test-run-context
                                    :work-branch "foo"
                                    :release-branch-regex "foo(")))
    (signals-error-matching ()
       (work-branch-is-release-branch-p run-context)
       (error-with-string-matching (matches-regex "Could not parse regex")))))

(test regex-with-parenthesis
  "Keep this test in sync with the documentation for *release-branch-regex*, this is just
making sure that the doc is giving a good example."
  (let ((regex "(release|long-feature)/.*"))
    (let ((run-context (make-instance 'test-run-context
                                      :work-branch "release/2025-02"
                                      :release-branch-regex regex)))
      (is-true (work-branch-is-release-branch-p run-context)))
    (let ((run-context (make-instance 'test-run-context
                                      :work-branch "long-feature/big-thing"
                                      :release-branch-regex regex)))
      (is-true (work-branch-is-release-branch-p run-context)))
    (let ((run-context (make-instance 'test-run-context
                                      :work-branch "main"
                                      :release-branch-regex regex)))
      (is-false (work-branch-is-release-branch-p run-context)))))


(test simple-dto-conversion
  (let ((dto
          (run-context-to-dto
           (make-instance 'test-run-context
                          :work-branch "foo"
                          :env (make-env-reader)))))
    (is (typep dto 'run-context-dto))
    (is (equal "foo" (run-context:work-branch dto)))))

(test dto-survives-json-with-defaults
  (let* ((dto (make-instance 'run-context-dto
                             :repo-clean-p nil))
         (decoded (dto:decode-json (dto:encode-json dto) 'run-context-dto)))
    (is (eql nil (run-context:productionp decoded)))
    (is (eql nil (run-context:repo-clean-p decoded)))
    (is (eql nil (run-context:compare-threshold decoded)))
    (is (eql nil (run-context:pixel-tolerance decoded)))
    (is (eql nil (run-context:shard-spec decoded)))))

(test dto-survives-json-with-values
  (let* ((dto (make-instance 'run-context-dto
                             :productionp t
                             :repo-clean-p t
                             :compare-threshold 0.5
                             :pixel-tolerance 2
                             :phabricator-diff-id "123"
                             :shard-spec (parse-shard-spec "build-1:0:2")))
         (decoded (dto:decode-json (dto:encode-json dto) 'run-context-dto)))
    (is (eql t (run-context:productionp decoded)))
    (is (eql t (run-context:repo-clean-p decoded)))
    (is (= 0.5 (run-context:compare-threshold decoded)))
    (is (eql 2 (run-context:pixel-tolerance decoded)))
    (is (equal "123" (run-context:phabricator-diff-id decoded)))
    (let ((shard-spec (run-context:shard-spec decoded)))
      (is (equal "build-1" (dto:shard-spec-key shard-spec)))
      (is (eql 0 (dto:shard-spec-number shard-spec)))
      (is (eql 2 (dto:shard-spec-count shard-spec))))))

(test base-branch-is-read-from-the-env
  (with-fixture state ()
    (flet ((make (&rest args &key overrides &allow-other-keys)
             (apply #'make-instance 'my-run-context
                    :env (make-instance 'buildkite-env-reader
                                        :overrides overrides)
                    (alexandria:remove-from-plist args :overrides))))
      (is (equal "parent-pr"
                 (run-context:base-branch
                  (make :overrides `(("BUILDKITE_PULL_REQUEST_BASE_BRANCH" . "parent-pr"))))))
      ;; Buildkite sets this to an empty string when it's not a pull
      ;; request
      (is (eql nil
               (run-context:base-branch
                (make :overrides `(("BUILDKITE_PULL_REQUEST_BASE_BRANCH" . ""))))))
      (is (eql nil
               (run-context:base-branch
                (make :overrides nil))))
      (is (equal "explicit"
                 (run-context:base-branch
                  (make :base-branch "explicit"
                        :overrides `(("BUILDKITE_PULL_REQUEST_BASE_BRANCH" . "parent-pr")))))))))

(test base-branch-hash-is-read-from-the-env
  (with-fixture state ()
    (flet ((make (env)
             (make-instance 'my-run-context :env env)))
      (is (equal "74180a3cc6d1e623d2d9ea61c50e2c9c04533321"
                 (run-context:base-branch-hash
                  (make
                   (make-instance
                    'github-actions-env-reader
                    :overrides `(("GITHUB_EVENT_PATH"
                                  . ,(namestring
                                      (asdf:system-relative-pathname
                                       :screenshotbot.sdk
                                       "fixture/sample-github-pr-event.json")))))))))
      ;; CI providers that don't report it
      (is (eql nil
               (run-context:base-branch-hash
                (make (make-instance 'buildkite-env-reader
                                     :overrides nil)))))
      ;; A missing event file shouldn't fail the run
      (is (eql nil
               (handler-bind ((warning #'muffle-warning))
                 (run-context:base-branch-hash
                  (make
                   (make-instance
                    'github-actions-env-reader
                    :overrides `(("GITHUB_EVENT_PATH" . "/does/not/exist.json")))))))))))

(test merge-base-handles-subprocess-error
  (with-fixture state ()
    (let ((run-context (make-instance 'my-run-context
                                      :merge-base nil
                                      :main-branch-hash "abcd"
                                      :env (make-env-reader)))
          (repo (make-instance 'git:null-repo))
          (calledp nil))
      (answer (run-context:git-repo run-context)
        repo)
      (if-called 'git:merge-base
                 (lambda (git one two)
                   (setf calledp t)
                   (error 'uiop:subprocess-error)))
      (finishes
        (run-context:merge-base run-context))
      (is-true calledp))))

(test fix-commit-hash
  (with-fixture state ()
    (let ((run-context (make-instance 'my-run-context))
          (repo :fake-repo))
      (answer (run-context:git-repo run-context) repo)
      (is (equal nil (fix-commit-hash run-context "")))
      (is (equal "ce04ccee65b8af8ac13a07c21f22b887dedd88f9" (fix-commit-hash run-context "ce04ccee65b8af8ac13a07c21f22b887dedd88f9")))
      (if-called 'git:rev-parse-local
                 (lambda (repo commit)
                   (is (eql :fake-repo repo))
                   (is (equal "ce044" commit))
                   "ce04ccee65b8af8ac13a07c21f22b887dedd88f9"))
      (is (equal "ce04ccee65b8af8ac13a07c21f22b887dedd88f9"
                 (fix-commit-hash run-context "ce044"))))))

(test fix-commit-hash-actually-fixes-commit-hashes
  (with-fixture state ()
    (test-git:with-git-repo (repo)
      (test-git:make-commit repo "foo")
      (let ((run-context (make-instance 'my-run-context)))
        (answer (run-context:git-repo run-context) repo)
        ;; a commit of length 40 doesn't change at all
        (let ((head (git:rev-parse-local repo "HEAD")))
          (assert-that head (has-length 40))
          (assert-that
           (fix-commit-hash run-context (str:substring 0 10 head))
           (is-equal-to head)))))))

(test pixel-tolerance-flag-propagated-to-flags-run-context
  "Test that the --pixel-tolerance flag is properly accessible in flags-run-context"
  (with-fixture state ()
    (let ((flags:*pixel-tolerance* 3))
      (let ((run-context (make-instance 'flags-run-context)))
        (assert-that (run-context:pixel-tolerance run-context)
                     (is-equal-to 3))))))

(defclass run-context-with-fixed-git-repo (env-reader-run-context
                                           run-context)
  ((git-repo :initarg :git-repo
             :reader git-repo)
   (build-url :initarg :build-url
              :initform ""
              :reader run-context:build-url)))

(test cleanp-doesnt-calls-git-status-when-build-url-is-not-present
  (cl-mock:with-mocks ()
    (with-fixture state ()
      (test-git:with-git-repo (repo)
        (test-git:make-commit repo "foo")

        (is-true (git:cleanp repo))       
        (let ((run-context (make-instance 'run-context-with-fixed-git-repo
                                          :git-repo repo)))
          (is-true (run-context:repo-clean-p run-context)))))))

(defun dirty-the-repo (repo)
  (with-open-file (stream (path:catfile (git:repo-dir repo) "file.txt") :direction :output
                                                                        :if-exists :supersede)
    (format stream "dsfsdfdsfdsfdf")))

(test cleanp-doesnt-call-git-status-if-not-needed
  (cl-mock:with-mocks ()
    (with-fixture state ()
      (test-git:with-git-repo (repo)
        (test-git:make-commit repo "foo")

        (dirty-the-repo repo)
        (is-false (git:cleanp repo))

        (let ((run-context (make-instance 'run-context-with-fixed-git-repo
                                          :build-url "https://example.com"
                                          :git-repo repo)))
          (is-true (run-context:repo-clean-p run-context)))))))

(test cleanp-is-called-if-its-a-blank-string-too
  (cl-mock:with-mocks ()
    (with-fixture state ()
      (test-git:with-git-repo (repo)
        (test-git:make-commit repo "foo")

        (dirty-the-repo repo)
        (is-false (git:cleanp repo))

        (let ((run-context (make-instance 'run-context-with-fixed-git-repo
                                          :build-url ""
                                          :git-repo repo)))
          (is-false (run-context:repo-clean-p run-context)))))))

(test try-make-relative-to-git-root
  (with-fixture state ()
    (is
     (equal
      #P"foo/__Snapshots__/"
      (try-make-relative-to-git-root #P"foo/__Snapshots__/")))
    (test-git:with-git-repo (repo)
      (is
       (equal
        #P"foo/__Snapshots__/"
        (try-make-relative-to-git-root
         (path:catdir (git:repo-dir repo) #P"foo/__Snapshots__/"))))
      (is
       (equal
        #P"__Snapshots__/"
        (try-make-relative-to-git-root
         (path:catdir (git:repo-dir repo) #P"__Snapshots__/")))))))

(defun check-absolute! (pathname)
  (assert (pathname-absolute-p pathname))
  pathname)

(test try-make-relative-to-git-root--works-for-files-even-though-we-dont-need-it
  "Just to make the code a bit robust against bugs, and missing trailing slashes"
  (with-fixture state ()
    (test-git:with-git-repo (repo)
      (is
       (equal
        #P"foo/__Snapshots__"
        (try-make-relative-to-git-root
         (check-absolute!
          (path:catfile (git:repo-dir repo) #P"foo/__Snapshots__")))))
      (is
       (equal
        #P"a/b/c/d/__Snapshots__"
        (try-make-relative-to-git-root
         (check-absolute!
          (path:catfile (git:repo-dir repo) #P"a/b/c/d/__Snapshots__"))))))))

(test try-make-relative-to-git-root--but-no-git-root
  "Just to make the code a bit robust against bugs, and missing trailing slashes"
  (with-fixture state ()
    (is
     (equal
      nil
      (try-make-relative-to-git-root
       #P"/tmp/foo/__Snapshots__/")))))

(test try-make-relative-to-git-root--edge-cases
  (with-fixture state ()
    (is (equal nil (try-make-relative-to-git-root #P"/")))
    (test-git:with-git-repo (repo)
      (is
       (equal ""
              (namestring
               (try-make-relative-to-git-root
                (check-absolute! (path:catdir (git:repo-dir repo) "./")))))))))

(test run-directory-happy-path
  (with-fixture state ()
    (test-git:with-git-repo (repo)
      (let ((run-context (make-instance
                          'run-context
                          :directory
                          (check-absolute!
                           (path:catdir (git:repo-dir repo) "foo/bar/__Snapshots__/")))))
        (is (equal "foo/bar/__Snapshots__/"
                   (run-directory run-context))))
      (let ((run-context (make-instance
                          'run-context
                          :directory
                          (check-absolute!
                           (path:catfile (git:repo-dir repo) "foo/bar/__Snapshots__")))))
        (is (equal "foo/bar/__Snapshots__"
                   (run-directory run-context)))))))

(test run-directory-when-no-relative-path
  (with-fixture state ()
    (with-tmpdir (dir)
     (let ((run-context (make-instance
                         'run-context
                         :directory
                         (check-absolute!
                          (ensure-directories-exist
                           (path:catdir dir "foo/bar/__Snapshots__/"))))))
       (is (equal nil
                  (run-directory run-context)))))))
