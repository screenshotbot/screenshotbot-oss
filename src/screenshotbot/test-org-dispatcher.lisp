;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/test-org-dispatcher
  (:use #:cl
        #:fiveam)
  (:import-from #:screenshotbot/org-dispatcher
                #:%split-script-name))
(in-package :screenshotbot/test-org-dispatcher)


(util/fiveam:def-suite)

(test split-script-name
  (is (equal "/foo/bar"
             (%split-script-name "/foo/bar")))
  (is (equal "/foo/bar"
             (%split-script-name "/org/123/foo/bar")))
  (is (equal "123"
             (nth-value 1 (%split-script-name "/org/123/foo/bar")))))

