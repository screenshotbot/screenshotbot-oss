;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/org-dispatcher
  (:use #:cl)
  (:import-from #:screenshotbot/server
                #:request
                #:org-dispatcher))
(in-package :screenshotbot/org-dispatcher)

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

(defmethod hunchentoot:acceptor-dispatch-request :around ((self org-dispatcher)
                                                          request)
  (call-next-method))

