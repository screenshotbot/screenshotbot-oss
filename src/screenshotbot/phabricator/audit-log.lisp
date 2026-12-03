;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/phabricator/audit-log
  (:use #:cl)
  (:import-from #:screenshotbot/audit-log
                #:with-audit-log
                #:base-audit-log)
  (:import-from #:bknr.datastore
                #:persistent-class)
  (:import-from #:util/store/store
                #:with-class-validation)
  (:import-from #:util/phabricator/conduit
                #:call-conduit
                #:phab-instance)
  (:export
   #:audit-log
   #:conduit-call-audit-log
   #:conduit-method
   #:company-phab-instance))
(in-package :screenshotbot/phabricator/audit-log)

(with-class-validation ()
  (defclass audit-log (base-audit-log)
    ()
    (:metaclass persistent-class)
    (:documentation "Base class for all Phabricator audit logs")))

(with-class-validation ()
  (defclass conduit-call-audit-log (audit-log)
    ((conduit-method :initarg :conduit-method
                     :reader conduit-method
                     :documentation "The Conduit method that was called, e.g. differential.createcomment"))
    (:metaclass persistent-class)
    (:documentation "Logs a Conduit API call made on behalf of a company")))

(defclass company-phab-instance (phab-instance)
  ((company :initarg :company
            :reader phab-instance-company))
  (:documentation "A phab-instance configured by a company. Every Conduit call
made through it is recorded in the company's audit log."))

(defmethod call-conduit :around ((phab company-phab-instance) name params)
  (declare (ignore params))
  (with-audit-log (audit-log (make-instance 'conduit-call-audit-log
                                            :company (phab-instance-company phab)
                                            :conduit-method name))
    (declare (ignore audit-log))
    (call-next-method)))
