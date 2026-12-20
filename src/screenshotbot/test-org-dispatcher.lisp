;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/test-org-dispatcher
  (:use #:cl
        #:fiveam)
  (:import-from #:screenshotbot/org-dispatcher
                #:get-company-from-name
                #:%split-script-name)
  (:import-from #:util/store/store
                #:with-test-store)
  (:import-from #:screenshotbot/model/company
                #:company)
  (:import-from #:bknr.datastore
                #:store-object
                #:persistent-class)
  (:import-from #:util/store/object-id
                #:fast-oid-str
                #:make-oid
                #:object-with-oid
                #:oid))
(in-package :screenshotbot/test-org-dispatcher)


(util/fiveam:def-suite)

(defclass other-object (object-with-oid)
  ()
  (:metaclass persistent-class))

(def-fixture state ()
  (with-test-store ()
    (let ((company (make-instance 'company
                                  :name "FooBar Inc."
                                  :company-slug "foobar"))
          (other-object (make-instance 'other-object)))
      (&body))))

(test split-script-name
  (is (equal "/foo/bar"
             (%split-script-name "/foo/bar")))
  (is (equal "/foo/bar"
             (%split-script-name "/org/123/foo/bar")))
  (is (equal "123"
             (nth-value 1 (%split-script-name "/org/123/foo/bar")))))

(test get-company-name-via-slug
  (with-fixture state ()
    (is (eql company
             (get-company-from-name "foobar")))
    (is (eql nil
             (get-company-from-name "carbar")))
    (is (eql company
             (get-company-from-name
              (oid company))))
    (is (eql nil
             (get-company-from-name
              (oid other-object))))))

(test company-name-that-looks-like-an-oid
  (with-fixture state ()
    (let ((new-company (make-instance 'company
                                      :name "other company"
                                      :company-slug (oid other-object))))
      (is (eql new-company
               (get-company-from-name
                (oid other-object)))))))

(test non-existing-oid
  (with-fixture state ()
    (is (eql nil
             (get-company-from-name
              (fast-oid-str (mongoid:oid)))))))

