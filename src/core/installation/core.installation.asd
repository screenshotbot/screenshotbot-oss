;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defsystem #:core.installation
  :serial t
  :depends-on (#:util/html2text
               #:lparallel
               #:util.threading
               #:auto-restart
               #:core.config/api
               #:quri
               #:easy-macros
               #:cl-smtp)
  :components ((:file "installation")
               (:file "request")
               (:file "auth-provider")
               (:file "mailer")
               (:file "auth")))

(defsystem #:core.installation/tests
  :serial t
  :depends-on (#:core.installation
               #:core.config
               #:fiveam-matchers
               #:usocket
               #:bordeaux-threads
               #:str
               #:util/fiveam)
  :components ((:file "test-mailer")
               (:file "test-smtp-connection")
               (:file "test-installation")
               (:file "test-request")))
