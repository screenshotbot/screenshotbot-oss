;;;; -*- coding: utf-8 -*-
;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/replay/test-core
  (:use #:cl
        #:fiveam)
  (:import-from #:util/request
                #:make-response)
  (:import-from #:screenshotbot/replay/core
                #:validate-url
                #:*fetch-sleep-time*
                #:replay-external-request-engine
                #:blacklisted-ip
                #:blacklisted-domain
                #:blacklisted-domain-p
                #:snapshot-request
                #:snapshot-request-run-context
                #:work-branch
                #:http-header-value
                #:http-header-name
                #:asset-response-headers
                #:request-counter
                #:root-urls
                #:root-assets
                #:remove-unwanted-headers
                #:%lru-cache
                #:*cache*
                #:fix-malformed-url
                #:process-node
                #:http-cache-dir
                #:context
                #:remote-response
                #:guess-external-format
                #:load-url-into
                #:url
                #:assets
                #:snapshot
                #:should-rewrite-url-p
                #:read-srcset
                #:push-asset
                #:rewrite-css-urls
                #:http-get)
  (:import-from #:util/lru-cache
                #:lru-cache)
  (:import-from #:fiveam-matchers/strings
                #:matches-regex)
  (:import-from #:fiveam-matchers/core
                #:does-not
                #:is-equal-to
                #:assert-that)
  (:import-from #:fiveam-matchers/lists
                #:has-item
                #:contains)
  (:import-from #:fiveam-matchers/has-length
                #:has-length)
  (:import-from #:screenshotbot/api/model
                #:decode-json
                #:encode-json)
  (:import-from #:screenshotbot/replay/browser-config
                #:dimensions
                #:browser-config)
  (:import-from #:screenshotbot/testing
                #:with-installation)
  (:local-nicknames (#:a #:alexandria)
                    (#:dns-client #:org.shirakumo.dns-client)))
(in-package :screenshotbot/replay/test-core)

(util/fiveam:def-suite)

(def-fixture state (&key (setup-installation-p t))
  (let ((*fetch-sleep-time* 0))
   (flet ((body ()
            (tmpdir:with-tmpdir (tmpdir)
              (let ((*cache* (make-instance 'lru-cache
                                            :dir tmpdir))
                    (context (make-instance 'context)))
                (cl-mock:with-mocks ()
                  (&body))))))
     (cond
       (setup-installation-p
        (with-installation ()
          (body)))
       (t
        (body))))))


(test url-rewriting
  (let ((css "foo {
background: url(https://google.com)
}"))
    (is
     (equal
      "foo {
background: url(shttps://google.com?f=1)
}"
      (rewrite-css-urls css (lambda (url)
                              (format nil "s~a?f=1" url)))))))

(test url-rewriting-with-space
  (let ((css "foo {
background: url(   https://google.com   ),
bar: car
}"))
    (is
     (equal
      "foo {
background: url(shttps://google.com?f=1),
bar: car
}"
      (rewrite-css-urls css (lambda (url)
                              (format nil "s~a?f=1" url)))))))

(test url-rewriting-with-quotes
  (let ((css "foo {
background: url('https://google.com')
}"))
    (is
     (equal
      "foo {
background: url(shttps://google.com?f=1)
}"
      (rewrite-css-urls css (lambda (url)
                              (format nil "s~a?f=1" url)))))))

(test parenthesis-in-url-t2196
  (let ((css "foo {
background-image: url(\"https://cdn.prod.website-files.com/640f69143ec11b21d42015c6/670fe1025fa272f3cda39a34_Trial%20CTA%20Footer_noise%20(1).png\");
}"))
    (is
     (equal
      "foo {
background-image: url(https://example.com);
}"
      (rewrite-css-urls css (lambda (url)
                              (format nil "https://example.com" url)))))))

(test url-rewriting-with-quotes-and-whitespace
  (let ((css "foo {
background: url(   'https://google.com'   )
}"))
    (is
     (equal
      "foo {
background: url(   shttps://google.com?f=1   )
}"
      (rewrite-css-urls css (lambda (url)
                              (format nil "s~a?f=1" url)))))))

(test read-srcset
  (is (eql nil (read-srcset " ")))
  (is (equal `(("foo" . "20w"))
             (read-srcset "foo 20w")))
  (is (equal `(("foo" . "20w"))
             (read-srcset "  foo    20w   ")))
  (is (equal `(("foo" . "20w")
               ("bar" . "30w"))
             (read-srcset "  foo    20w  ,bar 30w ")))
  (is (equal `(("foo" . "20w")
               ("bar,0" . "30w"))
             (read-srcset "  foo    20w  ,bar,0 30w "))))

(test should-rewrite-url-p
  (is-true (should-rewrite-url-p "https://foobar.com/foo"))
  (is-false (should-rewrite-url-p "moz-extension://foobar.com/foo")))


(test push-asset-is-correctly-cached
  (with-fixture state ()
   (tmpdir:with-tmpdir (tmpdir)
     (cl-mock:if-called 'util/request:http-request
                        (lambda (url &rest args)
                          (values
                           (flexi-streams:make-in-memory-input-stream
                            #())
                           200
                           (make-response))))

     (let* ((snapshot (make-instance 'snapshot :tmpdir tmpdir))
            (rand (random 10000000000))
            (font (format nil "https://screenshotbot.io/assets/fonts/metropolis/Metropolis-Bold-arnold.otf?id=~a" rand))
            (html (format nil "https://screenshotbot.io/?id=~a" rand)))

       (push-asset context snapshot (quri:uri html) nil)
       (is (equal 1 (length (assets snapshot))))
       (push-asset context snapshot (quri:uri font)  t)
       (is (equal 2 (length (assets snapshot))))
       (is (equal font
                  (url (car (Assets snapshot)))))
       (push-asset context snapshot (quri:uri font)  t)

       (is (equal 2 (length (assets snapshot))))
       (push-asset context snapshot (quri:uri html) nil)
       (is (equal 2 (length (assets snapshot))))
       (push-asset context snapshot (quri:uri font)  t)
       (is (equal 2 (length (assets snapshot))))))))

(test happy-path-fetch-toplevel-only-once
  (with-fixture state ()
   (tmpdir:with-tmpdir (tmpdir)
     (cl-mock:if-called 'util/request:http-request
                        (lambda (url &rest args)
                          (values
                           (flexi-streams:make-in-memory-input-stream
                            (flexi-streams:string-to-octets
                             "<html><body></body></html>"))
                           200
                           (make-response))))

     (let ((snapshot (make-instance 'snapshot :tmpdir tmpdir)))
       ;; Just verifying that on Windows, we don't keep any stale file descriptors around
       (finishes (load-url-into context snapshot (quri:uri "https://screenshotbot.io/") tmpdir))
       (is (eql 1 (length (root-urls snapshot))))
       (assert-that (car (root-urls snapshot))
                    (is-equal-to
                     "https://screenshotbot.io/"))
       (assert-that (root-assets snapshot)
                    (has-length 1))))))

(test can-encode-snapshot
  (with-fixture state ()
   (tmpdir:with-tmpdir (tmpdir)
     (cl-mock:if-called 'util/request:http-request
                        (lambda (url &rest args)
                          (values
                           (flexi-streams:make-in-memory-input-stream
                            (flexi-streams:string-to-octets
                             "<html><body></body></html>"))
                           200
                           (make-response))))
     (let ((snapshot (make-instance 'snapshot :tmpdir tmpdir)))
       (load-url-into context snapshot (quri:uri "https://screenshotbot.io/") tmpdir)
       (assert-that (assets snapshot)
                    (has-length 1))
       (flet ((check-snapshot (snapshot)
                (is (eql 0 (request-counter snapshot)))
                (let* ((asset (car (assets snapshot)))
                       (header (find
                                "content-type"
                                (asset-response-headers asset)
                                :key #'http-header-name
                                :test #'string-equal)))
                  (assert-that (mapcar #'http-header-name
                                       (asset-response-headers asset))
                               (has-item "content-type"))
                  (is-true header)
                  (is (equal "text/html; charset=UTF-8" (http-header-value header))))))
         (check-snapshot snapshot)
         (let* ((encoded
                  (encode-json snapshot))
                (snapshot (decode-json encoded 'snapshot)))
           #+nil
           (check-snapshot snapshot)))))))

(test two-urls-with-same-content
  (with-fixture state ()
   (tmpdir:with-tmpdir (tmpdir)
     (cl-mock:if-called 'util/request:http-request
                        (lambda (url &rest args)
                          (values
                           (flexi-streams:make-in-memory-input-stream
                            (flexi-streams:string-to-octets
                             "<html><body></body></html>"))
                           200
                           (make-response :headers `(("x-foobar" . 1))))))

     (let ((snapshot (make-instance 'snapshot :tmpdir tmpdir)))
       ;; Just verifying that on Windows, we don't keep any stale file descriptors around
       (load-url-into context snapshot (quri:uri "https://screenshotbot.io/one") tmpdir)
       (load-url-into context snapshot (quri:uri "https://screenshotbot.io/two") tmpdir)

       (assert-that (root-assets snapshot)
                    (has-length 2))
       (assert-that (root-urls snapshot)
                    (has-length 2))
       (assert-that (sort (mapcar #'url (root-assets snapshot)) #'string<)
                    (contains
                     "https://screenshotbot.io/one"
                     "https://screenshotbot.io/two"))))))

(test identical-content-on-two-pages
  (with-fixture state ()
   (tmpdir:with-tmpdir (tmpdir)
     (cl-mock:if-called 'util/request:http-request
                        (lambda (url &rest args)
                          (values
                           (flexi-streams:make-in-memory-input-stream
                            (flexi-streams:string-to-octets
                             "<html><body></body></html>"))
                           200
                           (make-response))))

     (let ((snapshot (make-instance 'snapshot :tmpdir tmpdir)))
       (finishes (load-url-into context snapshot (quri:uri "https://screenshotbot.io/") tmpdir))
       (finishes (load-url-into context snapshot (quri:uri "https://screenshotbot.io/foobar") tmpdir))
       (is (eql 2 (length (root-urls snapshot))))))))

(test identical-content-on-two-pages-with-different-actual-url
  (with-fixture state ()
   (tmpdir:with-tmpdir (tmpdir)
     (cl-mock:if-called 'util/request:http-request
                        (lambda (url &rest args)
                          (values
                           (flexi-streams:make-in-memory-input-stream
                            (flexi-streams:string-to-octets
                             "<html><body></body></html>"))
                           200
                           (make-response))))

     (let ((snapshot (make-instance 'snapshot :tmpdir tmpdir)))
       (finishes (load-url-into context snapshot (quri:uri "https://screenshotbot.io/deadbeaf/") tmpdir :actual-url "foobar-1"))
       (finishes (load-url-into context snapshot (quri:uri "https://screenshotbot.io/deadbeef/") tmpdir
                                :actual-url "foobar-2"))
       (is (eql 2 (length (root-urls snapshot))))))))

(test happy-path-fetch-toplevel
  (with-fixture state ()
   (tmpdir:with-tmpdir (tmpdir)
     (cl-mock:if-called 'util/request:http-request
                        (lambda (url &rest args)
                          (values
                           (flexi-streams:make-in-memory-input-stream
                            (flexi-streams:string-to-octets
                             "<html><body></body></html>"))
                           200
                           (make-response))))

     (let ((snapshot (make-instance 'snapshot :tmpdir tmpdir)))
       (load-url-into context snapshot (quri:uri "https://screenshotbot.io/") tmpdir))
          (let ((snapshot (make-instance 'snapshot :tmpdir tmpdir)))
            (load-url-into context snapshot "https://screenshotbot.io/" tmpdir)
            (pass)))))

(test adds-screenshotbot-css
  (with-fixture state ()
    (let ((html (plump:parse "<html><body>hello</body></html>")))
      (process-node (make-instance 'context)
                    html
                    (make-instance 'snapshot)
                    "https://www.google.com")
      (is (equal "<html><body class=\" screenshotbot\">hello</body></html>"
                 (with-output-to-string (s)
                  (plump:serialize html s))))
      (pass))))


(test utf-8
  (with-fixture state ()
   (tmpdir:with-tmpdir (tmpdir)
     (cl-mock:if-called 'util/request:http-request
                        (lambda (url &rest args)
                          (values
                           (flexi-streams:make-in-memory-input-stream
                            (flexi-streams:string-to-octets
                             "<html><body>©</body></html>"
                             :external-format :utf-8))
                           200
                           (make-response :headers `((:content-type . "text/html; charset=utf-8"))))))

     (with-open-stream (content (http-get "https://example.com" :force-string t
                                                                :force-binary nil))
       (is (equal "<html><body>©</body></html>" (uiop:slurp-input-stream :string content))))
     (with-open-stream (content (http-get "https://example.com" :force-string t
                                                                :force-binary nil))
       (is (equal "<html><body>©</body></html>" (uiop:slurp-input-stream :string content)))))))

(test http-get-works-without-installation
  "In particular, the SDK will call this without an installation."
  (with-fixture state (:setup-installation-p nil)
   (tmpdir:with-tmpdir (tmpdir)
     (cl-mock:if-called 'util/request:http-request
                        (lambda (url &rest args)
                          (values
                           (flexi-streams:make-in-memory-input-stream
                            (flexi-streams:string-to-octets
                             "<html><body>foo</body></html>"
                             :external-format :utf-8))
                           200
                           (make-response :headers `((:content-type . "text/html; charset=utf-8"))))))

     (with-open-stream (content (http-get "https://example.com" :force-string t
                                                                :force-binary nil))
       (is (equal "<html><body>foo</body></html>" (uiop:slurp-input-stream :string content)))))))

(test guess-external-format
  (uiop:with-temporary-file (:pathname p)
   (flet ((make-info (content-type)
            (let ((map `((:content-type . ,content-type))))
              (make-instance 'remote-response
                             :headers map))))
     (is (equal :utf-8
                (guess-external-format (make-info "text/html; charset=utf-8") p)))
     (is (equal :utf-8
                (guess-external-format (make-info "text/html; charset=UTF-8") p)))
     (is (equal :utf-8
                (guess-external-format (make-info "text/html; charset='utf-8' ") p))))))

(test guess-external-format-from-content-utf-8
  (uiop:with-temporary-file (:pathname p :stream s)
   (flet ((make-info (content-type)
            (let ((map `((:content-type . ,content-type))))
              (make-instance 'remote-response
                             :headers map))))
     (write-string "<html><head><meta charset='utf-8'></head></html>"
                   s)
     (finish-output s)
     (is (equal :utf-8
                (guess-external-format (make-info "text/html") p))))))

(test guess-external-format-from-content-latin-1
  (uiop:with-temporary-file (:pathname p :stream s)
   (flet ((make-info (content-type)
            (let ((map `((:content-type . ,content-type))))
              (make-instance 'remote-response
                             :headers map))))
     (write-string "<html><head></head></html>"
                   s)
     (finish-output s)
     (is (equal :latin-1
                (guess-external-format (make-info "text/html") p))))))

(test http-cache-dir
  (with-fixture state ()
    (tmpdir:with-tmpdir (util:*object-store*)
      (let ((*cache* nil))
        (is (path:-d (path:catdir (util/lru-cache::dir (%lru-cache)))))))))

(test fix-malformed-url
  (is (equal
       "https://www.rollins.edu/academic-advising/images/Tres%20Loch.jpg"
       (fix-malformed-url
        "https://www.rollins.edu/academic-advising/images/Tres Loch.jpg"))))

(test http-get-ignores-invalid-url
  (with-fixture state ()
    (multiple-value-bind (stream ret) (http-get "http://example.com/????invalid")
      (close stream)
      (is (equal
           500
           ret)))))

(test remove-unwanted-headers
  (is (equal
       `((:foo . "bar"))
       (remove-unwanted-headers
        `((:x-foo-bar . "bleh")
          (:foo . "bar")))))
  (is (equal
       `((:foo . "bar"))
       (remove-unwanted-headers
        `((:alt-svc . "bleh")
          (:foo . "bar")))))
    (is (equal
       `((:foo . "bar"))
       (remove-unwanted-headers
        `((:content-security-policy . "bleh")
          (:foo . "bar"))))))

(test encode-decode-snapshot-request
  (let ((snapshot-request (make-instance 'snapshot-request
                                         :browser-configs
                                         (list
                                          (make-instance 'browser-config
                                                         :name "foobar"
                                                         :type "chrome"
                                                         :dimensions (make-instance 'dimensions
                                                                                    :width 1024
                                                                                    :height 800)))
                                         :channel-name "bleh")))
    (finishes (encode-json snapshot-request)))
  (let ((snapshot-request (make-instance 'snapshot-request
                                         :browser-configs
                                         (list
                                          (make-instance 'browser-config
                                                         :name "foobar"
                                                         :type "chrome"
                                                         :mobile-emulation "foobar"))
                                         :channel-name "bleh")))
    (finishes (encode-json snapshot-request))))


;; Older SDKs don't send a work branch. Their cl-store'd requests are
;; restored without running initforms, leaving the slot unbound.
(test work-branch-of-request-from-older-sdk
  (let ((request (make-instance 'snapshot-request
                                :work-branch "main")))
    (is (equal "main" (work-branch request)))
    (slot-makunbound request 'screenshotbot/replay/core::work-branch)
    (is (eql nil (work-branch request)))))

(test work-branch-survives-cl-store
  (uiop:with-temporary-file (:pathname p)
    (cl-store:store (make-instance 'snapshot-request
                                   :work-branch "main")
                    p)
    (is (equal "main" (work-branch (cl-store:restore p))))))

(test run-context-of-request-from-older-sdk
  (let ((request (make-instance 'snapshot-request)))
    (is (eql nil (snapshot-request-run-context request)))
    (slot-makunbound request 'screenshotbot/replay/core::run-context)
    (is (eql nil (snapshot-request-run-context request)))))

(test run-context-survives-json
  (let* ((request (make-instance
                   'snapshot-request
                   :channel-name "bleh"
                   :browser-configs nil
                   :run-context (make-instance
                                 'screenshotbot/sdk/run-context:run-context-dto
                                 :channel "bleh"
                                 :phabricator-diff-id "123"
                                 :commit-hash "abcd"
                                 :repo-clean-p t
                                 :pixel-tolerance 2
                                 :shard-spec (make-instance 'screenshotbot/api/model:shard-spec
                                                            :key "build-1"
                                                            :number 0
                                                            :count 2))))
         (decoded (decode-json (encode-json request) 'snapshot-request))
         (run-context (snapshot-request-run-context decoded)))
    (is (typep run-context 'screenshotbot/sdk/run-context:run-context))
    (is (equal "123" (screenshotbot/sdk/run-context:phabricator-diff-id run-context)))
    (is (equal "abcd" (screenshotbot/sdk/run-context:commit-hash run-context)))
    (is (eql 2 (screenshotbot/sdk/run-context:pixel-tolerance run-context)))
    (is (eql nil (screenshotbot/sdk/run-context:compare-threshold run-context)))
    (is (equal "build-1" (screenshotbot/api/model:shard-spec-key
                          (screenshotbot/sdk/run-context:shard-spec run-context))))))

(test no-run-context-in-json
  (let ((request (make-instance 'snapshot-request
                                :channel-name "bleh"
                                :browser-configs nil)))
    (is (eql nil (snapshot-request-run-context
                  (decode-json (encode-json request) 'snapshot-request))))))

;; TODO: these tests all hit the network!

(test blacklisted-domain-p
  (is-false (blacklisted-domain-p "example.com"))
  (is-true (blacklisted-domain-p "169.254.169.254"))
  (is-true (blacklisted-domain-p "foo1.screenshotbot.io"))
  ;; To maintain current behavior, since we use this logic to test
  ;; Screenshotbot itself.
  (is-false (blacklisted-domain-p "screenshotbot.io")))

(def-fixture blacklisting ()
  (with-installation ()
    (&body)))

(test domain-is-actually-blacklisted
  (with-fixture blacklisting ()
    (signals blacklisted-domain
      (util/request:http-request "http://foo1.screenshotbot.io"
                                 :engine (replay-external-request-engine :installation)))))

(test ports-are-blacklisted
  (with-fixture blacklisting ()
    (signals blacklisted-domain
      (util/request:http-request "http://example.com:34"
                                :engine (replay-external-request-engine :installation)))))

(test bad-redirects
  (with-fixture blacklisting ()
    (signals blacklisted-domain
      (util/request:http-request "http://localhost"
                                 :engine (replay-external-request-engine :installation)))))

#+nil
(test bad-ip
  (signals blacklisted-ip
    (util/request:http-request "http://lcl.tdrhq.com"
                               :engine *request-engine*)))

(test validate-url-happy-path
  (validate-url (quri:uri "https://example.com"))
  (validate-url (puri:uri "https://example.com")))

(test url-unescaped
  (let ((found nil))
    (is
     (equal
      "background-image:url('foobar');"
      (rewrite-css-urls "background-image:url(/assets/img/img_ynab_most_important_money_video.a35777e6.png);"
                        (lambda (url)
                          (setf found url)
                          "'foobar'"))))
    (is
     (equal "/assets/img/img_ynab_most_important_money_video.a35777e6.png"
            found))))

(test style-attributes-are-getting-parsed
  (with-fixture state ()
    (cl-mock:if-called 'util/request:http-request
                       (lambda (url &rest args)
                         (values
                          (flexi-streams:make-in-memory-input-stream
                           (flexi-streams:string-to-octets
                            "fake-image"
                            :external-format :utf-8))
                          200
                          (make-response :headers `((:content-type . "image/png"))))))
    (let ((html (plump:parse "<html><body><div style=\"background-image:url(/assets/img/img_ynab_most_important_money_video.a35777e6.png);\" >hello</div></body></html>")))
      (process-node (make-instance 'context)
                    html
                    (make-instance 'snapshot :tmpdir tmpdir)
                    "https://www.google.com")
      (assert-that
       (with-output-to-string (s)
         (plump:serialize html s))
       (does-not
        (matches-regex
         "<html><body class=\" screenshotbot\"><div style=\"background-image:url(.*ynab.*)\">hello</div></body></html>"))))))

(test bad-url-token
  (with-fixture state ()
    (cl-mock:if-called 'util/request:http-request
                       (lambda (url &rest args)
                         (values
                          (flexi-streams:make-in-memory-input-stream
                           (flexi-streams:string-to-octets
                            "fake-image"
                            :external-format :utf-8))
                          200
                          (make-response :headers `((:content-type . "image/png"))))))
    (let ((html (plump:parse "<html><body><div style=\"background-image:url(/assets/img/img_ynab_most_important_money_video.a35777e6.png);\" >hello</div></body></html>")))
      (process-node (make-instance 'context)
                    html
                    (make-instance 'snapshot :tmpdir tmpdir)
                    "https://www.google.com")
      (assert-that
       (with-output-to-string (s)
         (plump:serialize html s))
       (does-not
        (matches-regex
         "<html><body class=\" screenshotbot\"><div style=\"background-image:url(.*ynab.*)\">hello</div></body></html>"))))))

(test style-attributes-are-unchanged-in-the-good-case
  (with-fixture state ()
    (let ((html (plump:parse "<html><body><div style=\"background-image:none;\" >hello</div></body></html>")))
      (process-node (make-instance 'context)
                    html
                    (make-instance 'snapshot :tmpdir tmpdir)
                    "https://www.google.com")
      (assert-that
       (with-output-to-string (s)
         (plump:serialize html s))
       (matches-regex
        "<html><body class=\" screenshotbot\"><div style=\"background-image:none;\">hello</div></body></html>")))))

(test link-integrity-tags-are-removed
  (with-fixture state ()
    (let ((html (plump:parse "<html><head><link rel=\"stylesheet\" href=\"https://example.com/style.css\" integrity=\"sha384-fake-hash-value\"></head><body>hello</body></html>")))
      (cl-mock:if-called 'drakma:http-request
                         (lambda (&rest args)
                           (values (make-string-input-stream "") 200 nil)))
      (process-node (make-instance 'context)
                    html
                    (make-instance 'snapshot :tmpdir tmpdir)
                    "https://www.google.com")
      (assert-that
       (with-output-to-string (s)
         (plump:serialize html s))
       (matches-regex "link ")
       (does-not
        (matches-regex "integrity="))))))


