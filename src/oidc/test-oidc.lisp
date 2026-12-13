;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :oidc/test-oidc
  (:use #:cl
        #:fiveam)
  (:import-from #:oidc/oidc
                #:verify-nonce
                #:after-authentication
                #:user-info
                #:oauth-access-token
                #:userinfo-endpoint
                #:oauth-get-access-token
                #:token-endpoint
                #:oidc-callback
                #:oidc)
  (:import-from #:util/testing
                #:with-fake-request)
  (:import-from #:cl-mock
                #:if-called
                #:answer)
  (:import-from #:fiveam-matchers/errors
                #:signals-error-matching))
(in-package :oidc/test-oidc)

(util/fiveam:def-suite)

(def-fixture state ()
  (cl-mock:with-mocks ()
    (with-fake-request ()
     (auth:with-sessions ()
       (let ((auth (make-instance 'oidc
                                  :client-id "meh-client-id"
                                  :client-secret "meh-client-secret"
                                  :issuer "https://example.com")))
         (&body))))))

(test simple-oidc-callback
  (let ((token (make-instance 'oauth-access-token
                              :access-token "my-token")))
   (with-fixture state ()
     (answer (token-endpoint auth) "https://example.com/token")
     (answer (userinfo-endpoint auth) "https://example.com/userinfo")
     (answer (oauth-get-access-token
              "https://example.com/token"
              :CLIENT_ID "meh-client-id"
              :CLIENT_SECRET "meh-client-secret"
              :CODE "code"
              :REDIRECT_URI "http://localhost/account/oauth-callback")
       token)
     (answer (user-info auth token)
       (json:decode-json-from-string "{\"sub\":2,\"email\":\"arnold@tdrhq.com\",\"fullName\":\"Arnold Noronha\",\"avatar\":\"https://imgur.com/foo.png\"}"))
     (answer (after-authentication
              auth
              :user-id 2
              :email "arnold@tdrhq.com"
              :full-name "Arnold Noronha"
              :avatar "https://imgur.com/foo.png")
       nil)
     (catch 'hunchentoot::handler-done
       (oidc-callback
        auth
        "code" "/"
        :original-redirect-uri "http://localhost/account/oauth-callback"))
     (pass))))

(test verify-nonce
  (let ((id-token "eyJraWQiOiIwRE0zc2VKOWV6cVloblBBYjJ0Q1lVcFA3am5HbktXd0htQi1mYXpURktRIiwiYWxnIjoiUlMyNTYifQ.eyJzdWIiOiIwMHUxMXV2ZmFpZ2pXcUxlUDY5OCIsIm5hbWUiOiJBcm5vbGR5IE5vcm9uaGEiLCJlbWFpbCI6ImFybm9sZEBzY3JlZW5zaG90Ym90LmlvIiwidmVyIjoxLCJpc3MiOiJodHRwczovL2ludGVncmF0b3ItNDQ2ODMyOS5va3RhLmNvbSIsImF1ZCI6IjBvYTFheGhxYzUzSUhYV1drNjk4IiwiaWF0IjoxNzk3MTgwMTkzLCJleHAiOjE3OTcxODM3OTMsImp0aSI6IklELkJxRnF3cldKam5EYWZOOVBSalZfTU9LdDhYTUZfTjMyZEVhX0NueW9sLUEiLCJhbXIiOlsibWZhIiwib3RwIiwicHdkIiwib2t0YV92ZXJpZnkiXSwiaWRwIjoiMDBvMTF1djlqbGRYbGR4MWw2OTgiLCJub25jZSI6Im44ODgyMjkyMDI1NDU4NDU5OTYxMiIsInByZWZlcnJlZF91c2VybmFtZSI6ImFybm9sZEBzY3JlZW5zaG90Ym90LmlvIiwiYXV0aF90aW1lIjoxNzk3MTc4MTg5LCJhdF9oYXNoIjoiT2RKU0ttaVc3ZURVS2QzZmltcWRtZyJ9.ierqYHNkZUbkPk6Q8AGBNvJiizrb3QQjScPKZLepFbfAipRjDznJqWBeArv-eSayh4BlG9s3QDqEyacBCjH1XmLFdxf9arW2OTSsQRnGz5575noZni48PHP4DUrA0PP6FKBLGFveKkzS8etgMrpS0hx77FVQ4-JaxGXygfjLpZsF8ZxYVDNjdR3D65wc_Qr-RceX79qAjiaCss6JqrifIXrx5mpxVwqwkpUz7l7lsNdR9sof7Gk6SyQ4pbVVMfv_k0JsLa-bY3PPWKNqonQ1JXxfZxZ21aAOUVisR4CzyIhGWBD45XQunRfnnfvnz1sz4aODB-BbATwkFimvkkrLYQ"))
    (finishes (verify-nonce id-token "n88822920254584599612"))
    (finishes (verify-nonce id-token nil))
    (finishes
      ;; e.g. GitHub, no id-token, and no nonce
      (verify-nonce nil nil))
    (signals-error-matching ()
        (verify-nonce id-token
                      "n1111")
        ".*nonce mismatch.*")))
