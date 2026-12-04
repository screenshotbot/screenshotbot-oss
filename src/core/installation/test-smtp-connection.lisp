;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :core/installation/test-smtp-connection
  (:use #:cl)
  (:import-from #:it.bese.fiveam
                #:signals
                #:is
                #:test))
(in-package :core/installation/test-smtp-connection)

(util/fiveam:def-suite)

(defun wait-for-eof (stream &key (timeout 5))
  "Returns :CLOSED if the peer closes the connection within TIMEOUT
seconds, and :OPEN otherwise. (usocket:wait-for-input doesn't report
EOF as readable on all implementations, so we read in a separate
thread.)"
  (let* ((eof nil)
         (thread (bt:make-thread
                  (lambda ()
                    (ignore-errors
                     (loop while (read-char stream nil nil)))
                    (setf eof t))
                  :name "wait-for-eof")))
    (loop repeat (* 10 timeout)
          until eof
          do (sleep 0.1))
    (cond
      (eof
       (bt:join-thread thread)
       :closed)
      (t
       ;; The caller closes the socket, which unblocks the reader.
       :open))))

(defun fake-smtp-server (listener &key (mail-from-code 250))
  "Accept one connection on LISTENER and speak just enough SMTP for
cl-smtp:send-email. Returns :CLOSED if the client closed its end of the
connection after the conversation, or :OPEN if it didn't within a few
seconds."
  (let ((socket (usocket:socket-accept listener)))
    (unwind-protect
         (let ((stream (usocket:socket-stream socket)))
           (labels ((reply (code)
                      (format stream "~a ok~c~c" code #\Return #\Linefeed)
                      (finish-output stream))
                    (read-command ()
                      (string-right-trim '(#\Return)
                                         (or (read-line stream nil) ""))))
             (block conversation
               (reply 220)
               (loop
                 (let ((command (read-command)))
                   (cond
                     ((str:starts-with-p "HELO" command)
                      (reply 250))
                     ((str:starts-with-p "MAIL FROM" command)
                      (reply mail-from-code)
                      (unless (= 250 mail-from-code)
                        (return-from conversation)))
                     ((str:starts-with-p "RCPT TO" command)
                      (reply 250))
                     ((equal "DATA" command)
                      (reply 354)
                      (loop until (equal "." (read-command)))
                      (reply 250))
                     ((equal "QUIT" command)
                      (reply 221)
                      (return-from conversation))
                     (t
                      (return-from conversation))))))
             ;; Like the real mail server, we don't close our end
             ;; first. A client that closes the connection will give
             ;; us an EOF.
             (wait-for-eof stream)))
      (usocket:socket-close socket))))

(defun call-with-fake-smtp-server (fn &rest server-args)
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0
                                          :reuse-address t))
         (result nil)
         (thread (bt:make-thread
                  (lambda ()
                    (setf result
                          (apply #'fake-smtp-server listener server-args)))
                  :name "fake-smtp-server")))
    (unwind-protect
         (progn
           (funcall fn (usocket:get-local-port listener))
           (bt:join-thread thread)
           result)
      (usocket:socket-close listener))))

(defun send-test-email (port)
  (cl-smtp:send-email "127.0.0.1"
                      "from@example.com"
                      "to@example.com"
                      "subject"
                      "body"
                      :port port))

(test connection-is-closed-after-sending-mail
  (is (eql :closed
           (call-with-fake-smtp-server
            (lambda (port)
              (send-test-email port))))))

(test connection-is-closed-when-the-server-rejects-the-mail
  (is (eql :closed
           (call-with-fake-smtp-server
            (lambda (port)
              (signals cl-smtp::smtp-protocol-error
                (send-test-email port)))
            :mail-from-code 550))))
