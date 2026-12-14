;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :nursery/test-timers
  (:use #:cl
        #:fiveam)
  (:import-from #:nursery
                #:cancel
                #:nursery-sleep
                #:start-soon
                #:with-nursery)
  (:import-from #:nursery/timers
                #:timed-out-error
                #:run-with-timeout))
(in-package :nursery/test-timers)


(fiveam:def-suite* :nursery/test-timers)

(defvar *test-var* :global)

(def-fixture state ()
  (with-nursery (nursery)
    (&body)))

(test happy-path
  (with-fixture state ()
    (let ((result nil))
      (run-with-timeout
       (lambda ()
         (setf result :done))
       :timeout 30)
      (is (eql :done result)))))

(test actual-timeout
  (with-fixture state ()
   (let ((result nil))
     (signals timed-out-error
       (run-with-timeout
        (lambda ()
          (loop for i from 0 to 10
                do
                (nursery-sleep 1))
          (setf result :done))
        :timeout 0))
     (is (eql nil result)))))

(test background-job-crashes
  (with-fixture state ()
    (let ((start-time (get-universal-time)))
      (signals nursery:nursery-error
        (run-with-timeout
         (lambda ()
           (error "background error"))
         :timeout 10))
      (is (< (- (get-universal-time) start-time) 3)))))

(test job-longer-than-a-second-is-not-timed-out
  (with-fixture state ()
    (let ((result nil))
      (run-with-timeout
       (lambda ()
         (nursery-sleep 1.5)
         (setf result :done))
       :timeout 10)
      (is (eql :done result)))))

(test nonzero-timeout
  (with-fixture state ()
    (let ((result nil)
          (start-time (get-internal-real-time)))
      (signals timed-out-error
        (run-with-timeout
         (lambda ()
           (loop repeat 100
                 do (nursery-sleep 0.1))
           (setf result :done))
         :timeout 0.5))
      (is (eql nil result))
      (is (< (- (get-internal-real-time) start-time)
             (* 3 internal-time-units-per-second))))))

(defun elapsed-seconds (start-time)
  (/ (- (get-internal-real-time) start-time)
     internal-time-units-per-second))

(test returns-the-values-of-fn
  (with-fixture state ()
    (is (equal '(1 2)
               (multiple-value-list
                (run-with-timeout
                 (lambda ()
                   (values 1 2))
                 :timeout 30))))))

(test fn-sees-the-dynamic-bindings-of-the-caller
  (with-fixture state ()
    (let ((*test-var* :rebound))
      (is (eql :rebound
               (run-with-timeout
                (lambda ()
                  *test-var*)
                :timeout 30))))))

(test fn-that-completes-after-the-timeout-is-still-timed-out
  (with-fixture state ()
    (signals timed-out-error
      (run-with-timeout
       (lambda ()
         ;; Not a checkpoint
         (sleep 0.5)
         :done)
       :timeout 0.1))))

(test non-local-exit-does-not-wait-for-the-timeout
  (with-fixture state ()
    (let ((start-time (get-internal-real-time)))
      (is (eql :exited
               (block nil
                 (run-with-timeout
                  (lambda ()
                    (return :exited))
                  :timeout 30))))
      (is (< (elapsed-seconds start-time) 3)))))

(test cancelling-an-enclosing-nursery-cancels-fn
  (let ((start-time (get-internal-real-time))
        (result nil))
    (with-nursery (outer)
      (start-soon outer
                  (lambda ()
                    (nursery-sleep 0.2)
                    (cancel outer)))
      (run-with-timeout
       (lambda ()
         (nursery-sleep 30)
         (setf result :fn-completed))
       :timeout 30)
      (setf result :body-completed))
    (is (eql nil result))
    (is (< (elapsed-seconds start-time) 3))))
