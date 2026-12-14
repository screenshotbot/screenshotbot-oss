;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :nursery/timers
  (:use #:cl)
  (:import-from #:nursery
                #:cancel
                #:nursery-sleep
                #:with-nursery
                #:start-soon)
  (:export
   #:run-with-timeout
   #:timed-out-error))
(in-package :nursery/timers)

(define-condition timed-out-error (error)
  ())

(defun run-with-timeout (fn &key (timeout (error "must provide :timeout")))
  "Calls FN, with no arguments, on the current thread, and returns its
values. If it doesn't complete within TIMEOUT seconds, FN is cancelled
and this signals a TIMED-OUT-ERROR.

FN runs as the body of a new nursery, which a watchdog task cancels
once the timeout has passed. So FN sees the dynamic bindings, handlers
and restarts of the caller, and it can exit non-locally.

Cancellation is cooperative (see NURSERY:CANCEL): FN only exits at its
next CHECKPOINT or NURSERY-SLEEP. So a FN that is blocked on I/O, or
never checkpoints, runs to completion, and this signals only after
that. A FN that completes after the timeout had passed is still
reported as timed out, and its values are discarded.

If FN signals an error, this signals a NURSERY:NURSERY-ERROR with that
error as its failure, and not a TIMED-OUT-ERROR, even if the timeout
had passed. This is because FN is the body of a WITH-NURSERY."
  (let ((timed-out-p nil))
    (multiple-value-prog1
        (with-nursery (nursery)
          (start-soon
           nursery
           (lambda ()
             ;; If FN exits first, it cancels the nursery, and this
             ;; NURSERY-SLEEP exits from the task.
             (nursery-sleep timeout)
             (setf timed-out-p t)
             (cancel nursery))
           :name "run-with-timeout-watchdog")
          (unwind-protect
               (funcall fn)
            ;; Wake up the watchdog, however FN exits. Otherwise the
            ;; WITH-NURSERY would wait for the rest of the timeout.
            (cancel nursery)))
      ;; The watchdog is complete by now, so it's safe to read this.
      (when timed-out-p
        (error 'timed-out-error)))))
