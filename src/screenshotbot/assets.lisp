;;;; Copyright 2018-Present Modern Interpreters Inc.
;;;;
;;;; This Source Code Form is subject to the terms of the Mozilla Public
;;;; License, v. 2.0. If a copy of the MPL was not distributed with this
;;;; file, You can obtain one at https://mozilla.org/MPL/2.0/.

(defpackage :screenshotbot/assets
  (:use :cl)
  (:import-from #:core/installation/installation
                #:installation-domain)
  (:import-from #:core/ui/assets
                #:*asset-list*
                #:define-css
                #:define-js
                #:ensure-asset)
  (:import-from #:screenshotbot/artifacts
                #:artifact-file-name
                #:artifact-link)
  (:import-from #:screenshotbot/installation
                #:installation
                #:installation-cdn
                #:pre-compiled-assets)
  (:import-from #:screenshotbot/server
                #:acceptor
                #:defhandler)
  (:import-from #:util/store/store
                #:add-datastore-hook)
  (:export
   #:*asset-list*
   #:define-css
   #:define-js
   #:ensure-asset))
(in-package :screenshotbot/assets)
(named-readtables:in-readtable :interpol-syntax)


(defhandler (static-recorder-master :uri "/release/recorder-master.jar") ()
  (hunchentoot:handle-static-file #P "/home/arnold/builds/silkwrmsdk/binary/build/libs/binary-0.1.0-all.jar"))


(flet ((output-file ()  (asdf:output-file 'asdf:compile-op
                                          (asdf:find-component :screenshotbot.sdk/deliver "deliver-sdk"))) )
 (defhandler (static-recorder-linux :uri "/release/recorder-linux.sh") ()
   (hunchentoot:handle-static-file
    (output-file)))

  (defhandler (nil :uri "/recorder-linux.sh") ()
    (let ((util.cdn:*cdn-cache-key* (format nil "~d"
                                            (ignore-errors
                                             (file-write-date (output-file))))))
     (hunchentoot:redirect (util.cdn:make-cdn "/release/recorder-linux.sh")))))

(defhandler (nil :uri "/recorder-master.jar") ()
  (hex:safe-redirect "/release/recorder-master.jar"))

(define-css acceptor "/assets/css/default.css" :screenshotbot.css-assets)

(defvar *debug-owners* (make-hash-table :test #'equal)
  "?owner=tdrhq, we might want that to serve a debug version of the CLI")

(defmethod generate-.sh (asset)
  (let* ((name (asset-name asset))
         (owner (ignore-errors
                 ;; hunchentoot:*request* will be unbound in tests
                 (hunchentoot:parameter "owner")))
         (debugp (gethash owner *debug-owners*))
         (domain (or
                  (unless debugp
                    ;; debug versions never go via CDN!
                    (installation-cdn (installation)))
                  ;; A hack for staging:
                  (installation-domain (installation)))))
    (flet ((make-link (platform)
             (cond
               (debugp
                (format nil "~a/artifact/releases/debug/~a-~a" domain name platform))
               (t
                (format nil "~a/artifact/${VERSION}~a-~a" domain name platform))))
           (fetch (link)
             (format nil "$CURL --progress-bar ~a --output $INSTALLER"
                     link)))
     (let* ((darwin-link (make-link "darwin"))
            (linux-link (make-link "linux"))
            (arm64-link (format nil "~a-arm64" linux-link))
            (domain (installation-domain (installation))))
       #?"#!/bin/sh
set -e

type=`uname`

INSTALLER=screenshotbot-installer.sh
CURL=\"curl --retry 3 \"
VERSION=`$CURL --fail ${domain}/recorder-version/current || true`

if [ $type = \"Linux\" ] ; then
  if [ \"`uname -m`\" = \"aarch64\" ] ; then
    ${(fetch arm64-link)}
  else
    ${(fetch linux-link)}
  fi
elif [ $type = \"Darwin\" ] ; then
  ${(fetch darwin-link)}
else
  echo Unknown uname type: $type, please message support@screenshotbot.io
fi
sh ./$INSTALLER
rm -f $INSTALLER
"))))

(defmethod hardcoded-recorder-version (installation)
  "releases/2.18.15/")

(defmethod generate-installer-without-self-executable (asset)
  ;; This is not ready for prime time yet.
  (let ((name (asset-name asset))
        (domain (or
                 (installation-cdn (installation))
                 ;; A hack for staging:
                 (installation-domain (installation)))))
    (flet ((make-link (platform)
             (format nil "~a/artifact/${VERSION}~a-~a-without-installer.tar.gz" domain name platform))
           (fetch (link)
             (format nil "$CURL --progress-bar ~a --output $ARCHIVE"
                     link)))
     (let* ((darwin-link (make-link "darwin"))
            (linux-link (make-link "linux"))
            (arm64-link (format nil "~a-arm64" linux-link))
            (domain (installation-domain (installation)))
            (hardcoded-recorder-version (hardcoded-recorder-version (installation)))
            (version-endpoint
              (cond
                ((equal "1" (hunchentoot:parameter "force-crash"))
                 ;; Testing if the endpoint crashes
                 "/force-crash")
                (t
                 "/recorder-version/current"))))
       #?"#!/bin/sh
set -e

type=`uname`

ARCHIVE=installer.tar.gz
CURL=\"curl --retry 3 \"
VERSION=`$CURL --fail ${domain}${version-endpoint} || echo ${hardcoded-recorder-version} `
OUTPUTDIR=\"$HOME/.screenshotbot/$VERSION\"

mkdir -p \"$OUTPUTDIR\"
cd \"$OUTPUTDIR\"

if [ $type = \"Linux\" ] ; then
  if [ \"`uname -m`\" = \"aarch64\" ] ; then
    ${(fetch arm64-link)}
  else
    ${(fetch linux-link)}
  fi
elif [ $type = \"Darwin\" ] ; then
  ${(fetch darwin-link)}
else
  echo Unknown uname type: $type, please message support@screenshotbot.io
fi
tar xvzf ./$ARCHIVE

mkdir -p \"$HOME/screenshotbot\"
ln -sf \"$PWD/screenshotbot/recorder\" \"$HOME/screenshotbot/recorder\"

rm -f \"$HOME/screenshotbot/recorder.lwheap\" # old file
rm -f $ARCHIVE
"))))

(defclass abstract-asset ()
  ((name :initarg :name
         :reader asset-name)))

(defclass recorder-asset (abstract-asset)
  ())

(defmacro define-platform-asset (name asset)
  (let* ((generate-fn (intern (format nil "GENERATE-~a-PLATFORM-ASSETS" (str:upcase name)))))
   `(progn
      (defhandler (nil :uri ,(format nil "/~a.sh" name)) ()
        (setf (hunchentoot:content-type*) "application/x-sh")
        (setf (hunchentoot:header-out "Cache-Control") "max-age=259200")
        (generate-.sh ,asset))

      (defhandler (nil :uri ,(format nil "/~a-v2.sh" name)) ()
        (setf (hunchentoot:content-type*) "application/x-sh")
        (setf (hunchentoot:header-out "Cache-Control") "max-age=259200")
        (generate-installer-without-self-executable ,asset))

      (defhandler (nil :uri ,(format nil "/~a.exe" name)) ()
        (hunchentoot:redirect
         (artifact-link ,(format nil "~a-win.exe" name) :cdn t))))))

(defvar *recorder-asset*
  (make-instance 'recorder-asset
                 :name "recorder"))

(define-platform-asset "recorder" *recorder-asset*)

(defhandler (recorder-incorrect :uri "/recorder") ()
  (setf (hunchentoot:return-code*) 404)
  "Page not found. Did you mean /recorder.sh? Or for Windows, this would be /recorder-win.exe")


(define-js acceptor "/assets/js/dashboard.js" :screenshotbot.js-assets)

(defhandler (nil :uri "/setup-oss.sh") ()
  (setf (hunchentoot:content-type*) "application/x-sh")
  (hunchentoot:handle-static-file
   (asdf:system-relative-pathname :screenshotbot "setup-oss.sh")))


(defhandler (nil :uri "/screenshotbot-cli-versions") ()
  "Used by `mise` to figure out all the versions of the CLI. Order matters: https://mise.jdx.dev/tool-plugin-development.html#available-hook"
  (let ((lines (mapcar #'str:trim
                       (str:lines
                        (uiop:run-program
                         "ls /mnt/efs/fs1/production/object-store/artifacts/releases/*/recorder-darwin-without-installer.tar.gz"
                         :output 'string
                         :error-output t)))))
    (json:encode-json-to-string
     (reverse
      (sort
       (loop for line in lines
             for ver = (elt (reverse (str:split "/" line)) 1)
             ;; Skips "NIL", pre-release names, and the unversioned
             ;; `debug` directory that DEPLOY/SDK:DEPLOY-DEBUG-SDK
             ;; pushes to.
             when (uiop:parse-version ver)
               collect ver)
       #'uiop:version<)))))
