;;; iit-perfdata.el --- Integration tests for Icinga 2 perfdata writers -*- lexical-binding: t -*-

;; SPDX-FileCopyrightText: 2026 Icinga GmbH <https://icinga.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests of perfdata writers in Icinga 2 clusters running in podman containers, see iit-lib.el.
;; They are tagged :perfdata.

;;; Code:

(require 'ert)
(require 'iit-lib)

;;;; Helpers

(defun otlp-writer-name (i)
  "Return the name of the I-th OTLPMetricsWriter of `otlp-writers-config'."
  (format "otlp-%d" i))

(defun otlp-writers-config (count)
  "Return config statements for COUNT OTLPMetricsWriters with HA enabled.
They export to a port where nothing listens, which doesn't matter as long as
there are no check results: the writers only connect once they have metrics to
send.  With TLS enabled, starting a writer loads the node's certificate and key,
which makes activating all of them take a while."
  (cl-loop for i below count
           collect `(object OTLPMetricsWriter ,(otlp-writer-name i)
                            (host "127.0.0.1")
                            (port 4318)
                            (enable_ha t)
                            (enable_tls t)
                            (tls_ca_file (raw "DataDir + \"/certs/ca.crt\""))
                            (tls_cert_file (raw "DataDir + \"/certs/\" + NodeName + \".crt\""))
                            (tls_key_file (raw "DataDir + \"/certs/\" + NodeName + \".key\"")))))

(defun otlp-writers-resumed (node)
  "Return the names of the OTLPMetricsWriters that are not paused on NODE."
  (cl-loop for result in (alist-get 'results (iit-api-request
                                              'GET node "v1/objects/otlpmetricswriters?attrs=paused"))
           when (eq (alist-get 'paused (alist-get 'attrs result)) :false)
           collect (alist-get 'name result)))

;;;; Tests

(ert-deftest otlp-writer-authority-during-activation ()
  "Test that a master doesn't resume HA writers before it has started them.

When a node starts, or its new worker takes over after a reload, it activates
its objects in order of their activation priority.  ApiListener comes first and
connects to the other master of the zone right away.  The Hello message of the
other master then makes the node update the authority of all HA objects.  For
OTLPMetricsWriters that weren't started yet, this called Resume(), which
dereferenced the exporter created in Start() and crashed Icinga 2
\(Icinga/icinga2#11010).  Once the fix skips them, they have to be resumed
afterwards, so that each writer runs on one of the masters."
  :tags '(:perfdata)
  ;; Activating this many writers takes long enough that the masters connect to each other first.
  (let* ((num-writers 2000)
         (names (sort (mapcar #'otlp-writer-name (number-sequence 0 (1- num-writers)))
                      #'string<))
         (config `("conf.d/otlp.conf" ,@(otlp-writers-config num-writers))))
    (iit-with-cluster ((master-1 :zone "master" :files (,config))
                       (master-2 :zone "master" :files (,config))
                       :start nil)
      (cl-labels ((wait-activated (node)
                    ;; ApiListener logs `iit-ready-regexp' before the writers are activated, so wait
                    ;; for the end of the activation instead.  Fails if NODE crashes before.
                    (iit-expect-log node (regexp-quote "Activated all objects.")))
                  (check-connected-during-activation (node other)
                    ;; If this fails, NODE activated its objects too fast for the test to be
                    ;; meaningful: it must connect to OTHER before it has activated all writers.  More
                    ;; writers make the activation take longer.
                    (let* ((log (iit-node-log node))
                           (connected (string-search (format "New client connection for identity '%s'"
                                                             other)
                                                     log))
                           (activated (string-search "Activated all objects." log)))
                      (should connected)
                      (should activated)
                      (should (< connected activated))))
                  (check-authority ()
                    ;; Every writer must run on exactly one of the masters.  The masters agree on that
                    ;; once they have updated the authority after connecting, which they do at least
                    ;; every 10 s.
                    (iit-wait-until
                     "each writer to run on exactly one master"
                     (lambda ()
                       (equal (sort (append (otlp-writers-resumed 'master-1)
                                            (otlp-writers-resumed 'master-2))
                                    #'string<)
                              names)))))
        (iit-node-start 'master-1)
        (wait-activated 'master-1)

        ;; master-2 connects to master-1 while it activates its writers.
        (iit-node-start 'master-2)
        (wait-activated 'master-2)
        (check-connected-during-activation 'master-2 "master-1")
        (check-authority)

        ;; The same happens when master-2's new worker takes over after a reload, which is where
        ;; the crash was reported.  Each round is another chance to hit the race.
        (dotimes (_ 3)
          (iit-node-reload 'master-2)
          (wait-activated 'master-2)
          (check-connected-during-activation 'master-2 "master-1")
          (check-authority))))))

(provide 'iit-perfdata)
;;; iit-perfdata.el ends here
