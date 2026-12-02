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

;;;;; VictoriaMetrics

;; VictoriaMetrics serves as the backend for writers that would otherwise need a separate service
;; each: it accepts the Graphite plaintext and the OpenTSDB telnet protocol, and returns what it
;; received through its HTTP API.

(defconst victoriametrics-image "docker.io/victoriametrics/victoria-metrics:v1.157.0"
  "The VictoriaMetrics image used as perfdata backend.")

(defconst victoriametrics-http-port 8428)

(defun victoriametrics-service ()
  "Return the spec of a VictoriaMetrics service for `iit-with-cluster'.
It listens for Graphite on port 2003 and for OpenTSDB on port 4242."
  `(victoriametrics :image ,victoriametrics-image
                    :args ("-graphiteListenAddr=:2003"
                           "-opentsdbListenAddr=:4242")
                    :ports (,victoriametrics-http-port)
                    :ready (http ,victoriametrics-http-port "/health")))

(defun victoriametrics--series-key (metric)
  "Return a string identifying the series with the labels METRIC.
It has the form NAME{LABEL=VALUE,...} with the labels sorted by name."
  (let ((name (alist-get '__name__ metric))
        (labels (sort (cl-loop for (label . value) in metric
                               unless (eq label '__name__)
                               collect (format "%s=%s" label value))
                      #'string<)))
    (if labels
        (format "%s{%s}" name (string-join labels ","))
      name)))

(defun victoriametrics-parse-export (export)
  "Parse the response of /api/v1/export into a list of (SERIES VALUE SECONDS).
EXPORT has one JSON object per line and series, see
`victoriametrics--series-key' for SERIES."
  (cl-loop for line in (split-string export "\n" t)
           for series = (json-parse-string line :object-type 'alist :array-type 'list)
           for key = (victoriametrics--series-key (alist-get 'metric series))
           nconc (cl-loop for value in (alist-get 'values series)
                          for ms in (alist-get 'timestamps series)
                          collect (list key (float value) (/ ms 1000)))))

(defun victoriametrics-samples ()
  "Return all samples VictoriaMetrics has received.
See `victoriametrics-parse-export' for the format."
  (let ((address (iit-service-address 'victoriametrics victoriametrics-http-port)))
    ;; Make recently received samples visible to queries.
    (iit-http-request-string 'GET (format "http://%s/internal/force_flush" address))
    (victoriametrics-parse-export
     (iit-http-request-string 'GET (format "http://%s/api/v1/export?match[]=%s" address
                                           (url-hexify-string "{__name__=~\".+\"}"))))))

(defun expect-perfdata-samples (expected timestamp)
  "Wait until VictoriaMetrics has received the samples EXPECTED and check them.
EXPECTED is a list of (SERIES VALUE), see `victoriametrics-parse-export', where
a VALUE of nil matches any value.  Every series must have exactly one sample at
TIMESTAMP, and there must be no other series."
  (let ((series (mapcar #'car expected)))
    (iit-wait-until
     "the perfdata to arrive in VictoriaMetrics"
     (lambda ()
       (let ((received (mapcar #'car (victoriametrics-samples))))
         (cl-every (lambda (s) (member s received)) series))))
    (cl-flet ((normalize (samples)
                (sort samples (lambda (a b) (string< (car a) (car b))))))
      (should (equal (normalize
                      (mapcar (pcase-lambda (`(,series ,value ,seconds))
                                (list series
                                      (if (cadr (assoc series expected)) value 'any)
                                      seconds))
                              (victoriametrics-samples)))
                     (normalize
                      (mapcar (pcase-lambda (`(,series ,value))
                                (list series (if value (float value) 'any) timestamp))
                              expected)))))))

;;;;; Check results

(defun perfdata-process-check-result (node type obj timestamp)
  "Submit a WARNING check result of for OBJ of TYPE at TIMESTAMP to NODE.
Its perfdata has a value with all thresholds, and one with none and a label
that needs escaping."
  (let ((response (iit-api-request
                   'POST node "v1/actions/process-check-result"
                   `((type . ,(symbol-name type))
                     (,(intern (downcase (symbol-name type))) . ,obj)
                     (exit_status . 1)
                     (plugin_output . "WARNING - load is high")
                     (performance_data . ["load=1.5;2;3;0;10" "'rta time'=0.5"])
                     (execution_start . ,timestamp)
                     (execution_end . ,timestamp)))))
    (should (equal (mapcar (lambda (result) (alist-get 'code result))
                           (alist-get 'results response))
                   '(200)))))

;;;;; OTLPMetricsWriter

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

(ert-deftest perfdata-otlp-authority-during-activation ()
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

(ert-deftest perfdata-graphite-basic ()
  "Test that GraphiteWriter sends perfdata and metadata of check results."
  :tags '(:perfdata)
  (let ((timestamp (truncate (float-time))))
    (iit-with-cluster ((master-1 :files (("conf.d/graphite.conf"
                                          (object GraphiteWriter "graphite"
                                                  (host "victoriametrics")
                                                  (port 2003)
                                                  (enable_send_thresholds t)
                                                  (enable_send_metadata t)))
                                         ("conf.d/perfdata-objects.conf"
                                          (object Host "web.example.com"
                                                  (check_command "dummy")
                                                  (enable_active_checks nil))
                                          (object Service "s1"
                                                  (host_name "web.example.com")
                                                  (check_command "dummy")
                                                  (enable_active_checks nil)
                                                  (max_check_attempts 1)))))
                       :services (,(victoriametrics-service)))
      (iit-expect-log 'master-1 (regexp-quote "'graphite' resumed."))
      (perfdata-process-check-result 'master-1 'Service "web.example.com!s1" timestamp)
      ;; Dots in the host name are replaced, as they separate the levels of the metric name.
      (let ((prefix "icinga2.web_example_com.services.s1.dummy"))
        (expect-perfdata-samples
         (mapcar (pcase-lambda (`(,name ,value)) (list (concat prefix "." name) value))
                 '(("perfdata.load.value" 1.5)
                   ("perfdata.load.warn" 2)
                   ("perfdata.load.crit" 3)
                   ("perfdata.load.min" 0)
                   ("perfdata.load.max" 10)
                   ("perfdata.rta_time.value" 0.5)
                   ("metadata.state" 1)
                   ("metadata.current_attempt" 1)
                   ("metadata.max_check_attempts" 1)
                   ("metadata.state_type" 1)
                   ("metadata.reachable" 1)
                   ("metadata.downtime_depth" 0)
                   ("metadata.acknowledgement" 0)
                   ("metadata.latency" nil)
                   ("metadata.execution_time" nil)))
         timestamp)))))

(ert-deftest perfdata-opentsdb-basic ()
  "Test that OpenTsdbWriter sends perfdata and metadata of check results."
  :tags '(:perfdata)
  (let ((timestamp (truncate (float-time))))
    (iit-with-cluster ((master-1 :files (("conf.d/opentsdb.conf"
                                          (object OpenTsdbWriter "opentsdb"
                                                  (host "victoriametrics")
                                                  (port 4242)))
                                         ("conf.d/perfdata-objects.conf"
                                          (object Host "web.example.com"
                                                  (check_command "dummy")
                                                  (enable_active_checks nil))
                                          (object Service "s1"
                                                  (host_name "web.example.com")
                                                  (check_command "dummy")
                                                  (enable_active_checks nil)
                                                  (max_check_attempts 1)))))
                       :services (,(victoriametrics-service)))
      (iit-expect-log 'master-1 (regexp-quote "'opentsdb' resumed."))
      (perfdata-process-check-result 'master-1 'Service "web.example.com!s1" timestamp)
      (let ((service-tags "{host=web.example.com}")
            (check-tags "{host=web.example.com,service=s1,type=service}"))
        (expect-perfdata-samples
         (append
          (mapcar (pcase-lambda (`(,name ,value))
                    (list (concat "icinga.service.s1." name service-tags) value))
                  '(("load" 1.5)
                    ("load_warn" 2)
                    ("load_crit" 3)
                    ("load_min" 0)
                    ("load_max" 10)
                    ("rta_time" 0.5)
                    ("state" 1)
                    ("state_type" 1)
                    ("reachable" 1)
                    ("downtime_depth" 0)
                    ("acknowledgement" 0)))
          (mapcar (pcase-lambda (`(,name ,value))
                    (list (concat "icinga.check." name check-tags) value))
                  '(("current_attempt" 1)
                    ("max_check_attempts" 1)
                    ("latency" nil)
                    ("execution_time" nil))))
         timestamp)))))

;;;; Self-tests

(ert-deftest victoriametrics-parse-export ()
  :tags '(:self-test)
  (should (equal (victoriametrics-parse-export "\
{\"metric\":{\"__name__\":\"a.b\"},\"values\":[1.5,2],\"timestamps\":[1000,2000]}
{\"metric\":{\"type\":\"service\",\"__name__\":\"c\",\"host\":\"h.example.com\"},\"values\":[3],\"timestamps\":[5000]}
")
                 '(("a.b" 1.5 1)
                   ("a.b" 2.0 2)
                   ("c{host=h.example.com,type=service}" 3.0 5))))
  (should (null (victoriametrics-parse-export ""))))

(provide 'iit-perfdata)
;;; iit-perfdata.el ends here
