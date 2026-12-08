;;; iit-perfdata.el --- Integration tests for Icinga 2 perfdata writers -*- lexical-binding: t -*-

;; SPDX-FileCopyrightText: 2026 Icinga GmbH <https://icinga.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests of perfdata writers in Icinga 2 clusters running in podman containers, see iit-lib.el.
;; They are tagged :perfdata.

;;; Code:

(require 'ert)
(require 'iit-lib)
(require 'iso8601)

;;;; Helpers

;;;;; VictoriaMetrics

;; VictoriaMetrics serves as the backend for writers that would otherwise need a separate service
;; each: it accepts the Graphite plaintext and the OpenTSDB telnet protocol, the InfluxDB line
;; protocol (v1 and v2 write API) and OTLP metrics, and returns what it received through its HTTP
;; API.

(defconst victoriametrics-image "docker.io/victoriametrics/victoria-metrics:v1.157.0"
  "The VictoriaMetrics image used as perfdata backend.")

(defconst victoriametrics-http-port 8428)

(cl-defun victoriametrics-service (&key tls args)
  "Return the spec of a VictoriaMetrics service for `iit-with-cluster'.
It listens for Graphite on port 2003 and for OpenTSDB on port 4242.  The
InfluxDB and OTLP endpoints are served on `victoriametrics-http-port', with TLS
if TLS is non-nil, using a certificate signed by the cluster's CA.  ARGS are
additional command line arguments."
  `(victoriametrics :image ,victoriametrics-image
                    :args ("-graphiteListenAddr=:2003"
                           "-opentsdbListenAddr=:4242"
                           ,@(when tls
                               '("-tls"
                                 "-tlsCertFile=/certs/victoriametrics.crt"
                                 "-tlsKeyFile=/certs/victoriametrics.key"))
                           ,@args)
                    :ports (,victoriametrics-http-port)
                    ,@(when tls `(:https (,victoriametrics-http-port) :certs "/certs"))
                    :ready (http ,victoriametrics-http-port "/health")))

(defun victoriametrics--series-key (metric &optional masked-labels)
  "Return a string identifying the series with the labels METRIC.
It has the form NAME{LABEL=VALUE,...} with the labels sorted by name.  The
values of labels in MASKED-LABELS, a list of symbols, are replaced with *."
  (let ((name (alist-get '__name__ metric))
        (labels (sort (cl-loop for (label . value) in metric
                               unless (eq label '__name__)
                               collect (format "%s=%s" label
                                               (if (memq label masked-labels) "*" value)))
                      #'string<)))
    (if labels
        (format "%s{%s}" name (string-join labels ","))
      name)))

(defun victoriametrics-parse-export (export &optional masked-labels)
  "Parse the response of /api/v1/export into a list of (SERIES VALUE SECONDS).
EXPORT has one JSON object per line and series, see
`victoriametrics--series-key' for SERIES and MASKED-LABELS."
  (cl-loop for line in (split-string export "\n" t)
           for series = (json-parse-string line :object-type 'alist :array-type 'list)
           for key = (victoriametrics--series-key (alist-get 'metric series) masked-labels)
           nconc (cl-loop for value in (alist-get 'values series)
                          for ms in (alist-get 'timestamps series)
                          collect (list key (float value) (/ ms 1000)))))

(defun victoriametrics-samples (&optional masked-labels)
  "Return all samples VictoriaMetrics has received.
See `victoriametrics-parse-export' for the format and MASKED-LABELS."
  (cl-flet ((url (path) (iit-service-url 'victoriametrics victoriametrics-http-port path)))
    ;; Make recently received samples visible to queries.
    (iit-http-request-string 'GET (url "/internal/force_flush"))
    (victoriametrics-parse-export
     (iit-http-request-string 'GET (url (concat "/api/v1/export?match[]="
                                                (url-hexify-string "{__name__=~\".+\"}"))))
     masked-labels)))

(defun expect-perfdata-samples (expected timestamp &optional masked-labels)
  "Wait until VictoriaMetrics has received the samples EXPECTED and check them.
EXPECTED is a list of (SERIES VALUE), see `victoriametrics-parse-export', where
a VALUE of nil matches any value.  Every series must have exactly one sample at
TIMESTAMP, and there must be no other series.  Labels in MASKED-LABELS must be
present, but their values are written as * in EXPECTED, as they vary."
  (let ((series (mapcar #'car expected)))
    (iit-wait-until
     "the perfdata to arrive in VictoriaMetrics"
     (lambda ()
       (let ((received (mapcar #'car (victoriametrics-samples masked-labels))))
         (cl-every (lambda (s) (member s received)) series))))
    (cl-flet ((normalize (samples)
                (sort samples (lambda (a b) (string< (car a) (car b))))))
      (should (equal (normalize
                      (mapcar (pcase-lambda (`(,series ,value ,seconds))
                                (list series
                                      (if (cadr (assoc series expected)) value 'any)
                                      seconds))
                              (victoriametrics-samples masked-labels)))
                     (normalize
                      (mapcar (pcase-lambda (`(,series ,value))
                                (list series (if value (float value) 'any) timestamp))
                              expected)))))))

;;;;; Elasticsearch

;; Elasticsearch 9 fails to start if the kernel has no /proc/self/coredump_filter, which it
;; unconditionally writes to on Linux, and that only exists with CONFIG_COREDUMP.  8.x doesn't touch
;; it, and is what the Icinga 2 documentation requires anyway.
(defconst elasticsearch-image "docker.elastic.co/elasticsearch/elasticsearch:8.19.0"
  "The Elasticsearch image used as backend of ElasticsearchWriter.")

(defconst elasticsearch-http-port 9200)

(defun elasticsearch-service (&optional tls)
  "Return the spec of a single-node Elasticsearch service for `iit-with-cluster'.
Without TLS, security is disabled, so it speaks plain HTTP.  With TLS, it serves
HTTPS with a certificate signed by the cluster's CA.  This needs security, but
anonymous users are superusers, so neither needs authentication.  The disk
watermarks are ignored, so that indices can be allocated on a fuller disk."
  `(elasticsearch :image ,elasticsearch-image
                  :env ("discovery.type=single-node"
                        "cluster.routing.allocation.disk.threshold_enabled=false"
                        "ES_JAVA_OPTS=-Xms512m -Xmx512m"
                        ,@(if tls
                              ;; Relative to the config directory, the only one Elasticsearch may
                              ;; read them from.
                              '("xpack.security.enabled=true"
                                "xpack.security.authc.anonymous.roles=superuser"
                                "xpack.security.http.ssl.enabled=true"
                                "xpack.security.http.ssl.certificate=certs/elasticsearch.crt"
                                "xpack.security.http.ssl.key=certs/elasticsearch.key")
                            '("xpack.security.enabled=false")))
                  :ports (,elasticsearch-http-port)
                  ,@(when tls
                      `(:https (,elasticsearch-http-port)
                        :certs "/usr/share/elasticsearch/config/certs"))
                  :ready (http ,elasticsearch-http-port
                               "/_cluster/health?wait_for_status=yellow&timeout=1s")))

(defun elasticsearch-documents (index-pattern)
  "Return the sources of all documents in the indices matching INDEX-PATTERN.
Each is an alist with the field names as symbols, in no particular order."
  (let ((url (iit-service-url 'elasticsearch elasticsearch-http-port index-pattern)))
    ;; Make recently indexed documents visible to searches.
    (iit-http-request-string 'POST (concat url "/_refresh"))
    (mapcar (lambda (hit) (alist-get '_source hit))
            (alist-get 'hits (alist-get 'hits (iit-http-request 'GET (concat url "/_search?size=100")))))))

(defun elasticsearch-timestamp-seconds (timestamp)
  "Return the seconds since the epoch of the ElasticsearchWriter TIMESTAMP.
It has the form 2017-09-11T10:56:21.463+0200."
  (float-time (encode-time (iso8601-parse timestamp t))))

;;;;; Check results

(defconst perfdata-ca-file '(raw "DataDir + \"/certs/ca.crt\"")
  "The CA certificate of a node, which also signed the certificates of services.")

(defconst perfdata-objects-file
  '("conf.d/perfdata-objects.conf"
    (object Host "web.example.com"
            (check_command "dummy")
            (enable_active_checks nil))
    (object Service "s1"
            (host_name "web.example.com")
            (check_command "dummy")
            (enable_active_checks nil)
            (max_check_attempts 1)))
  "Config file with the objects `perfdata-process-check-result' is used for.
The service web.example.com!s1 goes into a hard state with its first check
result.")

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

(defun perfdata-otlp-test (tls)
  "Test that OTLPMetricsWriter sends perfdata and thresholds of check results.
With TLS, it connects with TLS and verifies the certificate of the backend."
  (let ((timestamp (truncate (float-time))))
    (iit-with-cluster ((master-1 :files (("conf.d/otlp.conf"
                                          (object OTLPMetricsWriter "otlp"
                                                  (host "victoriametrics")
                                                  (port ,victoriametrics-http-port)
                                                  (metrics_endpoint "/opentelemetry/v1/metrics")
                                                  (flush_interval 1)
                                                  (enable_send_thresholds t)
                                                  ,@(when tls
                                                      `((enable_tls t)
                                                        (tls_ca_file ,perfdata-ca-file)))))
                                         ,perfdata-objects-file))
                       ;; VictoriaMetrics would add the scope name and version as labels as well.
                       :services (,(victoriametrics-service
                                    :tls tls
                                    :args '("-opentelemetry.promoteScopeMetadata=false"))))
      (iit-expect-log 'master-1 (regexp-quote "'otlp' resumed."))
      (perfdata-process-check-result 'master-1 'Service "web.example.com!s1" timestamp)
      ;; VictoriaMetrics keeps the names of metrics and attributes, and adds the resource
      ;; attributes as labels to every series.
      (let ((masked '(service.instance.id service.version telemetry.sdk.version))
            (resource '((service.name . "Icinga 2")
                        (service.instance.id . "*")
                        (service.version . "*")
                        (service.namespace . "icinga")
                        (telemetry.sdk.language . "cpp")
                        (telemetry.sdk.name . "Icinga 2 OTel Integration")
                        (telemetry.sdk.version . "*")
                        (icinga2.host.name . "web.example.com")
                        (icinga2.service.name . "s1")
                        (icinga2.command.name . "dummy"))))
        (expect-perfdata-samples
         (mapcar (pcase-lambda (`(,name ,attributes ,value))
                   (list (victoriametrics--series-key
                          `((__name__ . ,name) ,@attributes ,@resource))
                         value))
                 '(("state_check.perfdata" ((perfdata_label . "load")) 1.5)
                   ("state_check.perfdata" ((perfdata_label . "rta time")) 0.5)
                   ("state_check.threshold" ((perfdata_label . "load") (threshold_type . "warning")) 2)
                   ("state_check.threshold" ((perfdata_label . "load") (threshold_type . "critical")) 3)
                   ("state_check.threshold" ((perfdata_label . "load") (threshold_type . "min")) 0)
                   ("state_check.threshold" ((perfdata_label . "load") (threshold_type . "max")) 10)))
         timestamp
         masked)))))

(ert-deftest perfdata-otlp-basic ()
  "Test that OTLPMetricsWriter sends perfdata and thresholds of check results."
  :tags '(:perfdata)
  (perfdata-otlp-test nil))

(ert-deftest perfdata-otlp-basic-tls ()
  "Test that OTLPMetricsWriter sends perfdata and thresholds of check results with TLS."
  :tags '(:perfdata)
  (perfdata-otlp-test t))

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
                                         ,perfdata-objects-file))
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
                                         ,perfdata-objects-file))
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

(defun influxdb-expected-samples (labels)
  "Return the samples InfluxdbWriter and Influxdb2Writer send for the check result.
They are those of `perfdata-process-check-result' with the default service
template, as VictoriaMetrics stores them: as MEASUREMENT_FIELD{TAGS...}.
LABELS are the labels VictoriaMetrics adds to every series, as a string like
\"db=icinga2,\", sorted into the tags."
  (append
   (mapcar (pcase-lambda (`(,metric ,field ,value))
             (list (format "dummy_%s{%shostname=web.example.com,metric=%s,service=s1}"
                           field labels metric)
                   value))
           '(("load" "value" 1.5)
             ("load" "warn" 2)
             ("load" "crit" 3)
             ("load" "min" 0)
             ("load" "max" 10)
             ;; Escaped as rta\ time in the tag value.
             ("rta time" "value" 0.5)))
   ;; Metadata is sent without the metric tag.
   (mapcar (pcase-lambda (`(,field ,value))
             (list (format "dummy_%s{%shostname=web.example.com,service=s1}" field labels)
                   value))
           '(("state" 1)
             ("current_attempt" 1)
             ("max_check_attempts" 1)
             ("state_type" 1)
             ;; Sent as true.
             ("reachable" 1)
             ("downtime_depth" 0)
             ("acknowledgement" 0)
             ("latency" nil)
             ("execution_time" nil)))))

(defun perfdata-influxdb-tls-config (tls)
  "Return the TLS attributes of an InfluxdbWriter or Influxdb2Writer if TLS."
  (when tls
    `((ssl_enable t)
      (ssl_ca_cert ,perfdata-ca-file))))

(defun perfdata-influxdb-test (tls)
  "Test that InfluxdbWriter sends perfdata and metadata of check results.
With TLS, it connects with TLS and verifies the certificate of the backend."
  (let ((timestamp (truncate (float-time))))
    (iit-with-cluster ((master-1 :files (("conf.d/influxdb.conf"
                                          (object InfluxdbWriter "influxdb"
                                                  (host "victoriametrics")
                                                  (port ,victoriametrics-http-port)
                                                  (database "icinga2")
                                                  (flush_interval 1s)
                                                  (enable_send_thresholds t)
                                                  (enable_send_metadata t)
                                                  ,@(perfdata-influxdb-tls-config tls)))
                                         ,perfdata-objects-file))
                       :services (,(victoriametrics-service :tls tls)))
      (iit-expect-log 'master-1 (regexp-quote "'influxdb' resumed."))
      (perfdata-process-check-result 'master-1 'Service "web.example.com!s1" timestamp)
      ;; VictoriaMetrics adds the database from the db query parameter as a label.
      (expect-perfdata-samples (influxdb-expected-samples "db=icinga2,") timestamp))))

(ert-deftest perfdata-influxdb-basic ()
  "Test that InfluxdbWriter sends perfdata and metadata of check results."
  :tags '(:perfdata)
  (perfdata-influxdb-test nil))

(ert-deftest perfdata-influxdb-basic-tls ()
  "Test that InfluxdbWriter sends perfdata and metadata of check results with TLS."
  :tags '(:perfdata)
  (perfdata-influxdb-test t))

(defun perfdata-influxdb2-test (tls)
  "Test that Influxdb2Writer sends perfdata and metadata of check results.
With TLS, it connects with TLS and verifies the certificate of the backend."
  (let ((timestamp (truncate (float-time))))
    (iit-with-cluster ((master-1 :files (("conf.d/influxdb2.conf"
                                          (object Influxdb2Writer "influxdb2"
                                                  (host "victoriametrics")
                                                  (port ,victoriametrics-http-port)
                                                  (organization "icinga")
                                                  (bucket "icinga2")
                                                  ;; VictoriaMetrics doesn't check it.
                                                  (auth_token "token")
                                                  (flush_interval 1s)
                                                  (enable_send_thresholds t)
                                                  (enable_send_metadata t)
                                                  ,@(perfdata-influxdb-tls-config tls)))
                                         ,perfdata-objects-file))
                       :services (,(victoriametrics-service :tls tls)))
      (iit-expect-log 'master-1 (regexp-quote "'influxdb2' resumed."))
      (perfdata-process-check-result 'master-1 'Service "web.example.com!s1" timestamp)
      ;; VictoriaMetrics ignores the org and bucket query parameters.
      (expect-perfdata-samples (influxdb-expected-samples "") timestamp))))

(ert-deftest perfdata-influxdb2-basic ()
  "Test that Influxdb2Writer sends perfdata and metadata of check results."
  :tags '(:perfdata)
  (perfdata-influxdb2-test nil))

(ert-deftest perfdata-influxdb2-basic-tls ()
  "Test that Influxdb2Writer sends perfdata and metadata of check results with TLS."
  :tags '(:perfdata)
  (perfdata-influxdb2-test t))

(defun perfdata-elasticsearch-test (tls)
  "Test that ElasticsearchWriter sends check result and state change events.
With TLS, it connects with TLS and verifies the certificate of the backend."
  (let ((timestamp (truncate (float-time))))
    (iit-with-cluster ((master-1 :files (("conf.d/elasticsearch.conf"
                                          (object ElasticsearchWriter "elasticsearch"
                                                  (host "elasticsearch")
                                                  (port ,elasticsearch-http-port)
                                                  (index "icinga2")
                                                  (flush_interval 1s)
                                                  (enable_send_perfdata t)
                                                  ,@(when tls
                                                      `((enable_tls t)
                                                        (ca_path ,perfdata-ca-file)))))
                                         ,perfdata-objects-file))
                       :services (,(elasticsearch-service tls)))
      (iit-expect-log 'master-1 (regexp-quote "'elasticsearch' resumed."))
      (perfdata-process-check-result 'master-1 'Service "web.example.com!s1" timestamp)
      (cl-flet ((types (documents)
                  (sort (mapcar (lambda (doc) (alist-get 'type doc)) documents) #'string<)))
        ;; The first check result of the service is a state change from OK to WARNING as well.
        ;; The index has the current date as suffix.
        (let ((documents (iit-wait-until
                          "the events to arrive in Elasticsearch"
                          (lambda ()
                            (let ((documents (elasticsearch-documents "icinga2-*")))
                              (and (= (length documents) 2) documents))))))
          (should (equal (types documents)
                         '("icinga2.event.checkresult" "icinga2.event.statechange")))
          (let* ((document (cl-find "icinga2.event.checkresult" documents
                                    :key (lambda (doc) (alist-get 'type doc)) :test #'equal))
                 ;; Fields with a value of `any' are only checked for presence.
                 (expected
                  '((type . "icinga2.event.checkresult")
                    (@timestamp . timestamp)
                    (timestamp . timestamp)
                    (host . "web.example.com")
                    (service . "s1")
                    (check_command . "dummy")
                    (state . 1)
                    (last_state . any)
                    (last_hard_state . any)
                    (state_type . 1)
                    (current_check_attempt . 1)
                    (max_check_attempts . 1)
                    (reachable . t)
                    (check_result.output . "WARNING - load is high")
                    (check_result.check_source . any)
                    ;; The process-check-result action only derives the state from the exit
                    ;; status, it doesn't set the exit status of the check result.
                    (check_result.exit_status . 0)
                    (check_result.command . any)
                    (check_result.state . 1)
                    (check_result.vars_before . any)
                    (check_result.vars_after . any)
                    (check_result.execution_start . timestamp)
                    (check_result.execution_end . timestamp)
                    (check_result.schedule_start . any)
                    (check_result.schedule_end . any)
                    (check_result.latency . any)
                    (check_result.execution_time . any)
                    ;; Dots and spaces in labels are replaced, as dots would nest fields.
                    (check_result.perfdata.load.value . 1.5)
                    (check_result.perfdata.load.warn . 2)
                    (check_result.perfdata.load.crit . 3)
                    (check_result.perfdata.load.min . 0)
                    (check_result.perfdata.load.max . 10)
                    (check_result.perfdata.rta_time.value . 0.5))))
            (should (equal (sort (mapcar #'car document) #'string<)
                           (sort (mapcar #'car expected) #'string<)))
            ;; Compare all fields at once, so that a failure shows every mismatch.
            (cl-flet ((checked (values)
                        (cl-loop for (field . value) in values
                                 unless (eq (alist-get field expected) 'any)
                                 collect (cons field value))))
              (should (equal (checked
                              (mapcar (pcase-lambda (`(,field . ,value))
                                        (cons field
                                              (if (eq (alist-get field expected) 'timestamp)
                                                  (elasticsearch-timestamp-seconds value)
                                                value)))
                                      (cl-sort (copy-sequence document) #'string< :key #'car)))
                             (checked
                              (mapcar (pcase-lambda (`(,field . ,value))
                                        (cons field (if (eq value 'timestamp) (float timestamp) value)))
                                      (cl-sort (copy-sequence expected) #'string< :key #'car))))))))))))

(ert-deftest perfdata-elasticsearch-basic ()
  "Test that ElasticsearchWriter sends check result and state change events."
  :tags '(:perfdata)
  (perfdata-elasticsearch-test nil))

(ert-deftest perfdata-elasticsearch-basic-tls ()
  "Test that ElasticsearchWriter sends check result and state change events with TLS."
  :tags '(:perfdata)
  (perfdata-elasticsearch-test t))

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
  (should (equal (victoriametrics-parse-export "\
{\"metric\":{\"__name__\":\"c\",\"service.version\":\"2.15.0\",\"host\":\"h\"},\"values\":[3],\"timestamps\":[5000]}
"
                                               '(service.version))
                 '(("c{host=h,service.version=*}" 3.0 5))))
  (should (null (victoriametrics-parse-export ""))))

(ert-deftest elasticsearch-timestamp-seconds ()
  :tags '(:self-test)
  (should (= (elasticsearch-timestamp-seconds "2026-12-08T10:00:05.0+0000") 1796724005))
  (should (= (elasticsearch-timestamp-seconds "2026-12-08T11:00:05.0+0100") 1796724005))
  (should (= (elasticsearch-timestamp-seconds "2026-12-08T10:00:05.463+0000") 1796724005.463)))

(provide 'iit-perfdata)
;;; iit-perfdata.el ends here
