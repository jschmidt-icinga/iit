;;; iit-cluster.el --- Integration tests for Icinga 2 clusters -*- lexical-binding: t -*-

;; SPDX-FileCopyrightText: 2026 Icinga GmbH <https://icinga.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests that run against real Icinga 2 clusters in podman containers, see iit-lib.el.  They are
;; tagged :cluster.

;;; Code:

(require 'ert)
(require 'iit-lib)

(setq remote-file-name-inhibit-cache t)

;;;; Helpers

(defun api-object-path (type name)
  "Return the API path of the object of TYPE (e.g. `host') with NAME.
For services, NAME is the full name \"HOST!SERVICE\"."
  (format "v1/objects/%ss/%s" type (url-hexify-string name)))

(defun api-create-object (type name &optional node attrs)
  "Create an object of TYPE (e.g. `host') with NAME through the API of NODE.
ATTRS is an alist of additional attributes."
  (let ((response (iit-api-request 'PUT node (api-object-path type name)
                                   `((attrs . ((check_command . "dummy") ,@attrs))))))
    (should (equal (caar response) 'results))
    (should (equal (alist-get 'code (cadar response)) 200))))

(defun api-delete-object (type name &optional node)
  "Delete the object of TYPE (e.g. `host') with NAME through the API of NODE."
  (let ((response (iit-api-request 'DELETE node (api-object-path type name)
                                   '((cascade . t)))))
    (should (equal (caar response) 'results))
    (should (equal (alist-get 'code (cadar response)) 200))))

(defun api-modify-object (type name attrs &optional node)
  "Set ATTRS, an alist, on the object of TYPE with NAME through the API of NODE."
  (let ((response (iit-api-request 'POST node (api-object-path type name)
                                   `((attrs . ,attrs)))))
    (should (equal (caar response) 'results))
    (should (equal (alist-get 'code (cadar response)) 200))))

(defun api-object-attr (type name attr &optional node)
  "Return the value of ATTR (a symbol) of the object of TYPE with NAME.
The value is the one in the memory of NODE."
  (let ((response (iit-api-request 'GET node (format "%s?attrs=%s" (api-object-path type name)
                                                     attr))))
    (alist-get attr (alist-get 'attrs (car (alist-get 'results response))))))

(defun api-object-exists-p (type name &optional node)
  "Return non-nil if the object of TYPE with NAME exists in the memory of NODE."
  (let ((response (iit-api-request 'GET node (api-object-path type name))))
    (alist-get 'results response)))

(defun api-objects-dir (type node)
  "Return the TRAMP name of the directory with API-created TYPE objects of NODE."
  (let* ((api-path (iit-node-file node "/var/lib/icinga2/api/packages/_api/"))
         (active-stage (with-temp-buffer
                         (insert-file-contents-literally
                          (expand-file-name "active-stage" api-path))
                         (string-trim (buffer-string)))))
    (expand-file-name (format "conf.d/%ss/" type) (expand-file-name active-stage api-path))))

(defun api-create-host (name &optional node attrs)
  "Create a host with NAME and the additional ATTRS through the API of NODE."
  (api-create-object 'host name node attrs))

(defun api-delete-host (name &optional node)
  "Delete the host with NAME through the API of NODE."
  (api-delete-object 'host name node))

(defun api-modify-host (name attrs &optional node)
  "Set ATTRS, an alist, on the host with NAME through the API of NODE."
  (api-modify-object 'host name attrs node))

(defun api-host-attr (name attr &optional node)
  "Return the value of ATTR (a symbol) of the host with NAME in the memory of NODE."
  (api-object-attr 'host name attr node))

(defun api-host-exists-p (name &optional node)
  "Return non-nil if the host with NAME exists in the memory of NODE."
  (api-object-exists-p 'host name node))

(defun api-hosts-dir (node)
  "Return the TRAMP name of the directory with the API-created hosts of NODE."
  (api-objects-dir 'host node))

(defun api-create-service (host name &optional node)
  "Create a service with NAME on HOST through the API of NODE."
  (api-create-object 'service (concat host "!" name) node))

(defun api-delete-service (host name &optional node)
  "Delete the service with NAME on HOST through the API of NODE."
  (api-delete-object 'service (concat host "!" name) node))

(defun api-service-exists-p (host name &optional node)
  "Return non-nil if the service with NAME on HOST exists in the memory of NODE."
  (api-object-exists-p 'service (concat host "!" name) node))

(defun api-services-dir (node)
  "Return the TRAMP name of the directory with the API-created services of NODE."
  (api-objects-dir 'service node))

(defun load-config (hosts services)
  "Return config statements for HOSTS hosts with SERVICES services each.
They do nothing but make loading the config, and thus a reload, take longer."
  (let (forms)
    (dotimes (h hosts)
      (let ((host (format "load-host-%d" h)))
        (push `(object Host ,host (check_command "dummy") (enable_active_checks nil)) forms)
        (dotimes (s services)
          (push `(object Service ,(format "load-service-%d" s)
                         (host_name ,host) (check_command "dummy") (enable_active_checks nil))
                forms))))
    (nreverse forms)))

(defun zone-host-files (zone count)
  "Return :files entries for zones.d/ZONE with COUNT hosts, one file per host."
  (let (files)
    (dotimes (i count)
      (let ((host (format "zone-host-%d" i)))
        (push `(,(format "zones.d/%s/hosts/%s.conf" zone host)
                (object Host ,host (check_command "dummy") (enable_active_checks nil)))
              files)))
    (nreverse files)))

(defun api-process-host-check-result (name output &optional node)
  "Submit a check result with OUTPUT for the host NAME via the API of NODE."
  (let ((response (iit-api-request 'POST node "v1/actions/process-check-result"
                                   `((type . "Host")
                                     (filter . ,(format "host.name==%S" name))
                                     (exit_status . 0)
                                     (plugin_output . ,output)))))
    (should (equal (alist-get 'code (car (alist-get 'results response))) 200))))

(defun api-object-count (type node)
  "Return the number of objects of TYPE (e.g. `host') in the memory of NODE."
  (length (alist-get 'results (iit-api-request 'GET node (format "v1/objects/%ss?attrs=name"
                                                                type)))))

(defconst notice-main-log-file
  '("features-enabled/mainlog.conf"
    (object FileLogger "main-log"
            (severity "notice")
            (path (raw "LogDir + \"/icinga2.log\""))))
  "A :files entry for a main log with severity notice.
Use it instead of the `mainlog' feature to see when messages are relayed or
received.  Within a single log, the order of the lines is the order they were
logged in.")

;; A node syncs the config of each zone it has a config directory for to every peer that
;; connects, synchronously and before it replays its log to the peer, and logs a line per
;; zone.  With `sync-delay-zones' and `sync-delay-throttle' on a node, it takes a while to
;; get to the replay after a peer has connected, while it already processes the peer's
;; messages.  Sending messages doesn't slow the sync down, as it only queues them.
;;
;; All nodes need the zones, so that none of them gets config for zones it doesn't know,
;; and the same config files, so that none of them takes the config of a peer and reloads.
;; While the throttled node is blocked, everything else it logs with severity information
;; or higher waits as well, a few seconds at most.

(defconst sync-delay-zone-count 1500
  "Number of global zones that `sync-delay-zones' creates.")

(defun sync-delay-zones ()
  "Return the names of the global zones that slow down the config sync."
  (let (zones)
    (dotimes (i sync-delay-zone-count)
      (push (format "sync-delay-%d" i) zones))
    (nreverse zones)))

(defun sync-delay-zone-files ()
  "Return :files entries with a config file for each of `sync-delay-zones'."
  (mapcar (lambda (zone)
            `(,(format "zones.d/%s/sync-delay.conf" zone)
              "// Only here to slow down the config sync, see `sync-delay-zones'."))
          (sync-delay-zones)))

(defconst sync-delay-throttle '("Syncing configuration files for global zone 'sync-delay-" 0.02)
  "The :log-throttle that makes a node with `sync-delay-zones' sync slowly.
After the first few hundred zones, which fill the buffers, every zone takes
this long.")

(defun api-endpoint-log-position (node endpoint kind)
  "Return the KIND log position that NODE has for ENDPOINT, 0 if it has none.
KIND is `local', how far ENDPOINT has acknowledged NODE's replay log, or
`remote', the timestamp of the newest logged message NODE got from ENDPOINT."
  (or (api-object-attr 'endpoint (format "%s" endpoint)
                       (intern (format "%s_log_position" kind)) node)
      0))

(defun check-log-position-acknowledged (node peer)
  "Check that NODE's local log position for PEER isn't ahead of what PEER got.
PEER only ever acknowledges the newest message it got from NODE, so NODE's
local log position for PEER must not be ahead of PEER's remote log position for
NODE.  Only holds if PEER sends NODE no messages that NODE relays, see
`cluster-replay-log-position-during-sync'."
  ;; The remote log position never decreases, so reading it last can't make the check fail.
  (let* ((local (api-endpoint-log-position node peer 'local))
         (remote (api-endpoint-log-position peer node 'remote)))
    (should (<= local remote))))

(defun config-update-sizes (node zone)
  "Return the sizes of the config updates for ZONE that NODE applied.
Only updates since NODE's log mark count.  The sizes are in bytes, oldest
update first."
  (let ((log (iit-node-log node))
        (regexp (concat "Applying configuration file update for path '[^']*/"
                        (regexp-quote zone) "' (\\([0-9]+\\) Bytes)"))
        (start 0)
        sizes)
    (while (string-match regexp log start)
      (push (string-to-number (match-string 1 log)) sizes)
      (setq start (match-end 0)))
    (nreverse sizes)))

;;;; Cluster tests

(ert-deftest cluster-object-creation-consistent-delete ()
  "Test that objects deleted while the other master is offline stay deleted.

Objects created through the API are deleted on one master while the other one
is down.  When the other master comes back, it still has the objects and syncs
them back.  This used to recreate the deleted objects, leaving the cluster
inconsistent (Icinga/icinga2#10022, fixed by Icinga/icinga2#10830).  Now the
first master remembers the deletions, also across a restart, and ignores those
updates.  Finally, the test checks that objects with the same names can still
be created again and are synced to both masters."
  :tags '(:cluster)
  (iit-with-cluster ((master-1 :zone "master")
                       (master-2 :zone "master"))
    (let ((num-objects 100))
      (cl-labels ((host-name (i)
                    (format "test-host-%d" i))
                  (last-host ()
                    (host-name (1- num-objects)))
                  (check-host-files (node exist)
                    (let ((dir (api-hosts-dir node)))
                      (dotimes (i num-objects)
                        (let ((file (expand-file-name (concat (host-name i) ".conf") dir)))
                          (if exist
                              (should (file-exists-p file))
                            (should-not (file-exists-p file))))))))
        ;; Both masters have been started by `iit-with-cluster' at this point.
        (dotimes (_ 2)
          (iit-log-mark)

          ;; We create a number of host objects and check if they get synced to both masters
          ;; properly.
          (dotimes (i num-objects)
            (api-create-host (host-name i) 'master-1))
          (dolist (node '(master-1 master-2))
            (iit-expect-log node (regexp-quote
                                    (format "Created and activated object '%s'" (last-host)))))
          (check-host-files 'master-1 t)
          (check-host-files 'master-2 t)

          ;; We now shut down master-2 so it doesn't get any updates of what is happening in the
          ;; cluster for a while.
          (iit-node-stop 'master-2)

          ;; With master-2 now unaware of what's going on, we delete the objects again via the API
          ;; and check that that has been properly executed.
          (dotimes (i num-objects)
            (api-delete-host (host-name i) 'master-1))
          (iit-expect-log 'master-1 (regexp-quote
                                       (format "Deleted object '%s' of type 'Host'" (last-host))))
          (check-host-files 'master-1 nil)

          ;; Now restart master-1 to ensure that the mechanism correctly persists the data across
          ;; restarts. This also sets master-1's log mark.
          (iit-node-restart 'master-1)

          ;; Now we start master-2 again, which will try to sync back some or all of the files.
          (iit-node-start 'master-2)
          (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))
          (iit-expect-log 'master-2 (regexp-quote
                                       "Finished syncing runtime objects to endpoint 'master-1'."))

          ;; Check that the objects have not been recreated.
          (check-host-files 'master-1 nil)
          (check-host-files 'master-2 nil)

          ;; Make sure that master-1 has correctly thwarted the attempt to restore the old objects.
          (dotimes (i num-objects)
            (iit-expect-log 'master-1 (regexp-quote
                                         (format "Ignoring config update for deleted object '%s'"
                                                 (host-name i))))))

        ;; Now we stop master-1 to recreate the hosts properly on master-2.
        (iit-node-stop 'master-1)

        ;; We create a new set of objects on master-2 while master-1 is down.
        (iit-log-mark 'master-2)
        (dotimes (i num-objects)
          (api-create-host (host-name i) 'master-2))
        (iit-expect-log 'master-2 (regexp-quote
                                     (format "Created and activated object '%s'" (last-host))))
        (check-host-files 'master-2 t)

        ;; Then we start master-1 again and check if the objects get synced back successfully.
        (iit-node-start 'master-1)
        (iit-expect-log 'master-2 (regexp-quote "Finished syncing endpoint 'master-1'"))
        (iit-expect-log 'master-1 (regexp-quote
                                     "Finished syncing runtime objects to endpoint 'master-2'."))

        ;; Now for the final test we check if the objects have been recreated.
        (check-host-files 'master-1 t)
        (check-host-files 'master-2 t)))))

(ert-deftest cluster-object-delete-during-reload ()
  "Test that objects deleted on one master while the other one reloads stay deleted.

While a node reloads, its old worker keeps applying config updates from the
cluster, but the new worker has already read its config and doesn't see them.
Objects deleted in that window used to live on in the memory of the new worker
without a config file (\"ghost objects\", case A of Icinga/icinga2#11181)."
  :tags '(:cluster)
  (iit-with-cluster ((master-1 :zone "master")
                     ;; The large config makes master-2 take long enough to reload that many
                     ;; deletions happen during the reload.
                     (master-2 :zone "master"
                               :files (("conf.d/load.conf" ,@(load-config 5000 5)))))
    (let ((num-objects 300)
          (num-deleted 0))
      (cl-labels ((host-name (i)
                    (format "test-host-%d" i))
                  (last-host ()
                    (host-name (1- num-objects)))
                  (check-hosts (node)
                    ;; Hosts below num-deleted must be gone, all others must still exist, both
                    ;; in memory and as config files.
                    (let ((dir (api-hosts-dir node)))
                      (dotimes (i num-objects)
                        (let ((exists-p (api-host-exists-p (host-name i) node))
                              (file (expand-file-name (concat (host-name i) ".conf") dir)))
                          (if (< i num-deleted)
                              (progn
                                (should-not exists-p)
                                (should-not (file-exists-p file)))
                            (should exists-p)
                            (should (file-exists-p file))))))))
        ;; We create a number of host objects on master-1 and wait until both masters have them.
        (iit-log-mark)
        (dotimes (i num-objects)
          (api-create-host (host-name i) 'master-1))
        (dolist (node '(master-1 master-2))
          (iit-expect-log node (regexp-quote
                                (format "Created and activated object '%s'" (last-host)))))
        (check-hosts 'master-1)
        (check-hosts 'master-2)

        ;; Now we make master-2 reload and keep deleting hosts on master-1 until master-2's new
        ;; worker has taken over.  Some of these deletions are applied by master-2's old worker
        ;; after the new worker has already read its config.
        (iit-log-mark 'master-1)
        (iit-node-reload 'master-2)
        (while (not (iit-node-reloaded-p 'master-2))
          ;; If this fails, master-2 took longer to reload than expected.
          (should (< num-deleted num-objects))
          (api-delete-host (host-name num-deleted) 'master-1)
          (setq num-deleted (1+ num-deleted))
          (sleep-for 0.05))
        (message "Deleted %d hosts while master-2 was reloading" num-deleted)

        ;; If this fails, master-2 reloaded too fast for the test to be meaningful.
        (should (>= num-deleted (min (/ num-objects 20) 20)))

        ;; Deletions that master-2's old worker didn't get anymore reach the new worker through
        ;; the replay log after reconnecting.
        (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))
        (iit-expect-log 'master-2 (regexp-quote
                                   "Finished syncing runtime objects to endpoint 'master-1'."))
        (iit-expect-log 'master-2 (regexp-quote
                                   (format "Deleted object '%s' of type 'Host'"
                                           (host-name (1- num-deleted)))))

        ;; Check that the deleted hosts are gone and all others still exist on both masters.
        (check-hosts 'master-1)
        (check-hosts 'master-2)))))

(ert-deftest cluster-object-create-and-delete-during-reload ()
  "Test that objects created and deleted while a master reloads leave no files behind.

While a node reloads, its old worker keeps applying config updates from the
cluster, but the new worker has already read its config and doesn't see them.
An object created in that window gets a config file but doesn't exist in the
memory of the new worker.  When the new worker then gets the deletion, there is
no object to delete, so the file used to stay behind.  The deleted object then
came back at the next reload (case B of Icinga/icinga2#11181).  If it was a
service whose host was deleted, the next reload failed validation instead
\(case C)."
  :tags '(:cluster)
  (iit-with-cluster ((master-1 :zone "master")
                     ;; The large config makes master-2 take long enough to reload that many
                     ;; services are created and deleted during the reload.
                     (master-2 :zone "master"
                               :files (("conf.d/load.conf" ,@(load-config 5000 30)))))
    (let ((num-hosts 300)
          ;; Each service is deleted this many iterations of the loop below after it was created,
          ;; which is about one to two seconds.
          (delete-lag 20)
          (num-created 0)
          (num-deleted 0))
      (cl-labels ((host-name (i)
                    (format "test-host-%d" i))
                  (last-host ()
                    (host-name (1- num-hosts)))
                  (delete-next-service ()
                    (api-delete-service (host-name num-deleted) "test-service" 'master-1)
                    (setq num-deleted (1+ num-deleted)))
                  (check-no-test-objects (node)
                    ;; Neither the hosts nor their services may exist, in memory or as config files.
                    (dotimes (i num-hosts)
                      (should-not (api-host-exists-p (host-name i) node))
                      (should-not (api-service-exists-p (host-name i) "test-service" node)))
                    (should-not (directory-files (api-hosts-dir node) nil "^test-host-"))
                    (should-not (directory-files (api-services-dir node) nil "^test-host-"))))
        ;; We create a number of host objects on master-1 and wait until both masters have them.
        (iit-log-mark)
        (dotimes (i num-hosts)
          (api-create-host (host-name i) 'master-1))
        (dolist (node '(master-1 master-2))
          (iit-expect-log node (regexp-quote
                                (format "Created and activated object '%s'" (last-host)))))

        ;; Now we make master-2 reload and, until master-2's new worker has taken over, keep
        ;; creating a service on master-1 and deleting it again a little later.  Some services are
        ;; created by master-2's old worker after the new worker has already read its config, and
        ;; then deleted on the new worker.
        (iit-node-reload 'master-2)
        (while (not (iit-node-reloaded-p 'master-2))
          ;; If this fails, master-2 took longer to reload than expected.
          (should (< num-created num-hosts))
          (api-create-service (host-name num-created) "test-service" 'master-1)
          (setq num-created (1+ num-created))
          (when (>= num-created delete-lag)
            (delete-next-service))
          ;; (sleep-for 0.05)
          )
        (message "Created %d services while master-2 was reloading" num-created)

        ;; If this fails, master-2 reloaded too fast for the test to be meaningful.
        (should (>= (- num-created delete-lag)
                    (min (/ num-hosts 20) 20)))

        ;; Once master-2 has reconnected, we delete the remaining services, and then all hosts.
        (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))
        (iit-expect-log 'master-2 (regexp-quote
                                   "Finished syncing runtime objects to endpoint 'master-1'."))
        (while (< num-deleted num-created)
          (delete-next-service))
        (iit-log-mark)
        (dotimes (i num-hosts)
          (api-delete-host (host-name i) 'master-1))
        (dolist (node '(master-1 master-2))
          (iit-expect-log node (regexp-quote
                                (format "Deleted object '%s' of type 'Host'" (last-host)))))

        ;; Check that none of the hosts and services are left on either master.  Leftover service
        ;; files are what makes them come back (case B) or break the config (case C).
        (check-no-test-objects 'master-1)
        (check-no-test-objects 'master-2)

        ;; Finally, master-2 must still be able to reload, and no deleted objects may come back.
        (iit-node-reload 'master-2)
        (iit-expect-log 'master-2 iit-ready-regexp)
        (check-no-test-objects 'master-2)))))

(ert-deftest cluster-object-modify-during-reload ()
  "Test that objects created and modified while a master reloads keep the changes.

While a node reloads, its old worker keeps applying config updates from the
cluster, but the new worker has already read its config and doesn't see them.
An object created in that window doesn't exist in the memory of the new worker.
When the new worker then gets an update for it, it creates the object from its
config, but used to discard the modified attributes that came with the update.
The object then kept its initial attributes, even after the next reload (case E
of Icinga/icinga2#11181)."
  :tags '(:cluster)
  (iit-with-cluster ((master-1 :zone "master")
                     ;; The large config makes master-2 take long enough to reload that many hosts
                     ;; are created and modified during the reload.
                     (master-2 :zone "master"
                               :files (("conf.d/load.conf" ,@(load-config 5000 30)))))
    (let ((num-hosts 300)
          ;; Each host is modified this many iterations of the loop below after it was created,
          ;; which is about one to two seconds.
          (modify-lag 20)
          (num-created 0)
          (num-modified 0))
      (cl-labels ((host-name (i)
                    (format "test-host-%d" i))
                  (display-name (i)
                    (format "Modified test host %d" i))
                  (modify-next-host ()
                    (api-modify-host (host-name num-modified)
                                     `((display_name . ,(display-name num-modified)))
                                     'master-1)
                    (setq num-modified (1+ num-modified)))
                  (check-hosts (node)
                    ;; All hosts that were created must have the modified display name.
                    (dotimes (i num-created)
                      (should (equal (api-host-attr (host-name i) 'display_name node)
                                     (display-name i))))))
        ;; We make master-2 reload and, until master-2's new worker has taken over, keep creating a
        ;; host on master-1 and modifying it a little later.  Some hosts are created by master-2's
        ;; old worker after the new worker has already read its config, and then modified on the
        ;; new worker.
        (iit-node-reload 'master-2)
        (while (not (iit-node-reloaded-p 'master-2))
          ;; If this fails, master-2 took longer to reload than expected.
          (should (< num-created num-hosts))
          (api-create-host (host-name num-created) 'master-1)
          (setq num-created (1+ num-created))
          (when (>= num-created modify-lag)
            (modify-next-host))
          (sleep-for 0.05))
        (message "Created %d hosts while master-2 was reloading" num-created)

        ;; If this fails, master-2 reloaded too fast for the test to be meaningful.
        (should (>= (- num-created modify-lag)
                    (min (/ num-hosts 20) 20)))

        ;; Once master-2 has reconnected, we modify the remaining hosts.
        (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))
        (iit-expect-log 'master-2 (regexp-quote
                                   "Finished syncing runtime objects to endpoint 'master-1'."))
        (while (< num-modified num-created)
          (modify-next-host))

        ;; Cluster messages are processed in order, so once master-2 has a host created after
        ;; all modifications, it has processed the modifications as well.
        (iit-log-mark 'master-2)
        (api-create-host "sync-marker" 'master-1)
        (iit-expect-log 'master-2 (regexp-quote "Created and activated object 'sync-marker'"))

        ;; Check that the modifications have been applied on both masters.
        (check-hosts 'master-1)
        (check-hosts 'master-2)

        ;; The modified attributes must survive the next reload of master-2 as well.
        (iit-node-reload 'master-2)
        (iit-expect-log 'master-2 iit-ready-regexp)
        (check-hosts 'master-2)))))

(ert-deftest cluster-config-sync-during-activation ()
  "Test that a master never syncs a partially copied zone config to a satellite.

When a master has validated a zone config it received from the config master,
it replaces its production zones directory with the new config file by file.
Satellites that connect in the meantime get the config from that directory,
which used to be read without waiting for the copy to finish.  So they got an
incomplete config, but with the new timestamp, which is copied first.  They
activated it, and then ignored the complete config with the same timestamp until
the config changed again (Icinga/icinga2#11175)."
  :tags '(:cluster)
  ;; master-2 copies the zone config file by file and logs every file.  Throttling that log
  ;; makes the copy take long enough for the satellite to start and connect: about 15 s, as the
  ;; first few hundred files are copied without waiting.
  (let ((num-hosts 1000))
    (iit-with-cluster ((master-1 :zone "master"
                                 :files ,(zone-host-files "satellite" num-hosts))
                       (master-2 :zone "master"
                                 :log-throttle ("Copying file '" 0.01))
                       (satellite :parent "master")
                       :start nil)
      ;; master-2 gets the zone config from master-1, validates it and copies it into its
      ;; production zones directory.
      (iit-node-start 'master-1 'master-2)
      (iit-expect-log 'master-2 (regexp-quote
                                 "from endpoint 'master-1' are different to production"))

      ;; The satellite must not get the zone config from master-1, which always sends a complete
      ;; one.  If that one came first, the satellite would ignore the incomplete one from master-2,
      ;; which has the same timestamp.
      (iit-node-stop 'master-1)

      ;; The satellite is started once master-2 has started copying, so that it connects while
      ;; master-2's production zones directory is incomplete.
      (iit-expect-log 'master-2 "Config validation for stage '[^']*' was OK, replacing into")
      (iit-node-start 'satellite)
      (iit-expect-log 'satellite "Received configuration updates ([0-9]+) from endpoint 'master-2'")

      ;; Once master-2's new worker has taken over, the old one has written its complete log.
      (iit-expect-log 'master-2 iit-ready-regexp 2)

      ;; If this fails, the satellite connected too late (or too early) for the test to be
      ;; meaningful: master-2 must still have copied many files after it started to sync the
      ;; satellite.  A longer delay per file in :log-throttle makes the copy take longer.
      (with-temp-buffer
        (insert (iit-node-log 'master-2))
        (goto-char (point-min))
        (should (search-forward "Sending config updates for endpoint 'satellite'" nil t))
        (let ((copied-before (how-many (regexp-quote "Copying file '") (point-min) (point)))
              (copied-after (how-many (regexp-quote "Copying file '") (point) (point-max))))
          (message "master-2 copied %d files before and %d after it started to sync the satellite"
                   copied-before copied-after)
          (should (> copied-before 0))
          (should (> copied-after (/ num-hosts 10)))))

      ;; The satellite must have got the same config as master-2.
      (should (equal (car (config-update-sizes 'satellite "satellite"))
                     (car (config-update-sizes 'master-2 "satellite"))))

      ;; The satellite reloads with the config it got and then gets the complete config again from
      ;; master-2, which it considers equal.  It must have all hosts then.
      (iit-expect-log 'satellite iit-ready-regexp 2)
      (iit-expect-log 'satellite (regexp-quote "from endpoint 'master-2' are equal to production"))
      (should (= (api-object-count 'host 'satellite) num-hosts)))))

;;;; Replay log tests

(ert-deftest cluster-replay-log-position-during-sync ()
  "Test that relaying during the sync of a peer doesn't make its replay skip messages.

When a node relays a message, it advances the log position of the endpoints it
skips, like the one it got the message from, as they don't need it.  A peer that
has just connected is synced first and gets the replay log only afterwards,
starting at its log position.  Messages from the peer that were relayed during
the sync used to move its log position past everything it still needed, so the
replay skipped those messages."
  :tags '(:cluster)
  ;; master-1's log shows when it relays the check result from master-2.  master-1 doesn't run
  ;; checks, so all check results it relays come from master-2.  master-1 syncs slowly, see
  ;; `sync-delay-zones'.
  (iit-with-cluster ((master-1 :zone "master" :features (api)
                               :files (,notice-main-log-file ,@(sync-delay-zone-files))
                               :log-throttle ,sync-delay-throttle)
                     (master-2 :zone "master" :files ,(sync-delay-zone-files))
                     :global-zones ,(sync-delay-zones))
    ;; master-1 logs requests with severity information, which would wait for the sync.
    (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))

    (iit-log-mark)
    (api-create-host "test-host-deleted" 'master-1)
    (api-create-host "test-host-checked" 'master-1)
    (iit-expect-log 'master-2 (regexp-quote "Created and activated object 'test-host-checked'"))

    ;; master-1 gets a deletion in its replay log for master-2.
    (iit-node-stop 'master-2)
    (api-delete-host "test-host-deleted" 'master-1)
    (iit-node-stop 'master-1)

    ;; master-2 gets a check result in its replay log for master-1.  It replays the check result
    ;; once it has synced master-1, which is quick.  So master-1 relays the check result,
    ;; skipping master-2, while it's still syncing master-2.
    (iit-node-start 'master-2)
    (api-process-host-check-result "test-host-checked" "check result during sync" 'master-2)

    (iit-node-start 'master-1)
    (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))

    ;; If this fails, master-1 got the check result too late for the test to be meaningful.
    (let* ((log (iit-node-log 'master-1))
           (relayed (string-search "Relaying 'event::CheckResult' message" log))
           (replay (string-search "Sending replay log for endpoint 'master-2'" log)))
      (should relayed)
      (should replay)
      (should (< relayed replay)))

    ;; Cluster messages are processed in order, so once master-2 has a host created after the
    ;; sync, it has processed the replay log as well.
    (api-create-host "sync-marker" 'master-1)
    (iit-expect-log 'master-2 (regexp-quote "Created and activated object 'sync-marker'"))

    ;; The deletion must have reached master-2 through the replay log.
    (should-not (api-host-exists-p "test-host-deleted" 'master-2))
    (should-not (file-exists-p (expand-file-name "test-host-deleted.conf"
                                                 (api-hosts-dir 'master-2))))
    (should (api-host-exists-p "test-host-checked" 'master-2))))

(ert-deftest cluster-replay-log-position-advances ()
  "Test that log positions follow the messages that were actually received.

A node only replays messages after its local log position for a peer, which the
peer advances by acknowledging the newest message it got.  This tests that the
position advances during normal operation and through a replay, but never past
what the peer got.  While replaying its log, a node used to send the peer its
own replay progress as the acknowledgement for the peer's log, so the peer's
position jumped to the current time."
  :tags '(:cluster)
  ;; Only master-1 sends logged messages: check results for a host master-2 doesn't know.  master-2
  ;; ignores them, so it doesn't relay them, which would move its log positions as well.  Neither
  ;; master runs checks.
  (iit-with-cluster ((master-1 :zone "master" :features (api mainlog)
                               :files (("conf.d/local-hosts.conf"
                                        (object Host "master-1-only" (check_command "dummy")
                                                (enable_active_checks nil)))))
                     (master-2 :zone "master" :features (api mainlog)))
    (cl-labels ((send-check-results (count)
                  ;; Return a time before the last check result was sent.
                  (let (time)
                    (dotimes (i count)
                      (setq time (float-time))
                      (api-process-host-check-result "master-1-only" (format "check result %d" i)
                                                     'master-1))
                    time))
                (wait-for-position (node endpoint kind time)
                  (iit-wait-until (format "%s's %s log position for %s to reach %s"
                                          node kind endpoint time)
                                  (lambda ()
                                    (>= (api-endpoint-log-position node endpoint kind) time))))
                (check-positions ()
                  (check-log-position-acknowledged 'master-1 'master-2)
                  (check-log-position-acknowledged 'master-2 'master-1)))
      ;; While both masters are connected, master-2 gets the check results directly and
      ;; acknowledges them.
      (let ((time (send-check-results 5)))
        (wait-for-position 'master-2 'master-1 'remote time)
        (wait-for-position 'master-1 'master-2 'local time))
      (check-positions)

      ;; While master-2 is down, master-1 logs the check results for it.  It replays them once
      ;; master-2 is back, and master-2 acknowledges them.  The replay used to send a log position
      ;; only when the replayed messages were more than 10 s after the start of the replay.
      (iit-node-stop 'master-2)
      (let ((time (send-check-results 5)))
        (sleep-for 15)
        (iit-log-mark 'master-1)
        (iit-node-start 'master-2)
        (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))
        (iit-expect-log 'master-2 (regexp-quote "Finished syncing endpoint 'master-1'"))
        (should (string-match-p "Replayed [1-9][0-9]* messages" (iit-node-log 'master-1)))
        (wait-for-position 'master-2 'master-1 'remote time)
        (wait-for-position 'master-1 'master-2 'local time))
      (check-positions)

      ;; master-2 has acknowledged everything master-1 logged for it, so a reconnect replays
      ;; nothing.  Replaying no messages is logged with severity notice only.
      (wait-for-position 'master-1 'master-2 'local
                         (api-endpoint-log-position 'master-2 'master-1 'remote))
      (iit-node-stop 'master-2)
      (iit-log-mark 'master-1)
      (iit-node-start 'master-2)
      (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))
      (should-not (string-match-p "Replayed [0-9]+ messages" (iit-node-log 'master-1)))
      (check-positions))))

(ert-deftest cluster-replay-log-both-directions ()
  "Test that both nodes' replay logs are replayed when they reconnect.

When two nodes reconnect after each logged messages for the other, both replay
their logs at the same time.  Each replay starts at the local log position the
node has for its peer.  While replaying, a node used to send the peer its own
replay progress, the current time once it got to its current log file, as the
peer's local log position.  If the peer started its own replay only afterwards,
it skipped all messages it had logged before."
  :tags '(:cluster)
  ;; master-2's log shows when it gets master-1's replay log and starts its own.  Neither master
  ;; runs checks, so all check results come from the API.  master-2 syncs slowly, see
  ;; `sync-delay-zones'.
  (iit-with-cluster ((master-1 :zone "master" :features (api mainlog)
                               :files (("conf.d/local-hosts.conf"
                                        (object Host "master-1-only" (check_command "dummy")
                                                (enable_active_checks nil)))
                                       ,@(sync-delay-zone-files)))
                     (master-2 :zone "master" :features (api)
                               :files (,notice-main-log-file ,@(sync-delay-zone-files))
                               :log-throttle ,sync-delay-throttle)
                     :global-zones ,(sync-delay-zones))
    ;; master-2 logs requests with severity information, which would wait for the sync.
    (iit-expect-log 'master-2 (regexp-quote "Finished syncing endpoint 'master-1'"))

    (iit-log-mark)
    (api-create-host "test-host-checked" 'master-1)
    (iit-expect-log 'master-2 (regexp-quote "Created and activated object 'test-host-checked'"))

    ;; master-2 gets a check result in its replay log for master-1.
    (iit-node-stop 'master-1)
    (api-process-host-check-result "test-host-checked" "check result for master-1" 'master-2)
    (iit-node-stop 'master-2)

    ;; master-1 gets a check result in its replay log for master-2, for a host master-2 doesn't
    ;; know.  So master-2 doesn't relay it, which would move its log position for master-1 (see
    ;; `cluster-replay-log-position-during-sync').  master-1 replays it right after it has synced
    ;; master-2, while master-2 is still syncing master-1.  The replay used to send its progress
    ;; only when the replayed messages were more than 10 s after the start of the replay.
    (iit-node-start 'master-1)
    (api-process-host-check-result "master-1-only" "check result for master-2" 'master-1)
    (sleep-for 15)

    (iit-node-start 'master-2)
    (iit-expect-log 'master-2 (regexp-quote "Finished syncing endpoint 'master-1'"))
    (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))

    ;; If this fails, master-2 started its replay too early for the test to be meaningful.
    (let* ((log (iit-node-log 'master-2))
           (received (string-search
                      "Received 'event::CheckResult' message from identity 'master-1'" log))
           (replay (string-search "Sending replay log for endpoint 'master-1'" log)))
      (should received)
      (should replay)
      (should (< received replay)))

    ;; Cluster messages are processed in order, so once master-1 has a host created after the
    ;; sync, it has processed the replay log as well.
    (iit-log-mark 'master-1)
    (api-create-host "sync-marker" 'master-2)
    (iit-expect-log 'master-1 (regexp-quote "Created and activated object 'sync-marker'"))

    ;; The check result must have reached master-1 through master-2's replay log.
    (should (equal (alist-get 'output (api-host-attr "test-host-checked" 'last_check_result
                                                     'master-1))
                   "check result for master-1"))))

(ert-deftest cluster-replay-log-lost-in-transit ()
  "Test that messages a peer never processed are replayed after a reconnect.

A node writes a message to its replay log for a peer only if the peer isn't
connected.  Messages that it sent to a connected peer which then died before
processing them were lost: the peer never acknowledged them, but they weren't
in the replay log either.  The same happens when the old worker of a reloading
node exits with messages it hasn't read yet."
  :tags '(:cluster)
  ;; master-1's log shows the messages it sends to master-2.
  (iit-with-cluster ((master-1 :zone "master" :features (api)
                               :files (,notice-main-log-file))
                     (master-2 :zone "master"))
    (let ((num-objects 20))
      (cl-labels ((host-name (i)
                    (format "test-host-%d" i))
                  (last-host ()
                    (host-name (1- num-objects))))
        (iit-log-mark)
        (dotimes (i num-objects)
          (api-create-host (host-name i) 'master-1))
        (iit-expect-log 'master-2 (regexp-quote
                                   (format "Created and activated object '%s'" (last-host))))

        ;; While master-2 is paused, its connection to master-1 stays up, so master-1 sends it the
        ;; deletions.  They wait in master-2's socket buffer until master-2 is killed.
        (iit-node-pause 'master-2)
        (iit-log-mark 'master-1)
        (dotimes (i num-objects)
          (api-delete-host (host-name i) 'master-1))

        ;; master-1 relays the deletions asynchronously, after the API requests have returned.  If
        ;; this fails, master-1 didn't consider master-2 connected while relaying, so it wrote the
        ;; deletions to its replay log, and the test isn't meaningful.
        (iit-expect-log 'master-1 (regexp-quote
                                   "Sending message 'config::DeleteObject' to 'master-2'")
                        num-objects)
        (iit-node-kill 'master-2)

        (iit-log-mark 'master-1)
        (iit-node-start 'master-2)
        (iit-expect-log 'master-1 (regexp-quote "Finished syncing endpoint 'master-2'"))
        (iit-expect-log 'master-2 (regexp-quote
                                   "Finished syncing runtime objects to endpoint 'master-1'."))

        ;; Cluster messages are processed in order, so once master-2 has a host created after the
        ;; sync, it has processed the replay log as well.
        (api-create-host "sync-marker" 'master-1)
        (iit-expect-log 'master-2 (regexp-quote "Created and activated object 'sync-marker'"))

        ;; The runtime objects master-1 syncs to master-2 don't delete anything, so the deletions
        ;; can only have reached master-2 through the replay log.
        (let ((dir (api-hosts-dir 'master-2)))
          (dotimes (i num-objects)
            (should-not (api-host-exists-p (host-name i) 'master-2))
            (should-not (file-exists-p (expand-file-name (concat (host-name i) ".conf") dir)))))))))

(provide 'iit-cluster)
;;; iit-cluster.el ends here
