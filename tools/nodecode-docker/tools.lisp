;;;; tools.lisp --- the Docker tools: containers, logs, inspect, stats, images, compose.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Each tool runs one read-only docker command with --format={{json .}}
;;;; (or inspect's JSON) and reads the objects down to the lines a person
;;;; scans; whatever docker writes passes the redaction in redact.lisp
;;;; first. No tool starts, stops, removes, execs into or changes anything.

(in-package #:nodecode-docker)

(defun lines-report (heading lines)
  "HEADING over LINES, or HEADING alone saying there are none."
  (if lines
      (format nil "~a~%~{~a~^~%~}" heading lines)
      (format nil "~a~%(none)" heading)))

(defun short-id (id)
  "ID, a full container or image id, cut to Docker's twelve characters."
  (let* ((id (or id ""))
         (bare (if (uiop:string-prefix-p "sha256:" id) (subseq id 7) id)))
    (subseq bare 0 (min 12 (length bare)))))

;;; --- docker_ps -----------------------------------------------------------------

(nlk:define-contract list-containers
  (:doc "List Docker containers: name, short id, image, state, status (uptime, health) and published ports, the command each runs with any credential in it redacted. Running ones by default.")
  ("all" :boolean :doc "include stopped and exited containers too")
  ("filters" :array :of :string :doc "KEY=VALUE filters, e.g. [\"status=exited\", \"name=web\", \"label=com.docker.compose.project=shop\", \"ancestor=nginx\", \"health=unhealthy\"]")
  ("size" :boolean :doc "also show each container's disk size (slower)"))

(defparameter +ps-filters+
  '("id" "name" "label" "status" "ancestor" "health" "network" "volume" "exited" "publish" "expose" "before" "since" "is-task")
  "The filter keys docker ps takes.")

(defun containers-report (out)
  "The answer docker ps's JSON lines make: one container a line."
  (let ((rows (json-lines out)))
    (lines-report
     (format nil "~d container~:p" (length rows))
     (loop for row in rows
           collect (format nil "- ~a (~a)  ~a  ~a~@[ - ~a~]~@[  ports ~a~]~@[  size ~a~]~@[~%    command: ~a~]"
                           (or (text row "Names") "?") (short-id (text row "ID"))
                           (or (text row "Image") "?") (or (text row "State") "?")
                           (text row "Status") (text row "Ports") (text row "Size")
                           (let ((command (text row "Command")))
                             (and command (redact-text command))))))))

(defun list-containers (call)
  "docker_ps: the containers."
  (run-docker (docker-argv "ps" "--no-trunc" "--format={{json .}}"
                           (and (eq t (list-containers-all call)) "--all")
                           (and (eq t (list-containers-size call)) "--size")
                           (filters (list-containers-filters call) +ps-filters+ "filters"))
              :report #'containers-report))

;;; --- docker_logs ---------------------------------------------------------------

(nlk:define-contract read-logs
  (:doc "Read the last lines a container logged, stdout and stderr. Credentials are redacted: the values of the container's own credential variables (DB_PASSWORD, API_TOKEN ...) wherever they appear, and anything that reads as password=..., token: ..., Bearer ... or a URL's password.")
  ("container" :string :required t :doc "the container's name or id, as docker_ps shows it")
  ("tail" :integer :doc "how many of the last lines to read (default the section's default_log_lines, at most its max_log_lines)")
  ("since" :string :doc "only lines since this time: a duration like 10m or 2h, a Unix timestamp, or a date-time like 2026-01-31T12:00:00Z")
  ("until" :string :doc "only lines before this time, written the same way")
  ("timestamps" :boolean :doc "prefix every line with the time Docker received it"))

(defun container-env (name)
  "The Env entries of container NAME as a list, or NIL when inspect could
not read them."
  (multiple-value-bind (out err status)
      (funcall *run* (docker-argv "inspect" "--type=container" "--format={{json .Config.Env}}" name) (environment))
    (declare (ignore err))
    (when (eql status 0)
      (let ((env (handler-case (nlk:decode-json (nlk:trimmed (or out ""))) (error () nil))))
        (and (vectorp env) (not (stringp env)) (coerce env 'list))))))

(defun read-logs (call)
  "docker_logs: a container's last lines, credentials redacted."
  (let* ((name (object-name (read-logs-container call) "container"))
         (tail (or (ceiling-of (read-logs-tail call) (setting :max-log-lines) "tail")
                   (min (setting :default-log-lines) (setting :max-log-lines))))
         (argv (docker-argv "logs" (format nil "--tail=~d" tail)
                            (let ((since (time-value (read-logs-since call) "since")))
                              (and since (format nil "--since=~a" since)))
                            (let ((until (time-value (read-logs-until call) "until")))
                              (and until (format nil "--until=~a" until)))
                            (and (eq t (read-logs-timestamps call)) "--timestamps")
                            name))
         (secrets (env-secrets (container-env name))))
    (multiple-value-bind (out err status) (funcall *run* argv (environment))
      (if (eql status 0)
          ;; docker logs writes the container's own stderr to its stderr: both are the log
          (answer argv
                  (format nil "~a~@[~%--- the container's stderr ---~%~a~]"
                          (string-right-trim '(#\Newline) (or out ""))
                          (let ((err (string-right-trim '(#\Newline) (or err ""))))
                            (and (plusp (length err)) err)))
                  "" status :secrets secrets)
          (answer argv out err status :secrets secrets)))))

;;; --- docker_inspect ------------------------------------------------------------

(nlk:define-contract inspect-object
  (:doc "Inspect one Docker container, image, volume or network. A container reads as a summary (state, health, restarts, command, env names, ports, mounts, networks, limits, labels); raw gives the whole object. Every Env value is redacted (its name kept; PATH, HOME, LANG, TZ and *_VERSION excepted), and so are credentials in command lines, health checks, labels and options.")
  ("target" :string :required t :doc "the container, volume or network name or id, or the image reference or id")
  ("type" :string :slot object-type :options '("container" "image" "volume" "network") :default "container" :doc "what target names")
  ("raw" :boolean :doc "answer the whole object as JSON (redacted) instead of the container summary"))

(defun pairs (object)
  "OBJECT's members as (KEY . VALUE), sorted by key."
  (let ((pairs '()))
    (when (hash-table-p object)
      (maphash (lambda (k v) (push (cons k v) pairs)) object))
    (sort pairs #'string< :key #'car)))

(defun port-words (object)
  "NetworkSettings.Ports as words: 80/tcp -> 0.0.0.0:8080, or 80/tcp alone."
  (loop for (port . bindings) in (pairs object)
        collect (let ((bound (and (vectorp bindings)
                                  (loop for b across bindings
                                        collect (format nil "~a:~a" (or (text b "HostIp") "") (or (text b "HostPort") ""))))))
                  (if bound (format nil "~a -> ~{~a~^, ~}" port bound) port))))

(defun container-summary (object)
  "The lines a person reads of one inspected container, OBJECT already
redacted."
  (with-output-to-string (s)
    (format s "container ~a (id ~a), image ~a (~a)~%"
            (string-left-trim "/" (or (text object "Name") "?")) (short-id (text object "Id"))
            (or (text object "Config" "Image") "?") (short-id (text object "Image")))
    (format s "state: ~a~@[ since ~a~]~@[, health ~a~], restarts ~a~@[, exit code ~a~]~@[, error: ~a~]~@[, OOM killed~]~%"
            (or (text object "State" "Status") "?") (text object "State" "StartedAt")
            (text object "State" "Health" "Status") (or (text object "RestartCount") "0")
            (let ((code (field object "State" "ExitCode")))
              (and (integerp code) (/= 0 code) code))
            (text object "State" "Error")
            (eq t (field object "State" "OOMKilled")))
    (let ((command (redact-args (append (let ((p (text object "Path"))) (and p (list p)))
                                        (coerce (or (field object "Args") '()) 'list)))))
      (when command (format s "command: ~{~a~^ ~}~%" command)))
    (let ((env (coerce (or (field object "Config" "Env") '()) 'list)))
      (when env (format s "env (values redacted but PATH, HOME, LANG, TZ, *_VERSION and the like): ~{~a~^  ~}~%" env)))
    (let ((ports (port-words (field object "NetworkSettings" "Ports"))))
      (when ports (format s "ports: ~{~a~^; ~}~%" ports)))
    (let ((mounts (loop for m in (coerce (or (field object "Mounts") '()) 'list)
                        collect (format nil "~a ~a -> ~a (~a)" (or (text m "Type") "?")
                                        (or (text m "Name") (text m "Source") "?") (or (text m "Destination") "?")
                                        (if (eq t (field m "RW")) "rw" "ro")))))
      (when mounts (format s "mounts: ~{~a~^; ~}~%" mounts)))
    (let ((networks (loop for (name . net) in (pairs (field object "NetworkSettings" "Networks"))
                          collect (format nil "~a~@[ ~a~]" name (text net "IPAddress")))))
      (when networks (format s "networks: ~{~a~^; ~}~%" networks)))
    (format s "restart policy: ~a~@[; memory limit ~a bytes~]~@[; cpus ~a~]~@[; user ~a~]~%"
            (or (text object "HostConfig" "RestartPolicy" "Name") "no")
            (let ((m (field object "HostConfig" "Memory"))) (and (integerp m) (plusp m) m))
            (let ((c (field object "HostConfig" "NanoCpus"))) (and (integerp c) (plusp c) (/ c 1000000000.0)))
            (text object "Config" "User"))
    (let ((labels (loop for (k . v) in (pairs (field object "Config" "Labels"))
                        collect (format nil "~a=~a" k (if (stringp v) (nlk:one-line v) v)))))
      (when labels (format s "labels: ~{~a~^  ~}~%" labels)))))

(defun inspect-report (type raw)
  "The report for an inspect of TYPE: the container summary, or the whole
object as JSON; redacted either way."
  (lambda (out)
    (let* ((decoded (handler-case (nlk:decode-json (nlk:trimmed out)) (error () nil)))
           (objects (and (vectorp decoded) (not (stringp decoded)) (coerce decoded 'list))))
      (cond ((null objects) (redact-text out))
            ((and (string= type "container") (not raw))
             (format nil "~{~a~^~%~}" (mapcar (lambda (o) (container-summary (redact-object o))) objects)))
            (t (nlk:pretty-json (coerce (mapcar #'redact-object objects) 'vector)))))))

(defun inspect-object (call)
  "docker_inspect: one object, redacted."
  (let* ((type (let ((type (or (inspect-object-object-type call) "container")))
                 ;; the contract's options already hold it to these; checked again here
                 (unless (member type '("container" "image" "volume" "network") :test #'string=)
                   (fail "type must be container, image, volume or network, got ~s" type))
                 type))
         (target (if (string= type "image")
                     (image-reference (inspect-object-target call) "target")
                     (object-name (inspect-object-target call) "target")))
         (raw (eq t (inspect-object-raw call))))
    (run-docker (docker-argv "inspect" (format nil "--type=~a" type) target)
                :report (inspect-report type raw)
                :secrets (and (string= type "container") (env-secrets (container-env target))))))

;;; --- docker_stats --------------------------------------------------------------

(nlk:define-contract read-stats
  (:doc "One reading of live resource use per running container (docker stats --no-stream): CPU %, memory used / limit and %, network and block I/O, process count.")
  ("containers" :array :of :string :doc "only these containers, by name or id; every running one when empty")
  ("all" :boolean :doc "include stopped containers (they read as zero)"))

(defun stats-report (out)
  "The answer docker stats's JSON lines make: one container a line."
  (let ((rows (json-lines out)))
    (lines-report
     (format nil "~d container~:p, one reading" (length rows))
     (loop for row in rows
           collect (format nil "- ~a (~a)  cpu ~a  mem ~a (~a)  net ~a  block ~a  pids ~a"
                           (or (text row "Name") "?") (short-id (text row "ID"))
                           (or (text row "CPUPerc") "?") (or (text row "MemUsage") "?") (or (text row "MemPerc") "?")
                           (or (text row "NetIO") "?") (or (text row "BlockIO") "?") (or (text row "PIDs") "?"))))))

(defun read-stats (call)
  "docker_stats: one reading."
  (run-docker (docker-argv "stats" "--no-stream" "--no-trunc" "--format={{json .}}"
                           (and (eq t (read-stats-all call)) "--all")
                           (mapcar (lambda (name) (object-name name "each of containers"))
                                   (remove-if #'blank-p (coerce (or (read-stats-containers call) '()) 'list))))
              :report #'stats-report))

;;; --- docker_images -------------------------------------------------------------

(nlk:define-contract list-images
  (:doc "List local Docker images: repository:tag, short id, size and age.")
  ("all" :boolean :doc "include intermediate images too")
  ("filters" :array :of :string :doc "KEY=VALUE filters, e.g. [\"dangling=true\", \"reference=nginx:*\", \"label=org.opencontainers.image.source=...\", \"before=nginx:1.27\"]"))

(defparameter +image-filters+ '("dangling" "reference" "label" "before" "since" "until")
  "The filter keys docker images takes.")

(defun images-report (out)
  "The answer docker images's JSON lines make: one image a line."
  (let ((rows (json-lines out)))
    (lines-report
     (format nil "~d image~:p" (length rows))
     (loop for row in rows
           collect (format nil "- ~a:~a (~a)  ~a  ~a"
                           (or (text row "Repository") "<none>") (or (text row "Tag") "<none>")
                           (short-id (text row "ID")) (or (text row "Size") "?")
                           (or (text row "CreatedSince") (text row "CreatedAt") "?"))))))

(defun list-images (call)
  "docker_images: the images."
  (run-docker (docker-argv "images" "--format={{json .}}"
                           (and (eq t (list-images-all call)) "--all")
                           (filters (list-images-filters call) +image-filters+ "filters"))
              :report #'images-report))

;;; --- docker_compose_ps ---------------------------------------------------------

(nlk:define-contract compose-status
  (:doc "Docker Compose: with no project, every compose project Docker knows (name, status, config files); with a project, its services and their containers, state, health and published ports.")
  ("project" :string :doc "the compose project name, as the list shows it; leave it out to list the projects"))

(defun projects-report (out)
  "The answer docker compose ls's JSON makes."
  (let ((rows (json-lines out)))
    (lines-report
     (format nil "~d compose project~:p" (length rows))
     (loop for row in rows
           collect (format nil "- ~a  ~a~@[  ~a~]" (or (text row "Name") "?") (or (text row "Status") "?")
                           (text row "ConfigFiles"))))))

(defun services-report (out)
  "The answer docker compose ps's JSON makes: one container a line."
  (let ((rows (json-lines out)))
    (lines-report
     (format nil "~d container~:p" (length rows))
     (loop for row in rows
           collect (format nil "- ~a: ~a  ~a~@[ - ~a~]~@[  health ~a~]~@[  ports ~{~a~^, ~}~]"
                           (or (text row "Service") "?") (or (text row "Name") "?")
                           (or (text row "State") "?") (text row "Status") (text row "Health")
                           (loop for p in (coerce (or (field row "Publishers") '()) 'list)
                                 when (and (integerp (field p "PublishedPort")) (plusp (field p "PublishedPort")))
                                   collect (format nil "~a:~a->~a/~a" (or (text p "URL") "") (text p "PublishedPort")
                                                   (or (text p "TargetPort") "?") (or (text p "Protocol") "tcp"))))))))

(defun compose-status (call)
  "docker_compose_ps: the projects, or one project's containers."
  (let ((project (compose-status-project call)))
    (if (blank-p project)
        (run-docker (docker-argv "compose" "ls" "--all" "--format=json") :report #'projects-report)
        (run-docker (docker-argv "compose" (format nil "--project-name=~a" (project-name project))
                                 "ps" "--all" "--format=json")
                    :report #'services-report))))
