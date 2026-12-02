;;;; cell.lisp --- the primer, the section, the /docker command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "docker": {"command": ["docker"], "context": "", "host": "",
;;;;              "timeout_seconds": 60, "max_output_chars": 20000,
;;;;              "default_log_lines": 200, "max_log_lines": 2000}
;;;; A vetoed section ("enabled": false) installs nothing. The cell reads
;;;; Docker only: no tool can start, stop, remove, exec into, build, pull or
;;;; change anything.

(in-package #:nodecode-docker)

(defparameter +primer+
  "Docker is readable through the nodecode-docker cell, read-only:
  docker_ps          the containers: name, id, image, state, status, ports (stopped ones with all)
  docker_logs        a container's last lines, stdout and stderr
  docker_inspect     one container as a summary (state, health, restarts, command, env names,
                     ports, mounts, networks, limits, labels), or an image, volume or network;
                     raw gives the whole object as JSON
  docker_stats       one reading of CPU, memory, network and block I/O per running container
  docker_images      the local images
  docker_compose_ps  the compose projects, or one project's services and containers
How to work: docker_ps first, then docker_logs and docker_inspect on the container that matters;
read logs with since (10m, 2h) rather than a large tail. Credentials never reach an answer:
every Env value is redacted (its name kept), and so is anything that reads as a password,
token, key or Bearer header in a command, health check, label, option or log line. Nothing
here can change a container: for that, ask the operator. The operator checks the daemon with /docker."
  "What (help :docker) answers while the cell runs.")

(defun version-line (out err status)
  "Words for what docker version --format={{json .}} answered."
  (let* ((object (handler-case (nlk:decode-json (nlk:trimmed (or out ""))) (error () nil)))
         (client (text object "Client" "Version"))
         (server (text object "Server" "Version")))
    (cond ((eql status 127) (redact-text (nlk:trimmed (or err ""))))
          ((eq status :timeout) (status-line status))
          (server (format nil "Docker client ~a, daemon ~a (~a/~a)" (or client "?") server
                          (or (text object "Server" "Os") "?") (or (text object "Server" "Arch") "?")))
          (t (format nil "Docker client ~a, but no daemon answered: ~a~@[~%hint: ~a~]" (or client "?")
                     (nlk:clip (redact-text (nlk:one-line (or err ""))) 400) (hint err))))))

(defun run-command (args session-id)
  "One /docker invocation: the client's and the daemon's versions."
  (declare (ignore session-id))
  (if (member (string-downcase (nlk:trimmed (or args ""))) '("" "version" "status") :test #'string=)
      (multiple-value-call #'version-line (funcall *run* (docker-argv "version" "--format={{json .}}") (environment)))
      (format nil "/docker takes nothing, and answers the client's and the daemon's versions; it read ~s" args)))

(nle:define-cell docker
  (:section ("docker")
    (:guide "install the Docker CLI (https://docs.docker.com/engine/install/) so `docker` is on PATH and this user may read the daemon (the docker group), or set context or host to the daemon to read")
    ("command" :list :default '("docker")
     :doc "the argv prefix that runs the CLI: [\"docker\"] for an install on PATH, or the binary's absolute path")
    ("context" :string :default ""
     :doc "a docker context to read (docker context ls) instead of the current one; passed as --context")
    ("host" :string :default ""
     :doc "a daemon address (unix:///run/docker.sock, ssh://user@host, tcp://host:2376) set as DOCKER_HOST for every run; empty leaves the CLI's own")
    ("timeout_seconds" :integer :default 60 :min 1
     :doc "one run's ceiling; its whole process tree is killed past it")
    ("max_output_chars" :integer :default 20000 :min 500
     :doc "how much one tool answer carries")
    ("default_log_lines" :integer :default 200 :min 1
     :doc "how many last lines docker_logs reads when the call names no tail")
    ("max_log_lines" :integer :default 2000 :min 1
     :doc "the most last lines one docker_logs call may ask for"))
  (:help :docker
         "docker: Docker, read-only - containers, logs, inspect (secrets redacted), stats, images, compose - (help :docker)"
         +primer+)
  (:tool "docker_ps" (nlk:contract 'list-containers) #'list-containers)
  (:tool "docker_logs" (nlk:contract 'read-logs) #'read-logs)
  (:tool "docker_inspect" (nlk:contract 'inspect-object) #'inspect-object)
  (:tool "docker_stats" (nlk:contract 'read-stats) #'read-stats)
  (:tool "docker_images" (nlk:contract 'list-images) #'list-images)
  (:tool "docker_compose_ps" (nlk:contract 'compose-status) #'compose-status)
  (:command "docker" 'run-command
            :description "Docker: the client's and the daemon's versions"
            :session nil))
