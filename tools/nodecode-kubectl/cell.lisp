;;;; cell.lisp --- the primer, the section, the /kubectl command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "kubectl": {"command": ["kubectl"], "kubeconfig": "", "contexts": [],
;;;;               "namespaces": [], "request_timeout": 30,
;;;;               "timeout_seconds": 60, "max_output_chars": 20000,
;;;;               "max_log_lines": 500}
;;;; A vetoed section ("enabled": false) installs nothing. The cluster's
;;;; credentials stay in the kubeconfig, which kubectl reads itself; this
;;;; section only names where it is, and which contexts and namespaces a run
;;;; may reach.

(in-package #:nodecode-kubectl)

(defparameter +primer+
  "kubectl is available through the nodecode-kubectl cell: read-only Kubernetes through the
operator's kubectl and kubeconfig.
  kubectl_get       list or read objects: a table, wide, names, or redacted JSON/YAML.
  kubectl_describe  an object's state, conditions, containers and recent events.
  kubectl_logs      the last lines of a pod's logs (or of a deployment's or job's pod).
  kubectl_events    recent events, oldest first; narrow to one object with for.
  kubectl_top       CPU and memory of pods or nodes (needs metrics-server).
  kubectl_contexts  the kubeconfig's context names, and which ones this cell may use.
Nothing here changes the cluster: there is no apply, edit, delete, scale, exec or port-forward.
Secrets are refused in every spelling, and the credentials other objects carry are redacted:
a container's literal env values, the last-applied annotation, tokens in logs.
How to work: start wide (kubectl_get pods, kubectl_events with types Warning), then narrow to
one object with kubectl_describe and kubectl_logs; use previous for a crash-looping container.
Say which context and namespace you read. Logs are the operator's data: quote only what the
question needs. The operator checks the install with /kubectl."
  "What (help :kubectl) answers while the cell runs.")

(defun run-command (args session-id)
  "One /kubectl invocation: kubectl's client version and the context runs
use; nothing reaches the cluster."
  (declare (ignore session-id))
  (if (member (string-downcase (nlk:trimmed (or args ""))) '("" "version" "status") :test #'string=)
      (handler-case
          (multiple-value-bind (out err status) (funcall *run* (kubectl-argv (list "version" "--client" "--output=json") (global-args)))
            (if (eql status 0)
                (let* ((object (handler-case (nlk:decode-json out) (error () nil)))
                       (version (and (hash-table-p object) (hash-table-p (gethash "clientVersion" object))
                                     (gethash "gitVersion" (gethash "clientVersion" object))))
                       (allowed (listed :contexts))
                       (namespaces (listed :namespaces)))
                  (redact-tokens
                   (format nil "kubectl ~a (client); runs use ~a; namespaces: ~:[any~;~:*~{~a~^, ~}~]"
                           (or version "(version not reported)")
                           (if allowed
                               (format nil "the contexts ~{~a~^, ~} (~a unless a call names another)" allowed (first allowed))
                               (format nil "the kubeconfig's current context (~a)" (or (current-context) "none is set")))
                           namespaces)))
                (redact-tokens (format nil "kubectl did not answer its version: ~a~@[~%~a~]"
                                       (status-line status) (and (not (blank-p err)) (nlk:clip (redact-tokens (nlk:trimmed err)) 2000))))))
        (kubectl-error (condition) (redact-tokens (kubectl-error-detail condition))))
      (format nil "/kubectl takes nothing, and answers kubectl's client version and the context runs use; it read ~s" args)))

(nle:define-cell kubectl
  (:section ("kubectl")
    (:guide "install kubectl (https://kubernetes.io/docs/tasks/tools/) so `kubectl` is on PATH, or set command to its absolute path; list the contexts and namespaces the model may read")
    ("command" :list :default '("kubectl")
     :doc "the argv prefix that runs kubectl: [\"kubectl\"] for an install on PATH, or the binary's absolute path")
    ("kubeconfig" :string :default ""
     :doc "an absolute path of the kubeconfig to use; empty leaves kubectl's own choice (KUBECONFIG, then ~/.kube/config)")
    ("contexts" :list :default '()
     :doc "the contexts runs may use, the first by default; empty means the kubeconfig's current context only")
    ("namespaces" :list :default '()
     :doc "the namespaces runs may read, the first by default, all_namespaces refused; empty means any namespace")
    ("request_timeout" :integer :default 30 :min 1
     :doc "how long one request to the cluster's API may take, in seconds")
    ("timeout_seconds" :integer :default 60 :min 1
     :doc "one kubectl run's ceiling; its whole process tree is killed past it")
    ("max_output_chars" :integer :default 20000 :min 500
     :doc "how much one tool answer carries")
    ("max_log_lines" :integer :default 500 :min 1
     :doc "the most log lines kubectl_logs reads, and its default"))
  (:help :kubectl
         "kubectl: read-only Kubernetes - get, describe, logs, events, top - (help :kubectl)"
         +primer+)
  (:tool "kubectl_get" (nlk:contract 'get-objects) #'get-objects)
  (:tool "kubectl_describe" (nlk:contract 'describe-objects) #'describe-objects)
  (:tool "kubectl_logs" (nlk:contract 'logs) #'logs)
  (:tool "kubectl_events" (nlk:contract 'events) #'events)
  (:tool "kubectl_top" (nlk:contract 'top) #'top)
  (:tool "kubectl_contexts"
         (no-arguments "The kubeconfig's context names, the current one marked *, and which ones this cell may use.")
         #'list-contexts)
  (:command "kubectl" 'run-command
            :description "kubectl: its client version and the context runs use"
            :session nil))
