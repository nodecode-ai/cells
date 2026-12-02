;;;; tools.lisp --- the six tools: get, describe, logs, events, top, contexts.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every tool is one read verb of kubectl's; none of them can create,
;;;; change, delete, exec, port-forward, proxy or reach the API raw, because
;;;; no tool builds those words and every value a call carries is checked
;;;; before it rides its flag. Secrets are refused in every spelling a type
;;;; can take (secret, Secrets, secrets.v1, secret.v1., pods,secrets); the
;;;; output formats are a fixed few, so no template or JSONPath can print a
;;;; field the redaction did not see.
;;;;
;;;; Where a run goes is the section's to bound. With contexts empty, a run
;;;; uses the kubeconfig's current context and a call may not name another;
;;;; with contexts listed, every run names one of them with --context, the
;;;; first unless the call picks another. With namespaces empty, a call may
;;;; name any namespace or all of them; with namespaces listed, every run
;;;; names one of them with --namespace, the first unless the call picks
;;;; another, and all_namespaces is refused.

(in-package #:nodecode-kubectl)

(defmacro define-tool (name lambda-list documentation &body body)
  "A tool body whose answer, refusal included, has every token redacted."
  (let ((declarations (loop while (and (consp (first body)) (eq 'declare (first (first body))))
                            collect (pop body))))
    `(defun ,name ,lambda-list
       ,documentation
       ,@declarations
       (handler-case (redact-tokens (progn ,@body))
         (kubectl-error (condition)
           (error 'kubectl-error :detail (redact-tokens (kubectl-error-detail condition))))))))

;;; --- the values a call carries ---------------------------------------------

(defparameter +secret-types+ '("secret" "secrets")
  "The resource type this cell never reads, as its singular and plural.")

(defun secret-type-p (type)
  "Whether TYPE, a resource type as kubectl reads one (kind, plural or
singular, optionally .version.group), names Secrets."
  (let ((base (string-downcase (subseq type 0 (or (position #\. type) (length type))))))
    (member base +secret-types+ :test #'string=)))

(defun refuse-secrets ()
  "The refusal every Secret read answers."
  (fail "Secrets are never read through this cell, in any spelling (secret, secrets, secrets.v1, a list that holds them): their values would land in the conversation. Ask the operator for what you need from one"))

(defun type-token (text what)
  "TEXT as one resource type: letters, digits, dots and hyphens, opening
with a letter; Secrets refused."
  (let ((type (value text what)))
    (unless (and (<= 1 (length type) 253)
                 (alpha-char-p (char type 0))
                 (every (lambda (c) (or (alphanumericp c) (find c ".-"))) type))
      (fail "~a is a resource type like pods, deployments.apps or cronjobs.v1.batch, got ~s" what text))
    (when (secret-type-p type) (refuse-secrets))
    (string-downcase type)))

(defun resource-types (text &key (what "resource") (list-allowed t))
  "TEXT as kubectl's resource argument: one type, or with LIST-ALLOWED a
comma list of them, every one checked."
  (when (blank-p text)
    (fail "~a is empty: name a resource type such as pods" what))
  (let ((parts (uiop:split-string (nlk:trimmed text) :separator ",")))
    (when (and (not list-allowed) (rest parts))
      (fail "~a takes one resource type, got ~s" what text))
    (when (some (lambda (part) (zerop (length (nlk:trimmed part)))) parts)
      (fail "~a ~s has an empty entry" what text))
    (format nil "~{~a~^,~}" (mapcar (lambda (part) (type-token part what)) parts))))

(defun object-name (text what)
  "TEXT as an object's name: letters, digits, dots, hyphens, underscores
and colons, opening with a letter or digit."
  (let ((name (value text what)))
    (unless (and (<= 1 (length name) 253)
                 (alphanumericp (char name 0))
                 (every (lambda (c) (or (alphanumericp c) (find c ".-_:"))) name))
      (fail "~a is an object's name like web-7d9f or system:node, got ~s" what text))
    name))

(defun namespace-name (text)
  "TEXT as a namespace: a DNS label."
  (let ((name (value text "namespace")))
    (unless (and (<= 1 (length name) 63)
                 (every (lambda (c) (or (char<= #\a c #\z) (char<= #\0 c #\9) (char= c #\-))) name)
                 (char/= #\- (char name (1- (length name)))))
      (fail "namespace is a DNS label like default or kube-system, got ~s" text))
    name))

(defun selector (text what &key (blanks t))
  "TEXT as a label selector (BLANKS allowed, for set-based ones like
`tier in (web,api)') or a field selector, or NIL when the call left it out."
  (unless (blank-p text)
    (let ((text (nlk:trimmed text)))
      (when (char= #\- (char text 0))
        (fail "~a may not start with a dash, got ~s" what text))
      (unless (and (<= (length text) 1000)
                   (every (lambda (c) (or (alphanumericp c) (find c "._/=!,:-()") (and blanks (char= c #\Space)))) text))
        (fail "~a holds letters, digits and . _ / = ! , : - ( )~:[~; and spaces~] only, got ~s" what blanks text))
      text)))

(defun duration (text what)
  "TEXT as a duration kubectl reads, like 30s, 15m or 2h30m, or NIL."
  (unless (blank-p text)
    (let ((text (nlk:trimmed text)))
      (unless (and (<= 2 (length text) 20)
                   (digit-char-p (char text 0))
                   (find (char text (1- (length text))) "smh")
                   (every (lambda (c) (or (digit-char-p c) (find c "smh"))) text))
        (fail "~a is a duration like 30s, 15m or 2h30m, got ~s" what text))
      text)))

(defun selector-args (text)
  "The --selector a run carries for TEXT, a label selector, or nothing."
  (let ((labels (selector text "selector")))
    (and labels (list (format nil "--selector=~a" labels)))))

(defun listed (key)
  "The section's KEY list as trimmed non-empty strings."
  (remove-if #'blank-p (mapcar (lambda (item) (if (stringp item) (nlk:trimmed item) "")) (setting key))))

(defun context-args (requested)
  "The --context a run carries for REQUESTED, the call's context or NIL."
  (let ((allowed (listed :contexts)))
    (cond ((and (null allowed) (blank-p requested)) '())
          ((null allowed)
           (fail "the kubectl section lists no contexts, so every run uses the kubeconfig's current context and a call may not name one; ask the operator to add ~s to contexts" (nlk:trimmed requested)))
          (t (let ((context (if (blank-p requested) (first allowed) (value requested "context"))))
               (unless (member context allowed :test #'string=)
                 (fail "context ~s is not in the kubectl section's contexts (~{~a~^, ~})" context allowed))
               (list (format nil "--context=~a" (value context "the section's context"))))))))

(defun namespace-args (requested all &key (namespaced t))
  "The namespace flags a run carries for REQUESTED and ALL, the call's
namespace and all_namespaces; nothing when the type is not NAMESPACED."
  (let ((allowed (listed :namespaces)))
    (when (and (eq all t) (not (blank-p requested)))
      (fail "name a namespace or set all_namespaces, not both"))
    (cond ((not namespaced) '())
          ((null allowed)
           (cond ((eq all t) (list "--all-namespaces"))
                 ((blank-p requested) '())
                 (t (list (format nil "--namespace=~a" (namespace-name requested))))))
          ((eq all t)
           (fail "all_namespaces is refused: the kubectl section bounds runs to the namespaces ~{~a~^, ~}" allowed))
          (t (let ((namespace (if (blank-p requested) (first allowed) (namespace-name requested))))
               (unless (member namespace allowed :test #'string=)
                 (fail "namespace ~s is not in the kubectl section's namespaces (~{~a~^, ~})" namespace allowed))
               (list (format nil "--namespace=~a" namespace)))))))

(defun global-args ()
  "The flags every run carries: the kubeconfig, when the section names one,
and the request timeout."
  (append (let ((config (setting :kubeconfig)))
            (unless (blank-p config)
              (list (format nil "--kubeconfig=~a" (absolute config :what "the kubectl section's kubeconfig")))))
          (list (format nil "--request-timeout=~ds" (setting :request-timeout)))))

(defun kubectl-argv (&rest parts)
  "The command line: the section's command, then PARTS appended."
  (append (setting :command) (apply #'append parts)))

;;; --- kubectl_get -------------------------------------------------------------

(nlk:define-contract get-objects
  (:doc "List or read Kubernetes objects with kubectl get: a table by default, or JSON or YAML with every container's literal env values and the last-applied annotation redacted. Secrets are always refused.")
  ("resource" :string :required t :doc "the resource type, e.g. pods, deployments, services, ingresses.networking.k8s.io, or a comma list like pods,services")
  ("names" :array :of :string :doc "only these objects, by name")
  ("namespace" :string :doc "the namespace to read in; the context's default when left out")
  ("all_namespaces" :boolean :doc "read across every namespace")
  ("context" :string :doc "the kubeconfig context to use, one the section lists")
  ("selector" :string :doc "a label selector, e.g. app=web or tier in (web,api)")
  ("field_selector" :string :doc "a field selector, e.g. status.phase=Running")
  ("output" :string :options '("table" "wide" "name" "json" "yaml") :default "table" :doc "table, wide (more columns), name, or json/yaml (redacted)")
  ("show_labels" :boolean :doc "add each object's labels as a column (table and wide)")
  ("sort_by" :string :doc "sort by a field path like .metadata.creationTimestamp"))

(define-tool get-objects (call)
  "kubectl_get: kubectl get, read-only, Secrets refused."
  (let* ((output (or (get-objects-output call) "table"))
         (structured (cond ((equal output "json") :json) ((equal output "yaml") :yaml)))
         (sort-by (get-objects-sort-by call)))
    (unless (member output '("table" "wide" "name" "json" "yaml") :test #'equal)
      (fail "output is table, wide, name, json or yaml, got ~s" output))
    (unless (or (blank-p sort-by)
                (let ((text (nlk:trimmed sort-by)))
                  (and (<= 2 (length text) 200) (char= #\. (char text 0))
                       (every (lambda (c) (or (alphanumericp c) (find c "._"))) text))))
      (fail "sort_by is a field path like .metadata.creationTimestamp, got ~s" sort-by))
    (run-tool (kubectl-argv
               (list "get" (resource-types (get-objects-resource call)))
               (mapcar (lambda (name) (object-name name "each of names"))
                       (remove-if #'blank-p (array-items (get-objects-names call))))
               (context-args (get-objects-context call))
               (namespace-args (get-objects-namespace call) (get-objects-all-namespaces call))
               (selector-args (get-objects-selector call))
               (let ((fields (selector (get-objects-field-selector call) "field_selector" :blanks nil)))
                 (and fields (list (format nil "--field-selector=~a" fields))))
               (cond (structured (list "--output=json"))
                     ((member output '("wide" "name") :test #'equal) (list (format nil "--output=~a" output))))
               (and (not structured) (not (equal output "name")) (switch "--show-labels" (get-objects-show-labels call)))
               (and (not (blank-p sort-by)) (list (format nil "--sort-by=~a" (nlk:trimmed sort-by))))
               (global-args))
              :report (and structured (structured-report structured)))))

;;; --- kubectl_describe ----------------------------------------------------------

(nlk:define-contract describe-objects
  (:doc "Describe Kubernetes objects with kubectl describe: their state, conditions, containers and recent events, with every literal environment value redacted (references to a Secret's or ConfigMap's key are kept). Secrets are always refused.")
  ("resource" :string :required t :doc "the resource type, e.g. pod, deployment, node")
  ("name" :string :doc "the object's name, or a prefix of it; every object of the type when left out")
  ("namespace" :string :doc "the namespace; the context's default when left out")
  ("all_namespaces" :boolean :doc "describe across every namespace")
  ("context" :string :doc "the kubeconfig context to use, one the section lists")
  ("selector" :string :doc "a label selector instead of a name")
  ("hide_events" :boolean :doc "leave out the object's recent events"))

(define-tool describe-objects (call)
  "kubectl_describe: kubectl describe, environment values redacted."
  (run-tool (kubectl-argv
             (list "describe" (resource-types (describe-objects-resource call) :list-allowed nil))
             (unless (blank-p (describe-objects-name call)) (list (object-name (describe-objects-name call) "name")))
             (context-args (describe-objects-context call))
             (namespace-args (describe-objects-namespace call) (describe-objects-all-namespaces call))
             (selector-args (describe-objects-selector call))
             (switch "--show-events=false" (describe-objects-hide-events call))
             (global-args))
            :report #'redact-describe))

;;; --- kubectl_logs ------------------------------------------------------------

(defparameter +log-types+
  '("pod" "pods" "po" "deployment" "deployments" "deploy" "statefulset" "statefulsets" "sts"
    "daemonset" "daemonsets" "ds" "job" "jobs" "replicaset" "replicasets" "rs")
  "The types whose pods kubectl logs can read by TYPE/NAME.")

(defun log-target (text)
  "TEXT as what kubectl logs reads: a pod's name, or TYPE/NAME for a
workload whose pod it picks."
  (let* ((text (value (or text "") "target"))
         (slash (position #\/ text)))
    (when (zerop (length text))
      (fail "target is empty: name a pod, or TYPE/NAME like deployment/web"))
    (if slash
        (let ((type (string-downcase (subseq text 0 slash))))
          (when (secret-type-p type) (refuse-secrets))
          (unless (member type +log-types+ :test #'string=)
            (fail "target's type is one of ~{~a~^, ~}, got ~s" +log-types+ type))
          (format nil "~a/~a" type (object-name (subseq text (1+ slash)) "target's name")))
        (object-name text "target"))))

(nlk:define-contract logs
  (:doc "Read a pod's logs with kubectl logs, the last lines only (at most the section's max_log_lines). Tokens in the logs are redacted.")
  ("target" :string :required t :doc "the pod's name, or TYPE/NAME like deployment/web or job/migrate for one of its pods")
  ("container" :string :doc "the container, when the pod has more than one")
  ("all_containers" :boolean :doc "every container of the pod")
  ("previous" :boolean :doc "the previous instance of the container, the one that crashed")
  ("tail" :integer :doc "how many of the last lines, 1 to the section's max_log_lines (its default)")
  ("since" :string :doc "only lines newer than this, e.g. 10m or 2h")
  ("timestamps" :boolean :doc "prefix each line with its timestamp")
  ("namespace" :string :doc "the namespace; the context's default when left out")
  ("context" :string :doc "the kubeconfig context to use, one the section lists"))

(define-tool logs (call)
  "kubectl_logs: the last lines of a pod's logs."
  (let ((limit (setting :max-log-lines))
        (tail (logs-tail call)))
    (when (and tail (not (and (integerp tail) (<= 1 tail limit))))
      (fail "tail is 1 to ~d (the kubectl section's max_log_lines), got ~s" limit tail))
    (when (and (eq (logs-all-containers call) t) (not (blank-p (logs-container call))))
      (fail "name a container or set all_containers, not both"))
    (run-tool (kubectl-argv
               (list "logs" (log-target (logs-target call))
                     (format nil "--tail=~d" (or tail limit))
                     (format nil "--limit-bytes=~d" (* 4 (setting :max-output-chars))))
               (unless (blank-p (logs-container call))
                 (list (format nil "--container=~a" (object-name (logs-container call) "container"))))
               (switch "--all-containers" (logs-all-containers call))
               (switch "--previous" (logs-previous call))
               (let ((since (duration (logs-since call) "since")))
                 (and since (list (format nil "--since=~a" since))))
               (switch "--timestamps" (logs-timestamps call))
               (context-args (logs-context call))
               (namespace-args (logs-namespace call) nil)
               (global-args)))))

;;; --- kubectl_events ----------------------------------------------------------

(nlk:define-contract events
  (:doc "Recent Kubernetes events with kubectl events, oldest first: scheduling, image pulls, crashes, probes failing. Narrow to one object with for.")
  ("for" :string :slot for-object :doc "only the events of this object, KIND/NAME like pod/web-7d9f or deployment/web")
  ("types" :array :of :string :doc "only these event types: Normal, Warning")
  ("namespace" :string :doc "the namespace; the context's default when left out")
  ("all_namespaces" :boolean :doc "events across every namespace")
  ("context" :string :doc "the kubeconfig context to use, one the section lists"))

(define-tool events (call)
  "kubectl_events: kubectl events."
  (let ((for (events-for-object call))
        (types (remove-if #'blank-p (array-items (events-types call)))))
    (dolist (type types)
      (unless (member (nlk:trimmed type) '("Normal" "Warning") :test #'string-equal)
        (fail "types takes Normal and Warning, got ~s" type)))
    (run-tool (kubectl-argv
               (list "events")
               (unless (blank-p for)
                 (let* ((text (value for "for"))
                        (slash (position #\/ text)))
                   (unless slash
                     (fail "for is KIND/NAME like pod/web-7d9f, got ~s" for))
                   (list (format nil "--for=~a/~a"
                                 (type-token (subseq text 0 slash) "for's kind")
                                 (object-name (subseq text (1+ slash)) "for's name")))))
               (and types (list (format nil "--types=~{~:(~a~)~^,~}" (mapcar #'nlk:trimmed types))))
               (context-args (events-context call))
               (namespace-args (events-namespace call) (events-all-namespaces call))
               (global-args)))))

;;; --- kubectl_top -------------------------------------------------------------

(nlk:define-contract top
  (:doc "CPU and memory in use by pods or nodes, with kubectl top (the cluster needs metrics-server).")
  ("what" :string :options '("pods" "nodes") :required t :doc "pods or nodes")
  ("namespace" :string :doc "pods: the namespace; the context's default when left out")
  ("all_namespaces" :boolean :doc "pods: across every namespace")
  ("context" :string :doc "the kubeconfig context to use, one the section lists")
  ("selector" :string :doc "a label selector")
  ("containers" :boolean :doc "pods: one line per container")
  ("sort_by" :string :options '("cpu" "memory") :doc "sort by cpu or memory"))

(define-tool top (call)
  "kubectl_top: kubectl top pods or nodes."
  (let ((what (top-what call))
        (sort-by (top-sort-by call)))
    (unless (member what '("pods" "nodes") :test #'equal)
      (fail "what is pods or nodes, got ~s" what))
    (unless (or (blank-p sort-by) (member sort-by '("cpu" "memory") :test #'equal))
      (fail "sort_by is cpu or memory, got ~s" sort-by))
    (when (and (equal what "nodes") (or (eq (top-containers call) t) (eq (top-all-namespaces call) t)
                                        (not (blank-p (top-namespace call)))))
      (fail "nodes have no namespace and no containers: leave namespace, all_namespaces and containers out"))
    (run-tool (kubectl-argv
               (list "top" (if (equal what "pods") "pod" "node"))
               (context-args (top-context call))
               (namespace-args (top-namespace call) (top-all-namespaces call) :namespaced (equal what "pods"))
               (selector-args (top-selector call))
               (switch "--containers" (top-containers call))
               (and (not (blank-p sort-by)) (list (format nil "--sort-by=~a" sort-by)))
               (global-args)))))

;;; --- kubectl_contexts --------------------------------------------------------

(defun no-arguments (description)
  "The schema a tool that takes no arguments registers."
  (list :description description
        :parameters (nlk:json-object "type" "object"
                                      "properties" (nlk:json-object))))

(defun current-context ()
  "The kubeconfig's current context, or NIL when it has none."
  (multiple-value-bind (out err status) (funcall *run* (kubectl-argv (list "config" "current-context") (global-args)))
    (declare (ignore err))
    (and (eql status 0) (not (blank-p out)) (nlk:trimmed out))))

(define-tool list-contexts (call)
  "kubectl_contexts: the kubeconfig's context names, the current one and
the ones the section allows marked."
  (declare (ignore call))
  (let* ((argv (kubectl-argv (list "config" "get-contexts" "--output=name") (global-args)))
         (current (current-context))
         (allowed (listed :contexts)))
    (run-tool argv
              :note (if allowed
                        (format nil "The kubectl section allows ~{~a~^, ~}; runs use ~a unless a call names another. * marks the kubeconfig's current context." allowed (first allowed))
                        "The kubectl section lists no contexts, so every run uses the kubeconfig's current context (marked *) and a call may not name another.")
              :report (lambda (out)
                        (format nil "~{~a~^~%~}"
                                (loop for line in (uiop:split-string out :separator '(#\Newline))
                                      for name = (nlk:trimmed line)
                                      when (plusp (length name))
                                        collect (format nil "~:[ ~;*~] ~a~:[~;  (allowed)~]"
                                                        (equal name current) name
                                                        (member name allowed :test #'string=))))))))
