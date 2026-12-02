;;;; cell-test.lisp --- the kubectl cell against a stubbed kubectl CLI.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test installs kubectl or reaches a cluster: every run goes through
;;;; NODECODE-KUBECTL::*RUN*, a stub that records the command line it was
;;;; handed and answers the output the test chose. Under test: the command
;;;; line each tool builds, that Secrets are refused in every spelling before
;;;; anything runs, that the contexts and namespaces the section lists bound
;;;; every run, and that env values, the last-applied annotation and tokens
;;;; never reach an answer.

(in-package #:nodecode.test)

(define-test-slice "kubectl" "KUBECTL-CELL-" :start nodecode-kubectl:start-cell)

(define-cell-lifecycle-tests "kubectl"
  (:help :kubectl)
  (:command "kubectl")
  (:running
   (is (equal '("kubectl") (nodecode-kubectl::setting :command)) "the section's default command is kubectl on PATH")
   (is (= 500 (nodecode-kubectl::setting :max-log-lines)) "five hundred log lines by default")
   (is (nle::find-tool "kubectl_get") "the tools are registered")
   (is (nle::find-tool "kubectl_contexts") "all six"))
  (:stopped
   (is (null (nle::find-tool "kubectl_get")) "and stop takes them back")
   (is (null (nle::find-tool "kubectl_logs")) "every one of them"))
  (:refused ("command" 5)
            ("contexts" 5)
            ("timeout_seconds" 0)
            ("request_timeout" 0)
            ("max_log_lines" 0)
            ("max_output_chars" 10)))

(defvar *kubectl-calls* nil
  "The command lines the stub was handed, newest first.")

(defmacro with-kubectl-cli ((&key (out "") (err "") (status 0) (start '(kubectl-start))) &body body)
  "BODY with the cell started by START and every kubectl run answered by a
stub that records the argv; OUT may be a function of the argv."
  `(let* ((*kubectl-calls* nil)
          (nodecode-kubectl::*run* (lambda (argv)
                                     (push argv *kubectl-calls*)
                                     (let ((out ,out))
                                       (values (if (functionp out) (funcall out argv) out) ,err ,status)))))
     (with-cell-stop (,start)
       ,@body)))

(defun kubectl-call (name arguments)
  "NAME called the way the model calls it, as the text the model reads back."
  (nle::message-content (execute-wire-call "kubectl-call" name arguments)))

(defparameter *kubectl-password* "hunter2-db-password-77"
  "A literal env value the fixtures carry, which no answer may show.")

(defparameter *kubectl-pods-json*
  (substitute #\" #\' (format nil "{'apiVersion':'v1','kind':'List','items':[
 {'apiVersion':'v1','kind':'Pod','metadata':{'name':'web-1','namespace':'shop','annotations':{'kubectl.kubernetes.io/last-applied-configuration':'{\\'kind\\':\\'Secret\\',\\'data\\':{\\'k\\':\\'c2VjcmV0LXZhbHVl\\'}}','team':'web'}},
  'spec':{'containers':[{'name':'app','image':'shop/web:1.2','args':['--db-password=~a'],'readOnly':false,
     'env':[{'name':'DB_PASSWORD','value':'~a'},{'name':'API_KEY','valueFrom':{'secretKeyRef':{'name':'api','key':'key'}}},{'name':'MODE','value':'shop'}]}],
   'initContainers':[{'name':'init','env':[{'name':'INIT_TOKEN','value':'init-token-value-123'}]}]}},
 {'apiVersion':'v1','kind':'Secret','metadata':{'name':'stray'},'data':{'password':'c3RyYXktcGFzc3dvcmQ='},'stringData':{'plain':'plain-secret-text'}}]}"
                               *kubectl-password* *kubectl-password*))
  "A List of a pod carrying a literal env password (also in its args), a
secret reference, an init container's token and the last-applied
annotation, and a stray Secret.")

(defparameter *kubectl-describe*
  (format nil "Name:         web-1~%Namespace:    shop~%Annotations:  kubectl.kubernetes.io/last-applied-configuration: {\"kind\":\"Secret\",\"data\":{\"k\":\"c2VjcmV0LXZhbHVl\"}}~%Containers:~%  app:~%    Image:      shop/web:1.2~%    Args:~%      --db-password=~a~%    Environment:~%      DB_PASSWORD:  ~a~%      API_KEY:      <set to the key 'key' in secret 'api'>  Optional: false~%      CFG:          <set to the key 'mode' of config map 'cfg'>  Optional: false~%      POD_IP:        (v1:status.podIP)~%      CPU_LIMIT:    1 (limits.cpu)~%      MULTI:        first-line~%                    second-line-of-a-value~%      EMPTY:        ~%    Environment Variables from:~%      cfg         ConfigMap  Optional: false~%    Mounts:~%      /var/run/secrets/kubernetes.io/serviceaccount from kube-api-access (ro)~%Events:  <none>~%"
          *kubectl-password* *kubectl-password*)
  "kubectl describe pod text with literal, referenced and spilled env values.")

;;; --- the command lines ---------------------------------------------------------

(deftest kubectl-cell-get-builds-its-command-line ()
  (with-kubectl-cli ()
    (kubectl-call "kubectl_get" "{\"resource\": \"pods\"}")
    (is (equal '("kubectl" "get" "pods" "--request-timeout=30s") (first *kubectl-calls*)) "a plain get is a table in the context's namespace")
    (kubectl-call "kubectl_get" "{\"resource\": \"Pods,Services\", \"names\": [\"web-1\"], \"namespace\": \"shop\", \"selector\": \"tier in (web,api)\", \"field_selector\": \"status.phase=Running\", \"output\": \"wide\", \"show_labels\": true, \"sort_by\": \".metadata.creationTimestamp\"}")
    (is (equal '("kubectl" "get" "pods,services" "web-1" "--namespace=shop" "--selector=tier in (web,api)" "--field-selector=status.phase=Running" "--output=wide" "--show-labels" "--sort-by=.metadata.creationTimestamp" "--request-timeout=30s")
               (first *kubectl-calls*)) "every value rides its flag as one argument, a set-based selector whole")
    (kubectl-call "kubectl_get" "{\"resource\": \"deployments.apps\", \"all_namespaces\": true, \"output\": \"yaml\"}")
    (is (equal '("kubectl" "get" "deployments.apps" "--all-namespaces" "--output=json" "--request-timeout=30s") (first *kubectl-calls*)) "yaml is read from json, so it can be redacted")))

(deftest kubectl-cell-the-other-tools-build-their-command-lines ()
  (with-kubectl-cli ()
    (kubectl-call "kubectl_describe" "{\"resource\": \"pod\", \"name\": \"web-1\", \"namespace\": \"shop\", \"hide_events\": true}")
    (is (equal '("kubectl" "describe" "pod" "web-1" "--namespace=shop" "--show-events=false" "--request-timeout=30s") (first *kubectl-calls*)) "describe one object, events left out")
    (kubectl-call "kubectl_logs" "{\"target\": \"deployment/web\", \"container\": \"app\", \"previous\": true, \"tail\": 50, \"since\": \"2h30m\", \"timestamps\": true}")
    (is (equal '("kubectl" "logs" "deployment/web" "--tail=50" "--limit-bytes=80000" "--container=app" "--previous" "--since=2h30m" "--timestamps" "--request-timeout=30s") (first *kubectl-calls*)) "logs are always tailed and byte-limited")
    (kubectl-call "kubectl_logs" "{\"target\": \"web-1\"}")
    (is (equal '("kubectl" "logs" "web-1" "--tail=500" "--limit-bytes=80000" "--request-timeout=30s") (first *kubectl-calls*)) "the tail defaults to max_log_lines")
    (kubectl-call "kubectl_events" "{\"for\": \"pod/web-1\", \"types\": [\"warning\"], \"namespace\": \"shop\"}")
    (is (equal '("kubectl" "events" "--for=pod/web-1" "--types=Warning" "--namespace=shop" "--request-timeout=30s") (first *kubectl-calls*)) "events for one object, by type")
    (kubectl-call "kubectl_top" "{\"what\": \"pods\", \"containers\": true, \"sort_by\": \"memory\", \"selector\": \"app=web\"}")
    (is (equal '("kubectl" "top" "pod" "--selector=app=web" "--containers" "--sort-by=memory" "--request-timeout=30s") (first *kubectl-calls*)) "top pods per container")
    (kubectl-call "kubectl_top" "{\"what\": \"nodes\"}")
    (is (equal '("kubectl" "top" "node" "--request-timeout=30s") (first *kubectl-calls*)) "top nodes")))

(deftest kubectl-cell-the-section-shapes-every-run ()
  (with-kubectl-cli (:start (kubectl-start "command" (vector "/opt/k8s/kubectl") "request_timeout" 5))
    (kubectl-call "kubectl_get" "{\"resource\": \"nodes\"}")
    (is (equal '("/opt/k8s/kubectl" "get" "nodes" "--request-timeout=5s") (first *kubectl-calls*)) "the command and the request timeout come from the section"))
  (with-kubectl-cli (:start (kubectl-start "kubeconfig" "/nonexistent/kubeconfig"))
    (is (search "does not exist" (kubectl-call "kubectl_get" "{\"resource\": \"pods\"}")) "a kubeconfig that is not there is said")
    (is (null *kubectl-calls*) "before anything runs"))
  (let ((config (uiop:native-namestring (uiop:with-temporary-file (:pathname p :keep t) p))))
    (unwind-protect
         (with-kubectl-cli (:start (kubectl-start "kubeconfig" config))
           (kubectl-call "kubectl_get" "{\"resource\": \"pods\"}")
           (is (equal (list "kubectl" "get" "pods" (format nil "--kubeconfig=~a" config) "--request-timeout=30s") (first *kubectl-calls*)) "a kubeconfig that is there rides --kubeconfig"))
      (uiop:delete-file-if-exists config))))

;;; --- Secrets and the reach-arounds ------------------------------------------

(deftest kubectl-cell-secrets-are-refused-in-every-spelling ()
  (with-kubectl-cli ()
    (dolist (spelling '("secret" "secrets" "Secret" "SECRETS" "secrets.v1" "secret.v1." "secrets.v1.core" "pods,secrets" " pods , Secrets "))
      (is (search "Secrets are never read" (kubectl-call "kubectl_get" (format nil "{\"resource\": ~s}" spelling))) (format nil "get ~s is refused" spelling)))
    (is (search "Secrets are never read" (kubectl-call "kubectl_describe" "{\"resource\": \"Secret\", \"name\": \"db\"}")) "describe refuses them too")
    (is (search "Secrets are never read" (kubectl-call "kubectl_logs" "{\"target\": \"secret/db\"}")) "and logs")
    (is (search "Secrets are never read" (kubectl-call "kubectl_events" "{\"for\": \"secrets.v1/db\"}")) "and events")
    (is (null *kubectl-calls*) "and kubectl never ran")))

(deftest kubectl-cell-no-template-raw-or-flag-reaches-kubectl ()
  (with-kubectl-cli ()
    (is (search "output" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"output\": \"go-template={{.data}}\"}")) "a go-template output is refused")
    (is (search "output" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"output\": \"jsonpath={.items[*].spec}\"}")) "so is jsonpath")
    (is (search "output" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"output\": \"custom-columns=V:.spec.containers[*].env\"}")) "and custom-columns")
    (is (search "sort_by is a field path" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"sort_by\": \"{.data}\"}")) "sort_by is a plain field path")
    (is (search "dash" (kubectl-call "kubectl_get" "{\"resource\": \"--raw=/api/v1/secrets\"}")) "a flag is not a resource")
    (is (search "dash" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"names\": [\"--output=yaml\"]}")) "nor a name")
    (is (search "dash" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"namespace\": \"-A\"}")) "nor a namespace")
    (is (search "dash" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"selector\": \"--all-namespaces\"}")) "nor a selector")
    (is (search "object's name" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"names\": [\"secret/db\"]}")) "a TYPE/NAME cannot hide in names")
    (is (search "resource type" (kubectl-call "kubectl_get" "{\"resource\": \"pods/exec\"}")) "nor a subresource in the type")
    (is (search "DNS label" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"namespace\": \"Shop\"}")) "a namespace is a DNS label")
    (is (search "duration" (kubectl-call "kubectl_logs" "{\"target\": \"web-1\", \"since\": \"yesterday\"}")) "since is a duration")
    (is (search "target's type" (kubectl-call "kubectl_logs" "{\"target\": \"node/worker-1\"}")) "logs read pods and workloads only")
    (is (search "1 to 500" (kubectl-call "kubectl_logs" "{\"target\": \"web-1\", \"tail\": 501}")) "tail is capped by max_log_lines")
    (is (search "Normal and Warning" (kubectl-call "kubectl_events" "{\"types\": [\"Error\"]}")) "event types are Normal and Warning")
    (is (search "nodes have no namespace" (kubectl-call "kubectl_top" "{\"what\": \"nodes\", \"namespace\": \"shop\"}")) "top nodes takes no namespace")
    (is (null *kubectl-calls*) "and kubectl never ran")))

;;; --- where a run goes ------------------------------------------------------------

(deftest kubectl-cell-contexts-bound-every-run ()
  (with-kubectl-cli ()
    (is (search "lists no contexts" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"context\": \"prod\"}")) "with no contexts listed a call may not name one")
    (is (null *kubectl-calls*) "and nothing ran"))
  (with-kubectl-cli (:start (kubectl-start "contexts" (vector "staging" "kind-dev")))
    (kubectl-call "kubectl_get" "{\"resource\": \"pods\"}")
    (is (equal '("kubectl" "get" "pods" "--context=staging" "--request-timeout=30s") (first *kubectl-calls*)) "the first listed context is named on every run")
    (kubectl-call "kubectl_logs" "{\"target\": \"web-1\", \"context\": \"kind-dev\"}")
    (is (member "--context=kind-dev" (first *kubectl-calls*) :test #'equal) "a listed one may be picked")
    (let ((before (length *kubectl-calls*)))
      (is (search "not in the kubectl section's contexts" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"context\": \"prod\"}")) "an unlisted one is refused")
      (is (= before (length *kubectl-calls*)) "before anything runs"))))

(deftest kubectl-cell-namespaces-bound-every-run ()
  (with-kubectl-cli ()
    (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"all_namespaces\": true}")
    (is (equal '("kubectl" "get" "pods" "--all-namespaces" "--request-timeout=30s") (first *kubectl-calls*)) "with no namespaces listed, all of them may be read"))
  (with-kubectl-cli (:start (kubectl-start "namespaces" (vector "shop" "shop-jobs")))
    (kubectl-call "kubectl_get" "{\"resource\": \"pods\"}")
    (is (equal '("kubectl" "get" "pods" "--namespace=shop" "--request-timeout=30s") (first *kubectl-calls*)) "the first listed namespace is named on every run")
    (kubectl-call "kubectl_events" "{\"namespace\": \"shop-jobs\"}")
    (is (member "--namespace=shop-jobs" (first *kubectl-calls*) :test #'equal) "a listed one may be picked")
    (let ((before (length *kubectl-calls*)))
      (is (search "all_namespaces is refused" (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"all_namespaces\": true}")) "all_namespaces is refused")
      (is (search "not in the kubectl section's namespaces" (kubectl-call "kubectl_logs" "{\"target\": \"web-1\", \"namespace\": \"kube-system\"}")) "an unlisted namespace is refused")
      (is (search "all_namespaces is refused" (kubectl-call "kubectl_top" "{\"what\": \"pods\", \"all_namespaces\": true}")) "top too")
      (is (= before (length *kubectl-calls*)) "before anything runs"))))

;;; --- redaction ---------------------------------------------------------------

(deftest kubectl-cell-json-and-yaml-are-redacted ()
  (with-kubectl-cli (:out *kubectl-pods-json*)
    (dolist (output '("json" "yaml"))
      (let ((answer (kubectl-call "kubectl_get" (format nil "{\"resource\": \"pods\", \"output\": ~s}" output))))
        (is (null (search *kubectl-password* answer)) (format nil "~a: the env value is in no answer, args included" output))
        (is (null (search "init-token-value-123" answer)) (format nil "~a: nor an init container's" output))
        (is (null (search "c2VjcmV0LXZhbHVl" answer)) (format nil "~a: nor the last-applied annotation's copy" output))
        (is (null (search "c3RyYXktcGFzc3dvcmQ=" answer)) (format nil "~a: nor a stray Secret's data" output))
        (is (null (search "plain-secret-text" answer)) (format nil "~a: nor its stringData" output))
        (is (search "secretKeyRef" answer) (format nil "~a: a reference is kept" output))
        (is (null (search (if (equal output "json") "\"value\": \"shop\"" "value: \"shop\"") answer)) (format nil "~a: a short env value is redacted where it sits" output))
        (is (search (if (equal output "json") "\"namespace\": \"shop\"" "namespace: \"shop\"") answer) (format nil "~a: and is not scrubbed from everywhere else" output))
        (is (search "shop/web:1.2" answer) (format nil "~a: and the rest of the object is there" output))))
    (let ((answer (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"output\": \"yaml\"}")))
      (is (search (format nil "kind: \"List\"~%items:~%  - apiVersion: \"v1\"") answer) "yaml is block yaml")
      (is (search "readOnly: false" answer) "false stays false")
      (is (search "value: \"[redacted]\"" answer) "and the env value reads redacted"))
    (let ((answer (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"output\": \"json\"}")))
      (is (search "\"readOnly\": false" answer) "json keeps its booleans")
      (is (search "\"value\": \"[redacted]\"" answer) "and reads the env value redacted")))
  (with-kubectl-cli (:out "not json at all, env DB_PASSWORD=hunter2")
    (let ((answer (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"output\": \"json\"}")))
      (is (search "withheld" answer) "output that cannot be read as json is withheld")
      (is (null (search "hunter2" answer)) "never shown raw")))
  (with-kubectl-cli (:out *kubectl-pods-json* :status 1 :err "Error from server (NotFound): pods \"gone\" not found")
    (let ((answer (kubectl-call "kubectl_get" "{\"resource\": \"pods\", \"names\": [\"web-1\", \"gone\"], \"output\": \"json\"}")))
      (is (null (search *kubectl-password* answer)) "a run that half failed is redacted too")
      (is (search "NotFound" answer) "with its error"))))

(deftest kubectl-cell-describe-keeps-references-and-redacts-values ()
  (with-kubectl-cli (:out *kubectl-describe*)
    (let ((answer (kubectl-call "kubectl_describe" "{\"resource\": \"pod\", \"name\": \"web-1\"}")))
      (is (null (search *kubectl-password* answer)) "the literal value is redacted, and scrubbed from the args beside it")
      (is (search "DB_PASSWORD:  [redacted]" answer) "the entry stays, its value gone")
      (is (search "<set to the key 'key' in secret 'api'>" answer) "a Secret reference is kept")
      (is (search "<set to the key 'mode' of config map 'cfg'>" answer) "a ConfigMap reference is kept")
      (is (search "(v1:status.podIP)" answer) "a field reference is kept")
      (is (search "1 (limits.cpu)" answer) "a resource reference is kept")
      (is (null (search "first-line" answer)) "a literal is redacted")
      (is (search "CPU_LIMIT:    1 (limits.cpu)" answer) "a resource reference is kept as written")
      (is (null (search "second-line-of-a-value" answer)) "and so is a value spilling onto the next line")
      (is (null (search "c2VjcmV0LXZhbHVl" answer)) "the last-applied annotation is redacted")
      (is (search "cfg         ConfigMap" answer) "the env-from list is not an Environment block")
      (is (search "/var/run/secrets/kubernetes.io/serviceaccount" answer) "and the rest is as kubectl wrote it"))))

(deftest kubectl-cell-tokens-are-redacted-from-logs-and-errors ()
  (let ((jwt "eyJhbGciOiJSUzI1NiJ9.eyJzdWIiOiJzeXN0ZW06c2EifQ.c2lnbmF0dXJlLXBhcnQ"))
    (with-kubectl-cli (:out (format nil "boot ok~%token=~a~%Authorization: Bearer abc123opaque~%" jwt) :err (format nil "warn: Bearer ~a" jwt))
      (let ((answer (kubectl-call "kubectl_logs" "{\"target\": \"web-1\"}")))
        (is (null (search jwt answer)) "a JSON Web Token in the logs is redacted")
        (is (null (search "abc123opaque" answer)) "and a Bearer credential")
        (is (search "boot ok" answer) "the rest of the logs stays")
        (is (search "[redacted token]" answer) "saying where one was")))))

;;; --- contexts and the command -----------------------------------------------

(deftest kubectl-cell-contexts-lists-names-and-marks ()
  (with-kubectl-cli (:out (lambda (argv) (if (member "current-context" argv :test #'equal) (format nil "kind-dev~%") (format nil "kind-dev~%prod~%")))
                     :start (kubectl-start "contexts" (vector "kind-dev")))
    (let ((answer (kubectl-call "kubectl_contexts" "{}")))
      (is (equal '("kubectl" "config" "get-contexts" "--output=name" "--request-timeout=30s") (first *kubectl-calls*)) "the names come from config get-contexts")
      (is (search "* kind-dev  (allowed)" answer) "the current one is marked, and the allowed one")
      (is (search "  prod" answer) "an unlisted one is shown plain")
      (is (null (search "prod  (allowed)" answer)) "and not as allowed"))))

(deftest kubectl-cell-the-command-says-the-version-and-context ()
  (with-kubectl-cli (:out (lambda (argv) (if (member "current-context" argv :test #'equal)
                                             (format nil "kind-dev~%")
                                             "{\"clientVersion\": {\"gitVersion\": \"v1.37.3\"}}")))
    (let ((answer (nodecode-kubectl::run-command "" nil)))
      (is (search "kubectl v1.37.3 (client)" answer) "the client version")
      (is (search "current context (kind-dev)" answer) "and the context runs use")
      (is (search "namespaces: any" answer) "and the namespaces")
      (is (member "--client" (second *kubectl-calls*) :test #'equal) "nothing reaches the cluster")
      (is (search "takes nothing" (nodecode-kubectl::run-command "apply" nil)) "and it takes no word")))
  (with-kubectl-cli (:status 127 :err "kubectl could not be run")
    (is (search "exit 127" (nodecode-kubectl::run-command "" nil)) "a missing CLI is said")))

(deftest kubectl-cell-a-cli-that-is-not-installed-answers-words ()
  (with-kubectl-cli ()
    (multiple-value-bind (out err status)
        (nodecode-kubectl::run-cli '("kubectl-not-installed-in-this-image" "version"))
      (declare (ignore out))
      (is (eql 127 status) "a shell's answer for a command it cannot find")
      (is (search "Install kubectl" err) "names the install"))
    (setf nodecode-kubectl::*run* (lambda (argv) (push argv *kubectl-calls*) (values "" "" :timeout)))
    (is (search "passed timeout_seconds" (kubectl-call "kubectl_get" "{\"resource\": \"pods\"}")) "a run past its timeout is said")))

(deftest kubectl-cell-the-manual-says-read-only-and-secrets ()
  (with-kubectl-cli ()
    (let ((text (cddr (assoc :kubectl nle::*help-topics*))))
      (is (search "kubectl_describe" text) "the tools are named")
      (is (search "Nothing here changes the cluster" text) "the manual says it only reads")
      (is (search "Secrets are refused" text) "and that Secrets are refused"))))

(deftest kubectl-cell-scrub-ends-when-a-secret-is-inside-the-mark ()
  (is (equal "x [redacted] y" (nodecode-kubectl::scrub "x redact y" '("redact"))) "a secret inside the mark is replaced once")
  (is (equal "a [redacted] b [redacted]" (nodecode-kubectl::scrub "a red b red" '("red"))) "a short one is replaced every time, without looping")
  (is (equal "x [redacted] y" (nodecode-kubectl::scrub "x redacted y" '("redacted"))) "and the mark itself does not loop"))
