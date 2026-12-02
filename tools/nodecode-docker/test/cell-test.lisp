;;;; cell-test.lisp --- the docker cell against a stubbed docker CLI.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test needs Docker: every run goes through NODECODE-DOCKER::*RUN*, a
;;;; stub that records the command line and environment it was handed and
;;;; answers what the test chose for that subcommand. Under test: the command
;;;; lines each tool builds, that no value can become a flag, that Env values
;;;; and credentials in commands, health checks, labels and logs never reach
;;;; an answer, and how a missing CLI or daemon reads.

(in-package #:nodecode.test)

(define-test-slice "docker" "DOCKER-CELL-" :start nodecode-docker:start-cell)

(define-cell-lifecycle-tests "docker"
  (:help :docker)
  (:command "docker")
  (:running
   (is (equal '("docker") (nodecode-docker::setting :command)) "the section's default command is docker on PATH")
   (is (= 200 (nodecode-docker::setting :default-log-lines)) "two hundred log lines by default")
   (is (nle::find-tool "docker_ps") "the tools are registered")
   (is (nle::find-tool "docker_compose_ps") "all six"))
  (:stopped
   (is (null (nle::find-tool "docker_ps")) "and stop takes them back"))
  (:refused ("command" 5)
            ("timeout_seconds" 0)
            ("default_log_lines" 0)
            ("max_log_lines" 0)))

(defvar *docker-calls* nil
  "(ARGV ENVIRONMENT) of every run the stub saw, newest first.")

(defmacro with-docker-cli ((&key (start '(docker-start))) routes &body body)
  "BODY with the cell started by START and every docker run answered by the
first of ROUTES, (WORD FORM), whose WORD is among the argv's words; FORM
answers (values STDOUT STDERR STATUS)."
  `(let* ((*docker-calls* nil)
          (nodecode-docker::*run*
            (lambda (argv environment)
              (push (list argv environment) *docker-calls*)
              (cond ,@(loop for (word form) in routes
                            collect `((member ,word argv :test #'equal) ,form))
                    (t (values "" "unexpected" 1))))))
     (with-cell-stop (,start)
       ,@body)))

(defun docker-call (name arguments)
  "NAME called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "docker-call" name arguments)))

(defun docker-argvs ()
  "The command lines the stub saw, oldest first."
  (reverse (mapcar #'first *docker-calls*)))

(defun q (text)
  "TEXT with ' as \", so JSON reads in a Lisp string."
  (substitute #\" #\' text))

(defparameter *docker-env*
  (q "['PATH=/usr/local/bin:/usr/bin','DB_PASSWORD=hunter2hunter2','API_TOKEN=tok-abc-123','NODE_VERSION=20.11.1','APP_MODE=production','DATABASE_URL=postgres://app:pgsecret99@db:5432/shop','EMPTY=']")
  "The Env a stubbed container carries: plain names, credential names, and a
URL with a password.")

(defparameter *docker-inspect*
  (q (format nil "[{'Id':'3f2a9c1b0d4e5f60718293a4b5c6d7e8f90a1b2c3d4e5f60718293a4b5c6d7e8','Name':'/shop-web-1','Path':'/app/run','Args':['--api-key','sk-live-123456','--db=postgres://app:pgsecret99@db:5432/shop','--port','8080'],
'State':{'Status':'running','Running':true,'ExitCode':0,'StartedAt':'2026-12-01T10:00:00Z','Health':{'Status':'healthy'}},
'Image':'sha256:aaaabbbbccccddddeeeeffff0000111122223333444455556666777788889999','RestartCount':2,
'Config':{'Image':'shop/web:1.4','User':'app','Env':~a,'Healthcheck':{'Test':['CMD','curl','-H','Authorization: Bearer hc-token-777','http://localhost/health']},
'Labels':{'com.docker.compose.project':'shop','traefik.http.middlewares.admin.basicauth.users':'admin:$apr1$xyzsalt$hashhash'}},
'HostConfig':{'RestartPolicy':{'Name':'unless-stopped'},'Memory':536870912,'NanoCpus':1500000000},
'Mounts':[{'Type':'volume','Name':'shop_data','Destination':'/data','RW':true}],
'NetworkSettings':{'Ports':{'8080/tcp':[{'HostIp':'127.0.0.1','HostPort':'18080'}]},'Networks':{'shop_default':{'IPAddress':'172.18.0.3'}}}}]" *docker-env*))
  "docker inspect of one container with credentials in Env, Args, its health
check, a URL and a label.")

(defparameter +docker-secrets+
  '("hunter2hunter2" "tok-abc-123" "production" "pgsecret99" "sk-live-123456" "hc-token-777" "$apr1$xyzsalt$hashhash")
  "Every credential the stubbed container carries.")

(defun docker-leaks (answer)
  "The stubbed credentials ANSWER shows."
  (remove-if-not (lambda (secret) (search secret answer)) +docker-secrets+))

(defun inspect-route (argv)
  "What the stub answers an inspect: the Env alone for the --format run the
logs and inspect tools make first, the whole object otherwise."
  (if (member "--format={{json .Config.Env}}" argv :test #'equal)
      (values *docker-env* "" 0)
      (values *docker-inspect* "" 0)))

;;; --- command lines ---------------------------------------------------------------

(deftest docker-cell-ps-builds-its-command-line ()
  (with-docker-cli () (("ps" (values (q (format nil "{'ID':'3f2a9c1b0d4e5f60','Names':'shop-web-1','Image':'shop/web:1.4','State':'running','Status':'Up 2 hours (healthy)','Ports':'127.0.0.1:18080->8080/tcp','Command':'\\'/app/run --password=hunter2hunter2\\''}~%not json~%{'ID':'9b8a7c6d5e4f','Names':'old','Image':'alpine','State':'exited','Status':'Exited (0) 3 days ago','Command':'sh'}")) "" 0)))
    (let ((answer (docker-call "docker_ps" "{\"all\": true, \"filters\": [\"status=exited\", \"Name=web\"]}")))
      (is (equal '("docker" "ps" "--no-trunc" "--format={{json .}}" "--all" "--filter=status=exited" "--filter=name=web") (first (docker-argvs))) "one ps, every filter its own argument")
      (is (search "2 containers" answer) "both containers counted")
      (is (search "- shop-web-1 (3f2a9c1b0d4e)  shop/web:1.4  running - Up 2 hours (healthy)  ports 127.0.0.1:18080->8080/tcp" answer) "a container reads as one line")
      (is (search "--password=[redacted]" answer) "the command's credential is redacted")
      (is (null (search "hunter2hunter2" answer)) "and its value is nowhere"))))

(deftest docker-cell-no-value-becomes-a-flag ()
  (with-docker-cli () (("ps" (values "" "" 0)) ("logs" (values "" "" 0)) ("inspect" (values "[]" "" 0)))
    (dolist (call '(("docker_ps" "{\"filters\": [\"--privileged=true\"]}")
                    ("docker_ps" "{\"filters\": [\"status=-x\"]}")
                    ("docker_ps" "{\"filters\": [\"format={{.ID}}\"]}")
                    ("docker_logs" "{\"container\": \"--follow\"}")
                    ("docker_logs" "{\"container\": \"web\", \"since\": \"-1h\"}")
                    ("docker_inspect" "{\"target\": \"-f\"}")
                    ("docker_inspect" "{\"target\": \"web;id\"}")
                    ("docker_inspect" "{\"target\": \"-q\", \"type\": \"image\"}")
                    ("docker_stats" "{\"containers\": [\"--all\"]}")
                    ("docker_compose_ps" "{\"project\": \"Shop;rm\"}")))
      (let ((answer (docker-call (first call) (second call))))
        (is (search "must" answer) (format nil "~a ~a is refused with words" (first call) (second call)))))
    (is (null *docker-calls*) "and nothing ran")))

(deftest docker-cell-context-and-host-ride-every-run ()
  (with-docker-cli (:start (docker-start "context" "remote" "host" "ssh://ops@build.example.com")) (("images" (values "" "" 0)))
    (docker-call "docker_images" "{\"filters\": [\"dangling=true\"]}")
    (destructuring-bind (argv environment) (first *docker-calls*)
      (is (equal '("docker" "--context=remote" "images" "--format={{json .}}" "--filter=dangling=true") argv) "the context is a global flag")
      (is (equal '("DOCKER_HOST=ssh://ops@build.example.com") environment) "the host rides the environment"))))

;;; --- redaction ---------------------------------------------------------------------

(deftest docker-cell-inspect-redacts-every-credential ()
  (with-docker-cli () (("inspect" (multiple-value-call #'values (inspect-route (first (first *docker-calls*))))))
    (let ((answer (docker-call "docker_inspect" "{\"target\": \"shop-web-1\"}")))
      (is (search "container shop-web-1 (id 3f2a9c1b0d4e), image shop/web:1.4 (aaaabbbbcccc)" answer) "the summary names the container")
      (is (search "health healthy, restarts 2" answer) "its state")
      (is (search "DB_PASSWORD=[redacted]" answer) "an Env value is redacted, its name kept")
      (is (search "APP_MODE=[redacted]" answer) "every Env value, not only credential names")
      (is (search "PATH=/usr/local/bin:/usr/bin" answer) "PATH is shown")
      (is (search "NODE_VERSION=20.11.1" answer) "and a version")
      (is (search "command: /app/run --api-key [redacted]" answer) "a bare credential flag's value is redacted")
      (is (search "--db=postgres://app:[redacted]@db:5432/shop" answer) "a URL's password is redacted")
      (is (search "8080/tcp -> 127.0.0.1:18080" answer) "ports read")
      (is (search "traefik.http.middlewares.admin.basicauth.users=[redacted]" answer) "a credential label's value is redacted")
      (is (null (docker-leaks answer)) "no credential is anywhere in the summary"))
    (let ((answer (docker-call "docker_inspect" "{\"target\": \"shop-web-1\", \"raw\": true}")))
      (is (search "\"Healthcheck\"" answer) "raw answers the whole object")
      (is (search "Authorization: [redacted] [redacted]" answer) "a health check's header is redacted")
      (is (null (docker-leaks answer)) "and no credential is anywhere in it"))))

(deftest docker-cell-image-inspect-redacts-env ()
  (with-docker-cli () (("inspect" (values (q "[{'Id':'sha256:0123456789abcdef','RepoTags':['shop/web:1.4'],'Config':{'Env':['PATH=/bin','STRIPE_KEY=sk_test_abcdef12'],'Cmd':['run','--token=tok-in-image-99']}}]") "" 0)))
    (let ((answer (docker-call "docker_inspect" "{\"target\": \"ghcr.io/shop/web:1.4@sha256:0123\", \"type\": \"image\"}")))
      (is (equal '("docker" "inspect" "--type=image" "ghcr.io/shop/web:1.4@sha256:0123") (first (docker-argvs))) "an image reference is taken whole")
      (is (search "STRIPE_KEY=[redacted]" answer) "the image's Env value is redacted")
      (is (search "--token=[redacted]" answer) "and its command's token")
      (is (null (or (search "sk_test_abcdef12" answer) (search "tok-in-image-99" answer))) "neither value is anywhere"))))

(deftest docker-cell-logs-scrub-the-containers-own-secrets ()
  (with-docker-cli () (("inspect" (inspect-route (first (first *docker-calls*))))
                       ("logs" (values (format nil "boot: connecting with hunter2hunter2~%GET /x token: abcd1234efgh~%dsn postgres://app:pgsecret99@db/shop~%ready on 8080~%")
                                       (format nil "warn: retry with tok-abc-123~%") 0)))
    (let ((answer (docker-call "docker_logs" "{\"container\": \"shop-web-1\", \"since\": \"10m\", \"timestamps\": true}")))
      (is (equal '("docker" "logs" "--tail=200" "--since=10m" "--timestamps" "shop-web-1") (second (docker-argvs))) "logs runs after the Env is read, the default tail")
      (is (search "ready on 8080" answer) "the log is there")
      (is (search "--- the container's stderr ---" answer) "with the container's stderr")
      (is (search "connecting with [redacted]" answer) "the container's own password is scrubbed from its log")
      (is (search "token: [redacted]" answer) "a token the log names is redacted")
      (is (null (or (docker-leaks answer) (search "abcd1234efgh" answer))) "no credential is anywhere"))))

(deftest docker-cell-log-tail-is-capped ()
  (with-docker-cli (:start (docker-start "max_log_lines" 50)) (("logs" (values "line" "" 0)) ("inspect" (values "[]" "" 0)))
    (let ((answer (docker-call "docker_logs" "{\"container\": \"web\", \"tail\": 5000}")))
      (is (search "above the docker section's ceiling of 50" answer) "a tail above the ceiling is refused")
      (is (null *docker-calls*) "before anything runs"))
    (docker-call "docker_logs" "{\"container\": \"web\"}")
    (is (equal "--tail=50" (third (second (docker-argvs)))) "the default tail never passes the ceiling")))

(deftest docker-cell-redaction-patterns ()
  (is (equal "postgres://u:[redacted]@h:5432/db" (nodecode-docker::redact-text "postgres://u:p4ssw0rd@h:5432/db")) "a URL's password")
  (is (equal "https://example.com/a:b" (nodecode-docker::redact-text "https://example.com/a:b")) "a URL without one is left")
  (is (equal "{\"password\": \"[redacted]\", \"user\": \"ann\"}" (nodecode-docker::redact-text "{\"password\": \"s3cr3t\", \"user\": \"ann\"}")) "a JSON credential member")
  (is (equal "-H X-Api-Key: [redacted]" (nodecode-docker::redact-text "-H X-Api-Key: k-123")) "a credential header")
  (is (equal "curl -H 'X: Bearer [redacted]'" (nodecode-docker::redact-text "curl -H 'X: Bearer abc.def'")) "a standalone Bearer token")
  (is (equal "PWD=/srv/app" (nodecode-docker::redact-text "PWD=/srv/app")) "PWD is a folder, not a password")
  (is (equal "x [redacted] y" (nodecode-docker::redact-text "x [redacted] y")) "redaction is stable")
  (is (equal '("--token" "[redacted]" "--port" "80") (nodecode-docker::redact-args '("--token" "t-1" "--port" "80"))) "a bare credential flag's next word"))

(deftest docker-cell-scrub-never-loops ()
  (is (equal "a [redacted] red" (nodecode-docker::scrub "a redact red" '("redact" "red"))) "a secret that [redacted] contains is scrubbed once, one under four characters left")
  (is (equal "[redacted] and [redacted]" (nodecode-docker::scrub "edacted1 and hunter2hunter2" '("edacted1" "hunter2hunter2" "edac"))) "one pass: a replacement is never searched again")
  (is (equal "[redacted][redacted]" (nodecode-docker::scrub "redactredact" '("redact"))) "back to back, no loop"))

;;; --- failures read as words ------------------------------------------------------

(deftest docker-cell-a-missing-cli-is-words ()
  (with-cell-stop ((docker-start "command" (vector "/nonexistent/docker-cli")))
    (let ((answer (docker-call "docker_ps" "{}")))
      (is (search "exit 127 (docker could not be run here)" answer) "a missing CLI is said")
      (is (search "Install the Docker CLI" answer) "with where to get it"))))

(deftest docker-cell-a-stopped-daemon-is-words ()
  (with-docker-cli () (("ps" (values "" "Cannot connect to the Docker daemon at unix:///var/run/docker.sock. Is the docker daemon running?" 1))
                       ("version" (values (q "{'Client':{'Version':'29.0.1'},'Server':null}") "Cannot connect to the Docker daemon at unix:///var/run/docker.sock. Is the docker daemon running?" 1)))
    (let ((answer (docker-call "docker_ps" "{}")))
      (is (search "exit 1 (the command failed)" answer) "the failure is said")
      (is (search "hint: no Docker daemon answered" answer) "with what to do"))
    (is (search "Docker client 29.0.1, but no daemon answered" (nodecode-docker::run-command "" nil)) "/docker says so too")))

(deftest docker-cell-version-command ()
  (with-docker-cli () (("version" (values (q "{'Client':{'Version':'29.0.1'},'Server':{'Version':'29.0.1','Os':'linux','Arch':'amd64'}}") "" 0)))
    (is (equal "Docker client 29.0.1, daemon 29.0.1 (linux/amd64)" (nodecode-docker::run-command "" nil)) "/docker answers both versions")
    (is (search "/docker takes nothing" (nodecode-docker::run-command "rm -f web" nil)) "and takes no arguments")))

;;; --- stats, images, compose ----------------------------------------------------

(deftest docker-cell-stats-and-images-read ()
  (with-docker-cli () (("stats" (values (q "{'ID':'3f2a9c1b0d4e','Name':'shop-web-1','CPUPerc':'0.52%','MemUsage':'48MiB / 512MiB','MemPerc':'9.38%','NetIO':'1.2kB / 3.4kB','BlockIO':'0B / 4kB','PIDs':'7'}") "" 0))
                       ("images" (values (q "{'ID':'sha256:0123456789abcdef0123','Repository':'shop/web','Tag':'1.4','Size':'182MB','CreatedSince':'2 days ago'}") "" 0)))
    (let ((answer (docker-call "docker_stats" "{\"containers\": [\"shop-web-1\"]}")))
      (is (equal '("docker" "stats" "--no-stream" "--no-trunc" "--format={{json .}}" "shop-web-1") (first (docker-argvs))) "one reading, never a stream")
      (is (search "- shop-web-1 (3f2a9c1b0d4e)  cpu 0.52%  mem 48MiB / 512MiB (9.38%)" answer) "a container's reading"))
    (let ((answer (docker-call "docker_images" "{}")))
      (is (search "- shop/web:1.4 (0123456789ab)  182MB  2 days ago" answer) "an image reads as one line"))))

(deftest docker-cell-compose-lists-projects-then-services ()
  (with-docker-cli () (("ls" (values (q "[{'Name':'shop','Status':'running(2)','ConfigFiles':'/srv/shop/compose.yaml'},{'Name':'old','Status':'exited(1)','ConfigFiles':''}]") "" 0))
                       ("ps" (values (q (format nil "{'Service':'web','Name':'shop-web-1','State':'running','Status':'Up 2 hours','Health':'healthy','Publishers':[{'URL':'127.0.0.1','TargetPort':8080,'PublishedPort':18080,'Protocol':'tcp'},{'URL':'','TargetPort':9000,'PublishedPort':0,'Protocol':'tcp'}]}~%{'Service':'db','Name':'shop-db-1','State':'running','Status':'Up 2 hours','Health':'','Publishers':[]}")) "" 0)))
    (let ((answer (docker-call "docker_compose_ps" "{}")))
      (is (equal '("docker" "compose" "ls" "--all" "--format=json") (first (docker-argvs))) "no project lists the projects")
      (is (search "2 compose projects" answer) "both")
      (is (search "- shop  running(2)  /srv/shop/compose.yaml" answer) "with status and config"))
    (let ((answer (docker-call "docker_compose_ps" "{\"project\": \"shop\"}")))
      (is (equal '("docker" "compose" "--project-name=shop" "ps" "--all" "--format=json") (second (docker-argvs))) "a project lists its containers")
      (is (search "- web: shop-web-1  running - Up 2 hours  health healthy  ports 127.0.0.1:18080->8080/tcp" answer) "a service reads with its published port")
      (is (search "- db: shop-db-1  running - Up 2 hours" answer) "and one without"))))

;;; --- review regressions: bare flags, quoted values, blanks, the clip ----------

(deftest docker-cell-bare-credential-flags-are-redacted-everywhere ()
  (with-docker-cli () (("ps" (values (q (format nil "{'ID':'1a2b3c4d5e6f','Names':'cache','Image':'redis:7','State':'running','Status':'Up','Command':'\\'redis-server --requirepass s3cr3tRedis --port 6379\\''}~%{'ID':'2b3c4d5e6f70','Names':'app','Image':'app:1','State':'running','Status':'Up','Command':'\\'myapp --password mypass1234 -v --api-key tok123456\\''}")) "" 0)))
    (let ((answer (docker-call "docker_ps" "{}")))
      (is (search "redis-server --requirepass [redacted] --port 6379" answer) "docker_ps redacts a space-separated --requirepass value")
      (is (search "myapp --password [redacted] -v --api-key [redacted]" answer) "and --password and --api-key, other flags kept")
      (is (null (or (search "s3cr3tRedis" answer) (search "mypass1234" answer) (search "tok123456" answer))) "no flag value is anywhere")))
  (is (equal "sh -c 'redis-server --requirepass [redacted]'" (nodecode-docker::redact-text "sh -c 'redis-server --requirepass hunter22'")) "inside a shell string")
  (is (equal '("sh" "-c" "redis-server --requirepass [redacted] --appendonly yes") (nodecode-docker::redact-args '("sh" "-c" "redis-server --requirepass hunter22 --appendonly yes"))) "and inside one CMD-SHELL argument")
  (is (equal "--password --verbose" (nodecode-docker::redact-text "--password --verbose")) "a next word that is a flag is left"))

(deftest docker-cell-quoted-values-are-redacted-whole ()
  (is (equal "password=\"[redacted]\" next" (nodecode-docker::redact-text "password=\"my secret phrase\" next")) "a double-quoted value with blanks")
  (is (equal "token='[redacted]'" (nodecode-docker::redact-text "token='two words'")) "a single-quoted one")
  (is (equal "{\"api_key\": \"[redacted]\", \"n\": 1}" (nodecode-docker::redact-text "{\"api_key\": \"a b \\\" c\", \"n\": 1}")) "an escaped quote does not end it")
  (is (equal "--password '[redacted]' -x" (nodecode-docker::redact-text "--password 'a long phrase' -x")) "a quoted bare flag value")
  (is (equal "Authorization: [redacted]   [redacted]" (nodecode-docker::redact-text "Authorization: Bearer   tok-abc")) "several blanks after Bearer in a named value")
  (is (equal "x Bearer 	 [redacted]" (nodecode-docker::redact-text "x Bearer 	 tok-abc")) "and after a standalone Bearer"))

(deftest docker-cell-scrub-runs-before-the-clip ()
  (let ((filler (make-string 494 :initial-element #\a)))
    (with-docker-cli (:start (docker-start "max_output_chars" 500))
        (("inspect" (inspect-route (first (first *docker-calls*))))
         ("logs" (values (format nil "~ahunter2hunter2 and more after the cut~%" filler) (format nil "~atok-abc-123~%" filler) 0)))
      (let ((answer (docker-call "docker_logs" "{\"container\": \"shop-web-1\"}")))
        (is (search "cut at 500" answer) "the log is clipped")
        (is (null (search "hunter" answer)) "a secret straddling the cut leaks no prefix")
        (is (null (search "tok-a" answer)) "nor one in stderr")))))

(deftest docker-cell-every-url-password-in-a-variable-is-scrubbed ()
  (is (equal '("firstpw11" "secondpw22") (nodecode-docker::env-secrets '("REPLICAS=postgres://a:firstpw11@h1/db,postgres://b:secondpw22@h2/db"))) "every DSN's password in one variable"))
