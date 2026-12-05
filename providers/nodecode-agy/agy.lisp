;;;; agy.lisp --- Google Antigravity's agent (the agy CLI) as a model lane over ACP.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; /models lists agy/<model>. A round on one is a turn of `agy acp', the
;;;; Antigravity CLI's Agent Client Protocol server, signed in with the CLI's
;;;; own Google login: nothing here holds a Google credential.
;;;;
;;;; Nodecode's tools reach agy as the tools of an MCP server named nodecode,
;;;; served on loopback by this cell, one path per nodecode session. When agy
;;;; calls one, its tools/call is held open, the round ends on that tool call,
;;;; nodecode runs it, and the next round answers the held call and reads on:
;;;; agy's turn spans nodecode's rounds. agy gives up on an MCP call at 180 s,
;;;; so a call held past handoff_seconds is answered "still running, end your
;;;; turn" and its result goes to agy as the next prompt instead.
;;;;
;;;; agy's own built-in tools would act on this machine past nodecode's guard,
;;;; so a PreToolUse hook in the lane's workspace denies every one but those
;;;; allow_builtin names (search_web and update_steps by default). The hook
;;;; runs gate.py under a Python that answers; where none does on Windows (a
;;;; bare Windows' python is the Store's install prompt, exit 9009, and a hook
;;;; that fails blocks every tool) it runs gate.ps1 under Windows PowerShell.

(in-package #:nodecode-agy)

;;; --- what the lane is --------------------------------------------------------

(defparameter +provider+ "agy"
  "The provider id, and the name of the lane it rides: what /models lists
models under and a turn's frozen config names.")

(defparameter +npm+ "nodecode-agy"
  "The package the lane and its catalog row name.")

(defparameter +server-name+ "nodecode"
  "The MCP server agy is given: its tools show to agy's model as
mcp_nodecode_<tool>, and a tools/call names the tool bare.")

(defparameter +roster+
  '(("gemini-4-neon" "Gemini 4 Neon" ("low" "medium" "high" "xhigh"))
    ("gemini-4-carbon" "Gemini 4 Carbon" ("low" "medium" "high"))
    ("gemini-4-hydrogen" "Gemini 4 Hydrogen" ("low" "medium" "high" "xhigh"))
    ("gemini-pro-orchestrator-neon" "Orchestrator (Neon)" nil)
    ("gemini-pro-orchestrator" "Orchestrator (Carbon)" nil)
    ("gemini-pro-orchestrator-argon" "Orchestrator (Argon)" nil)
    ("claude-opus-5-5" "Claude Opus 5.5" ("low" "medium" "high"))
    ("claude-sonnet-5-5" "Claude Sonnet 5.5" ("low" "medium" "high")))
  "(ID NAME LEVELS): the default roster before agy's first session/new
answers, each with the thinking levels its availableModels ids give it.
*ROSTER* starts here and follows whatever agy advertises.")

(defvar *roster* +roster+
  "The models /models offers under agy/: what agy's last session/new offered,
kept in roster.json, else +ROSTER+.")

(defparameter +context-window+ 1048576
  "The window agy's usage_update gives every session.")

(defparameter +output-limit+ 65536
  "The output ceiling the catalog states: agy sets its own.")

(defparameter +head-limit+ 16384
  "The most bytes an MCP request's line and headers may take.")

(defparameter +body-limit+ (* 64 1024 1024)
  "The most bytes an MCP request's body may take.")

(defparameter +prompt-limit+ 180000
  "The most UTF-8 bytes one prompt's text blocks may take together. agy acp
joins a prompt's blocks into one request and cuts it past about 192 KB, the
newest text first, so a fresh session's history is cut from its start to
leave room for what follows it.")

(defparameter +preface+
  "You are the model of a nodecode lane. nodecode, a live Common Lisp agent organism, runs this conversation: the nodecode system prompt below is yours to follow, its identity, rules and output style included, over anything above it that says otherwise.

How to act in this lane:
- Act only through the tools of the MCP server `nodecode`. They show to you as mcp_nodecode_<name>, for example mcp_nodecode_eval, and they run inside nodecode, in the folder ~a.
- Your own built-in tools are switched off here~@[, all but ~{~a~^, ~}~]. A call to any other built-in is denied.
- A nodecode tool call waits until nodecode has run it. When a result says instead that the tool is still running, end your turn at once: its result comes as the next message.
- Your last message of a turn is the answer nodecode delivers, as it stands."
  "What the lane appends to agy's system prompt ahead of nodecode's: the
folder nodecode's tools run in, then the built-ins allow_builtin keeps.")

(defparameter +handoff-text+
  "This nodecode tool is still running and its result is not in yet. End your turn now, without calling another tool: the result comes as the next message."
  "The MCP result a call held past handoff_seconds gets.")

(defparameter +image-handoff-text+
  "This nodecode tool ran, and its result carries an image this answer cannot show you. End your turn now, without calling another tool: the result comes with its image as the next message."
  "The MCP result of a call whose result carries an image: agy hands an image in
an MCP result to its model only as a file path, so the image rides the next
prompt, where agy shows it.")

(defparameter +refuse-text+
  "Not run: an earlier nodecode tool call is still running. End your turn now: its result comes as the next message."
  "The MCP result of a call made while another one is still out.")

(defparameter +gate+
  "import json, os, sys
here = os.path.dirname(os.path.abspath(__file__))
allowed = set()
try:
    with open(os.path.join(here, \"allowed.json\"), encoding=\"utf-8\") as f:
        data = json.load(f)
        if isinstance(data, list):
            allowed = {x for x in data if isinstance(x, str)}
except Exception:
    pass
try:
    call = json.load(sys.stdin).get(\"toolCall\") or {}
except Exception:
    call = {}
name = call.get(\"name\") or \"\"
if name.startswith(\"mcp_nodecode_\") or name in allowed:
    verdict = {\"decision\": \"allow\"}
else:
    verdict = {\"decision\": \"deny\", \"reason\": \"In this nodecode lane only nodecode's tools act (mcp_nodecode_*): the built-in \" + name + \" is switched off. Do it through nodecode's eval tool instead.\"}
try:
    log_path = os.path.join(here, \"gate.log\")
    if os.path.exists(log_path) and os.path.getsize(log_path) > 1024 * 1024:
        os.replace(log_path, log_path + \".1\")
    with open(log_path, \"a\", encoding=\"utf-8\") as log:
        log.write(name + \" \" + verdict[\"decision\"] + \"\\n\")
except Exception:
    pass
print(json.dumps(verdict))
"
  "The PreToolUse hook the workspace runs before every agy tool: a tool of
nodecode's MCP server or an allowed built-in passes, every other built-in is
denied. Allowed names are read from allowed.json beside gate.py so no config
value is interpolated into a shell command. Logs tool name and verdict only.")

(defparameter +gate-ps1+
  "# gate.ps1: gate.py for Windows PowerShell, where no Python runs.
$ErrorActionPreference = 'Stop'
$ProgressPreference = 'SilentlyContinue'
$utf8 = [System.Text.UTF8Encoding]::new($false)
[void][System.Reflection.Assembly]::Load('System.Web.Extensions, Version=4.0.0.0, Culture=neutral, PublicKeyToken=31bf3856ad364e35')
$json = [System.Web.Script.Serialization.JavaScriptSerializer]::new()
$json.MaxJsonLength = [int]::MaxValue
$allowed = [System.Collections.Generic.List[string]]::new()
try {
  $data = $json.DeserializeObject([System.IO.File]::ReadAllText([System.IO.Path]::Combine($PSScriptRoot, 'allowed.json'), $utf8))
  if ($data -is [object[]]) { foreach ($x in $data) { if ($x -is [string]) { $allowed.Add($x) } } }
} catch {}
$name = ''
try {
  $hook = $json.DeserializeObject([System.IO.StreamReader]::new([Console]::OpenStandardInput(), $utf8).ReadToEnd())
  $call = $hook['toolCall']
  if ($call['name'] -is [string]) { $name = $call['name'] }
} catch {}
if ($name.StartsWith('mcp_nodecode_', [System.StringComparison]::Ordinal) -or $allowed.Contains($name)) {
  $verdict = @{ decision = 'allow' }
} else {
  $verdict = @{ decision = 'deny'; reason = 'In this nodecode lane only nodecode''s tools act (mcp_nodecode_*): the built-in ' + $name + ' is switched off. Do it through nodecode''s eval tool instead.' }
}
try {
  $log = [System.IO.Path]::Combine($PSScriptRoot, 'gate.log')
  if ([System.IO.File]::Exists($log) -and [System.IO.FileInfo]::new($log).Length -gt 1MB) {
    if ([System.IO.File]::Exists($log + '.1')) { [System.IO.File]::Delete($log + '.1') }
    [System.IO.File]::Move($log, $log + '.1')
  }
  [System.IO.File]::AppendAllText($log, $name + ' ' + $verdict.decision + [char]10, $utf8)
} catch {}
$out = [System.IO.StreamWriter]::new([Console]::OpenStandardOutput(), $utf8)
$out.Write($json.Serialize($verdict) + [char]10)
$out.Flush()
"
  "gate.py's twin for Windows PowerShell 5.1, which every Windows has: the
hook runs it where no Python answers. Same verdicts from the same allowed.json,
same gate.log; plain .NET calls, so no module loads (about 0.25 s a call), and
JavaScriptSerializer with no length cap, so a large nodecode call still parses.")

;;; --- where the lane keeps its things ------------------------------------------

(defun state-directory ()
  "The lane's own folder in this home: its workspace, its log, its sessions."
  (uiop:ensure-directory-pathname (nlk:home "agy/")))

(defun command-on-path-p (command)
  "Whether COMMAND names an existing file or an executable on PATH."
  (when (and (stringp command) (plusp (length command)))
    (if (or (find #\/ command) (find #\\ command))
        (and (probe-file command) (not (uiop:directory-exists-p command)) t)
        (let* ((sep #+win32 #\; #-win32 #\:)
               (path (or (uiop:getenv "PATH") ""))
               (dirs (remove "" (uiop:split-string path :separator (string sep)) :test #'string=))
               (exts #+win32 (let ((pe (uiop:getenv "PATHEXT")))
                               (cons "" (remove "" (uiop:split-string (or pe ".EXE;.CMD;.BAT") :separator ";")
                                                :test #'string=)))
                     #-win32 '("")))
          (some (lambda (dir)
                  (let ((base (uiop:ensure-directory-pathname dir)))
                    (some (lambda (ext)
                            (let ((candidate (merge-pathnames (concatenate 'string command ext) base)))
                              (and (probe-file candidate) (not (uiop:directory-exists-p candidate)) t)))
                          exts)))
                dirs)))))

(defun program-runs-p (argv &optional (seconds 10))
  "Whether the program ARGV starts and exits 0 within SECONDS; one still
running then is killed."
  (let ((process (ignore-errors
                  (uiop:launch-program argv :input nil :output nil :error-output nil))))
    (when process
      (loop repeat (* 20 seconds)
            while (uiop:process-alive-p process)
            do (sleep 0.05))
      (if (uiop:process-alive-p process)
          (progn (ignore-errors (uiop:terminate-process process :urgent t)) nil)
          (eql 0 (ignore-errors (uiop:wait-process process)))))))

(defun find-python-command ()
  "A Python 3 on PATH that runs, or NIL. Being on PATH is not enough: on a
Windows without Python, python is the Store's App Execution Alias, which only
prints how to install Python and exits 9009."
  (find-if (lambda (command)
             (and (command-on-path-p command)
                  (program-runs-p (list command "-c" "import json, os, sys"))))
           #+win32 '("python" "python3") #-win32 '("python3" "python")))

(defvar *gate-runner* nil
  "(PATH KIND COMMAND) as GATE-RUNNER last found them, so its probe runs once
for a PATH.")

(defun gate-runner ()
  "What runs the PreToolUse gate here: (values :python COMMAND) for a Python
that runs, else on Windows (values :powershell COMMAND), else NIL."
  (let ((path (or (uiop:getenv "PATH") "")))
    (unless (equal path (first *gate-runner*))
      (setf *gate-runner*
            (let ((python (find-python-command)))
              (cond (python (list path :python python))
                    #+win32
                    ((command-on-path-p "powershell") (list path :powershell "powershell"))
                    (t (list path nil nil))))))
    (values (second *gate-runner*) (third *gate-runner*))))

(defun gate-argv ()
  "The command agy's PreToolUse hook runs in .agents/, as an argv: gate.py
under a Python that runs, else gate.ps1 under Windows PowerShell, else gate.py
under Python's usual name (the start notice says none runs)."
  (multiple-value-bind (kind command) (gate-runner)
    (if (eq kind :powershell)
        (list command "-NoProfile" "-NonInteractive" "-ExecutionPolicy" "Bypass" "-File" "gate.ps1")
        (list (or command #+win32 "python" #-win32 "python3") #+win32 "gate.py" #-win32 "./gate.py"))))

(defun workspace-directory ()
  "The folder every agy session of the lane runs in: it holds the hook that
denies agy's built-in tools."
  (merge-pathnames "workspace/" (state-directory)))

(defun write-text (path text)
  "Write TEXT to PATH whole; => PATH."
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede :if-does-not-exist :create
                            :external-format :utf-8)
    (write-string text out))
  path)

(defvar *log-lock* (bt2:make-lock :name "agy lane log"))

(defun log-line (control &rest arguments)
  "Append one line to the lane's log: methods, ids, sizes and reasons, never
what a prompt, a tool or an answer says."
  (ignore-errors
   (bt2:with-lock-held (*log-lock*)
     (let ((path (merge-pathnames "lane.log" (state-directory))))
       (ensure-directories-exist path)
       (with-open-file (out path :direction :output :if-exists :append :if-does-not-exist :create
                                 :external-format :utf-8)
         (multiple-value-bind (s m h d mo y) (decode-universal-time (get-universal-time))
           (format out "~d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d " y mo d h m s))
         (apply #'format out control arguments)
         (terpri out))))))

(defun rotate-log ()
  "Move a lane log past 5 MB aside, so it never grows without end."
  (let ((path (merge-pathnames "lane.log" (state-directory))))
    (when (and (probe-file path)
               (> (or (ignore-errors (with-open-file (in path) (file-length in))) 0) (* 5 1024 1024)))
      (ignore-errors (rename-file path (merge-pathnames "lane.log.1" (state-directory)))))))

(defun ensure-workspace ()
  "Write the workspace's PreToolUse hook for the built-ins allow_builtin
keeps, run as GATE-ARGV says; => the workspace."
  (let* ((directory (workspace-directory))
         (agents (merge-pathnames ".agents/" directory))
         (allowed (coerce (or (setting :allow-builtin) #()) 'vector))
         (hook-cmd (format nil "~{~a~^ ~}" (gate-argv))))
    (write-text (merge-pathnames "gate.py" agents) +gate+)
    #+win32 (write-text (merge-pathnames "gate.ps1" agents) +gate-ps1+)
    (write-text (merge-pathnames "allowed.json" agents) (nlk:encode-json-object allowed))
    (write-text (merge-pathnames "hooks.json" agents)
                (nlk:encode-json-object
                 (nlk:json-object
                  "nodecode-lane"
                  (nlk:json-object
                   "PreToolUse"
                   (vector (nlk:json-object
                            "matcher" ""
                            "hooks" (vector (nlk:json-object
                                             "type" "command"
                                             "command" hook-cmd
                                             "timeout" 10))))))))
    directory))

(defun hex-token (count)
  "COUNT bytes of entropy as lowercase hex."
  (format nil "~(~{~2,'0x~}~)" (coerce (nlk:random-bytes count) 'list)))

(defun cut-text (text limit)
  "TEXT, cut to LIMIT characters."
  (if (> (length text) limit) (concatenate 'string (subseq text 0 limit) " [...]") text))

(defun lane-fail (status detail)
  "End the round with a provider error: STATUS as the core reads it (401 a
login to fix, 422 not retried, 502 and 504 retried), DETAIL its words."
  (log-line "round failed ~d: ~a" status detail)
  (error 'nle::provider-error :status status :scope :request :detail detail))

;;; --- the agy process ----------------------------------------------------------------

(defstruct (agent (:constructor make-agent (pid process input output generation)))
  "One running `agy acp': its pid and streams, the requests waiting on an
answer, and the generation it is."
  pid process input output generation
  (lock (bt2:make-lock :name "agy acp"))
  (next-id 0)
  (waiters (make-hash-table))
  (reader nil)
  (alive t)
  (tier nil)
  (started (get-universal-time)))

(defvar *agent* nil "The running `agy acp', or NIL.")
(defvar *agent-lock* (bt2:make-lock :name "agy acp start"))
(defvar *generation* 0
  "How many agy processes this image started: a session made under another
generation is resumed before it is prompted.")

(defun agy-argv ()
  "The command line of the lane's agy."
  (append (list (setting :command) "acp") (coerce (or (setting :arguments) #()) 'list)))

(defun send-line (agent object)
  "Write OBJECT to AGENT as one line; NIL when it cannot be written."
  (bt2:with-lock-held ((agent-lock agent))
    (handler-case
        (let ((stream (agent-input agent)))
          (write-string (nlk:encode-json-object object) stream)
          (write-char #\Newline stream)
          (finish-output stream)
          t)
      (error (condition)
        (log-line "write to agy failed: ~a" condition)
        nil))))

(defun register-waiter (agent mailbox tag)
  "A fresh request id on AGENT whose answer goes to MAILBOX as (TAG MESSAGE)."
  (bt2:with-lock-held ((agent-lock agent))
    (let ((id (incf (agent-next-id agent))))
      (setf (gethash id (agent-waiters agent)) (cons mailbox tag))
      id)))

(defun take-waiter (agent id)
  "The (MAILBOX . TAG) waiting on ID, taken out."
  (bt2:with-lock-held ((agent-lock agent))
    (prog1 (gethash id (agent-waiters agent))
      (remhash id (agent-waiters agent)))))

(defun receive-event (mailbox seconds)
  "The next event MAILBOX holds within SECONDS, or NIL: a cancelled turn
unwinds the wait at once."
  (let ((turn nle::*current-durable-turn*))
    (if turn
        (progn
          (nlk:ensure-turn-not-cancelled turn)
          (nlk:with-cancellable-wait (turn)
            (sb-concurrency:receive-message mailbox :timeout seconds)))
        (sb-concurrency:receive-message mailbox :timeout seconds))))

(defun rpc-failure (message method)
  "Fail the round for agy's JSON-RPC error MESSAGE answering METHOD."
  (let* ((error (gethash "error" message))
         (text (or (nlk:json-value error :string "message") "an error")))
    (if (search "uthenticat" text)
        (lane-fail 401 "agy is not signed in: run `agy` once in a terminal and sign in with Google")
        (lane-fail 422 (format nil "agy refused ~a: ~a" method text)))))

(defun call-agent (agent method params &key (timeout 60))
  "Ask AGENT METHOD with PARAMS and wait at most TIMEOUT seconds for the
result."
  (let* ((box (sb-concurrency:make-mailbox))
         (id (register-waiter agent box :response)))
    (unless (send-line agent (nlk:json-object "jsonrpc" "2.0" "id" id "method" method "params" params))
      (take-waiter agent id)
      (lane-fail 502 "agy is not running"))
    (let ((event (receive-event box timeout)))
      (case (first event)
        ((nil) (take-waiter agent id)
         (lane-fail 504 (format nil "agy did not answer ~a within ~d s" method timeout)))
        (:dead (lane-fail 502 (format nil "agy exited before it answered ~a" method)))
        (t (let ((message (second event)))
             (when (gethash "error" message) (rpc-failure message method))
             (gethash "result" message)))))))

(defun notify-agent (agent method params)
  "Send AGENT the notification METHOD."
  (send-line agent (nlk:json-object "jsonrpc" "2.0" "method" method "params" params)))

(defun answer-agent-request (agent id method params)
  "Answer agy's own request: a permission ask is denied (the lane acts
through nodecode's tools, whose guard is nodecode's), the rest are not
served."
  (if (equal method "session/request_permission")
      (let* ((options (coerce (or (gethash "options" params) #()) 'list))
             (reject (find-if (lambda (option)
                                (member (nlk:json-value option :string "kind") '("reject_once" "reject_always")
                                        :test #'equal))
                              options)))
        (log-line "agy asked leave for ~a: ~:[cancelled~;denied~]"
                  (or (nlk:json-value params :string "toolCall" "title") "a tool") reject)
        (send-line agent (nlk:json-object
                          "jsonrpc" "2.0" "id" id
                          "result" (nlk:json-object
                                    "outcome" (if reject
                                                  (nlk:json-object "outcome" "selected"
                                                                   "optionId" (nlk:json-value reject :string "optionId"))
                                                  (nlk:json-object "outcome" "cancelled"))))))
      (progn
        (log-line "agy asked ~a, which this client does not serve" method)
        (send-line agent (nlk:json-object "jsonrpc" "2.0" "id" id
                                          "error" (nlk:json-object "code" -32601
                                                                   "message" (format nil "~a is not served" method)))))))

(defun dispatch-message (agent message)
  "Hand on one MESSAGE from AGENT: an answer to its waiter, a session update
to its link, a request of agy's to ANSWER-AGENT-REQUEST."
  (let ((id (gethash "id" message))
        (method (gethash "method" message)))
    (cond ((and method id) (answer-agent-request agent id method (gethash "params" message)))
          (method (when (equal method "session/update") (route-update (gethash "params" message))))
          (id (let ((entry (take-waiter agent id)))
                (when entry (sb-concurrency:send-message (car entry) (list (cdr entry) message))))))))

(defun agent-died (agent)
  "AGENT ended: every request waiting on it hears so, a prompt as :process-exit."
  (setf (agent-alive agent) nil)
  (let ((waiters (bt2:with-lock-held ((agent-lock agent))
                   (prog1 (loop for entry being the hash-values of (agent-waiters agent) collect entry)
                     (clrhash (agent-waiters agent))))))
    (dolist (entry waiters)
      (sb-concurrency:send-message (car entry)
                                   (list (if (eq (cdr entry) :prompt-done) :process-exit :dead) nil))))
  (ignore-errors (nlk:kill-tree (agent-pid agent)))
  (log-line "agy acp generation ~d ended" (agent-generation agent))
  (bt2:with-lock-held (*agent-lock*)
    (when (eq *agent* agent) (setf *agent* nil))))

(defun reader-loop (agent)
  "Read AGENT's lines until it ends, handing on each message."
  (unwind-protect
       (loop for line = (handler-case (read-line (agent-output agent) nil nil)
                          (error (condition) (log-line "read from agy failed: ~a" condition) nil))
             while line
             do (let ((message (ignore-errors (nlk:decode-json line))))
                  (when (hash-table-p message)
                    (handler-case (dispatch-message agent message)
                      (error (condition) (log-line "agy message not handled: ~a" condition))))))
    (agent-died agent)))

(defun start-agent ()
  "Start `agy acp' in the workspace and shake hands with it; => the AGENT."
  (let ((directory (ensure-workspace)))
    (multiple-value-bind (pid output error-output process input)
        (handler-case
            (nlk:spawn-program (agy-argv) :directory (namestring directory) :input :stream
                                          :error-output (merge-pathnames "agy-stderr.log" (state-directory)))
          (error (condition)
            (lane-fail 502 (format nil "agy would not start (~a): ~a" (setting :command) condition))))
      (declare (ignore error-output))
      (let ((agent (make-agent pid process input output (incf *generation*))))
        (setf (agent-reader agent)
              (bt2:make-thread (lambda () (reader-loop agent)) :name "agy acp reader"))
        (handler-bind ((error (lambda (condition)
                                (declare (ignore condition))
                                (ignore-errors (nlk:kill-tree pid)))))
          (let ((answer (call-agent agent "initialize"
                                    (nlk:json-object
                                     "protocolVersion" 1
                                     "clientCapabilities" (nlk:json-object
                                                           "fs" (nlk:json-object "readTextFile" nil "writeTextFile" nil)
                                                           "terminal" nil)
                                     "clientInfo" (nlk:json-object "name" "nodecode"
                                                                   "version" (princ-to-string nlk::*binary-version*)))
                                    :timeout 60)))
            (log-line "agy acp ~a started: pid ~a, generation ~d"
                      (or (nlk:json-value answer :string "agentInfo" "version") "?") pid (agent-generation agent))))
        agent))))

(defun ensure-agent ()
  "The running agy, started when there is none."
  (bt2:with-lock-held (*agent-lock*)
    (let ((agent *agent*))
      (if (and agent (agent-alive agent))
          agent
          (setf *agent* (start-agent))))))

(defun stop-agent ()
  "End the running agy: its stdin closed, then the process."
  (let ((agent (bt2:with-lock-held (*agent-lock*) (shiftf *agent* nil))))
    (when agent
      (ignore-errors (close (agent-input agent)))
      (loop repeat 30
            while (null (ignore-errors (nlk:child-exit (agent-pid agent) (agent-process agent))))
            do (sleep 0.1))
      (ignore-errors (nlk:kill-tree (agent-pid agent)))
      (log-line "stopped agy generation ~d" (agent-generation agent)))))

;;; --- links: one nodecode session, one agy session -------------------------------

(defstruct (held (:constructor make-held (id mcp-id name arguments)))
  "agy's call of a nodecode tool, waiting on its result: the tool-call id
nodecode sees, the MCP request id, the tool, its arguments as JSON text."
  id mcp-id name arguments
  (reply (sb-concurrency:make-mailbox))
  (state :held))

(defstruct (link (:constructor make-link (key token)))
  "A nodecode session on the lane: its agy session, its MCP path, the call
held for it, and what agy has said that no round has read yet."
  key token
  (acp-id nil) (generation 0) (model nil) (level nil) (digest nil)
  (mailbox (sb-concurrency:make-mailbox))
  (tools #())
  (held nil) (busy nil) (refuse nil)
  (lock (bt2:make-lock :name "agy link"))
  (counter 0)
  (used nil) (size nil)
  (touched (get-universal-time)))

(defvar *links* (make-hash-table :test 'equal) "Nodecode session id -> LINK.")
(defvar *tokens* (make-hash-table :test 'equal) "MCP path token -> LINK.")
(defvar *acp-ids* (make-hash-table :test 'equal) "agy session id -> LINK.")
(defvar *saved* (make-hash-table :test 'equal)
  "Nodecode session id -> (AGY-SESSION-ID . LAST-USED), kept in sessions.json
across starts.")

(defparameter +pair-days+ 30
  "How many days a session pair is kept unused: past it the nodecode session
starts a fresh agy session, its history told as a transcript.")

(defparameter +idle-link-seconds+ (* 6 3600)
  "How long a link stays in memory unused; its pair stays kept, so its next
round resumes the agy session.")
(defvar *links-lock* (bt2:make-lock :name "agy links"))

(defun links-file ()
  "Where the session pairs are kept."
  (merge-pathnames "sessions.json" (state-directory)))

(defun save-links ()
  "Write the session pairs, those unused past +PAIR-DAYS+ left out."
  (let ((object (make-hash-table :test 'equal))
        (oldest (- (get-universal-time) (* +pair-days+ 86400))))
    (bt2:with-lock-held (*links-lock*)
      (maphash (lambda (key pair)
                 (if (< (cdr pair) oldest)
                     (remhash key *saved*)
                     (setf (gethash key object) (nlk:json-object "acp" (car pair) "at" (cdr pair)))))
               *saved*))
    (ignore-errors (write-text (links-file) (nlk:encode-json-object object)))))

(defun load-links ()
  "Read the session pairs back."
  (let ((object (ignore-errors (nlk:decode-json (uiop:read-file-string (links-file))))))
    (when (hash-table-p object)
      (bt2:with-lock-held (*links-lock*)
        (clrhash *saved*)
        (maphash (lambda (key value)
                   (let ((acp (nlk:json-value value :string "acp"))
                         (at (nlk:json-value value :integer "at")))
                     (when (and acp at) (setf (gethash key *saved*) (cons acp at)))))
                 object)))))

(defun sweep-links ()
  "Drop from memory the links unused past +IDLE-LINK-SECONDS+ with nothing
out; their pairs stay kept. Called under *LINKS-LOCK*."
  (let ((oldest (- (get-universal-time) +idle-link-seconds+)))
    (loop for link in (loop for link being the hash-values of *links* collect link)
          when (and (< (link-touched link) oldest) (not (link-busy link)) (not (link-held link)))
            do (remhash (link-key link) *links*)
               (remhash (link-token link) *tokens*)
               (when (link-acp-id link) (remhash (link-acp-id link) *acp-ids*)))))

(defun ensure-link (key)
  "KEY's link, made when it has none: with the agy session it had, when one
is kept for it."
  (bt2:with-lock-held (*links-lock*)
    (let ((link (gethash key *links*)))
      (unless link
        (sweep-links)
        (let ((saved (gethash key *saved*)))
          (setf link (make-link key (hex-token 24))
                (gethash (link-token link) *tokens*) link
                (gethash key *links*) link)
          (when saved
            (setf (link-acp-id link) (car saved)
                  (gethash (car saved) *acp-ids*) link))))
      (setf (link-touched link) (get-universal-time))
      link)))

(defun link-for-token (token)
  "The link whose MCP path TOKEN is, or NIL."
  (bt2:with-lock-held (*links-lock*) (gethash token *tokens*)))

(defun bind-acp-id (link acp-id)
  "Pair LINK with agy session ACP-ID (NIL to unpair), and keep the pair."
  (bt2:with-lock-held (*links-lock*)
    (when (link-acp-id link) (remhash (link-acp-id link) *acp-ids*))
    (setf (link-acp-id link) acp-id)
    (if acp-id
        (setf (gethash acp-id *acp-ids*) link
              (gethash (link-key link) *saved*) (cons acp-id (get-universal-time)))
        (remhash (link-key link) *saved*)))
  (save-links))

(defun forget-link (key)
  "Drop KEY's link and its pair: its next round starts a fresh agy session."
  (let ((link (bt2:with-lock-held (*links-lock*) (gethash key *links*))))
    (when link
      (abandon-turn link)
      (let ((agent *agent*) (acp-id (link-acp-id link)))
        (when (and agent (agent-alive agent) acp-id (= (link-generation link) (agent-generation agent)))
          (ignore-errors (call-agent agent "session/close" (nlk:json-object "sessionId" acp-id) :timeout 10))))
      (bind-acp-id link nil)
      (bt2:with-lock-held (*links-lock*)
        (remhash key *links*)
        (remhash (link-token link) *tokens*)))
    (bt2:with-lock-held (*links-lock*) (remhash key *saved*))
    (save-links)
    link))

(defun route-update (params)
  "Queue agy's session/update PARAMS on its session's link."
  (let ((link (bt2:with-lock-held (*links-lock*)
                (gethash (nlk:json-value params :string "sessionId") *acp-ids*))))
    (when link
      (sb-concurrency:send-message (link-mailbox link) (list :update (gethash "update" params))))))

;;; --- held calls ----------------------------------------------------------------------

(defun error-result (text &optional (error-p t))
  "An MCP tool result of TEXT."
  (nlk:json-object "content" (vector (nlk:json-object "type" "text" "text" text)) "isError" error-p))

(defun hold-call (link mcp-id params)
  "The MCP result of agy's tools/call PARAMS: the call goes to the round
reading LINK, and waits here for the next round to bring its result, at most
handoff_seconds; past that agy is told to end its turn."
  (let* ((name (nlk:json-value params :string "name"))
         (arguments (let ((value (gethash "arguments" params)))
                      (if (hash-table-p value) value (nlk:json-object))))
         (call (bt2:with-lock-held ((link-lock link))
                 (unless (or (link-refuse link) (link-held link))
                   (setf (link-held link)
                         (make-held (format nil "agy_~a_~d" (subseq (link-token link) 0 8) (incf (link-counter link)))
                                    mcp-id name (nlk:encode-json-object arguments)))))))
    (unless call
      (log-line "~a: refused agy's call of ~a while another is out" (link-key link) name)
      (return-from hold-call (error-result +refuse-text+)))
    (log-line "~a: agy called ~a as ~a" (link-key link) name (held-id call))
    (sb-concurrency:send-message (link-mailbox link) (list :tool-call call))
    (let* ((wait (max 10 (min 175 (or (setting :handoff-seconds) 170))))
           (answer (sb-concurrency:receive-message (held-reply call) :timeout wait)))
      (unless answer
        (bt2:with-lock-held ((link-lock link))
          (if (eq (held-state call) :held)
              (setf (held-state call) :handed-off
                    (link-refuse link) t)
              (setf answer (sb-concurrency:receive-message (held-reply call) :timeout 5)))))
      (or answer
          (progn
            (log-line "~a: ~a handed off after ~d s" (link-key link) (held-id call) wait)
            (error-result +handoff-text+ nil))))))

(defun deliver-result (link call result)
  "Hand RESULT, an MCP result, to the held CALL; => true when it was still held."
  (bt2:with-lock-held ((link-lock link))
    (when (eq (held-state call) :held)
      (setf (held-state call) :answered)
      (when (eq (link-held link) call) (setf (link-held link) nil))
      (sb-concurrency:send-message (held-reply call) result)
      t)))

(defun cancel-held (link &optional mcp-id)
  "Answer LINK's held call (the one MCP-ID names, when given) as cancelled."
  (bt2:with-lock-held ((link-lock link))
    (let ((call (link-held link)))
      (when (and call (or (null mcp-id) (equal mcp-id (held-mcp-id call))))
        (when (eq (held-state call) :held)
          (setf (held-state call) :cancelled)
          (sb-concurrency:send-message
           (held-reply call) (error-result "Cancelled: the nodecode turn ended before this tool ran.")))
        (setf (link-held link) nil)))))

;;; --- the MCP endpoint ----------------------------------------------------------------

(defstruct (mcp-server (:constructor make-mcp-server (listener port)))
  "The loopback HTTP listener agy reaches nodecode's tools on."
  listener port (thread nil) (stopping nil))

(defvar *mcp* nil "The running MCP-SERVER, or NIL.")

(defun read-head (stream)
  "The request line and headers STREAM delivers, as text, or NIL at EOF."
  (let ((buffer (make-array 1024 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for byte = (read-byte stream nil nil)
          do (unless byte (return-from read-head nil))
             (vector-push-extend byte buffer)
             (when (> (fill-pointer buffer) +head-limit+)
               (error "request head over ~d bytes" +head-limit+))
          until (let ((end (fill-pointer buffer)))
                  (and (>= end 4)
                       (= 13 (aref buffer (- end 4))) (= 10 (aref buffer (- end 3)))
                       (= 13 (aref buffer (- end 2))) (= 10 (aref buffer (- end 1))))))
    (sb-ext:octets-to-string buffer :external-format :latin-1)))

(defun parse-head (text)
  "(values METHOD TARGET HEADERS) of the request head TEXT."
  (let* ((lines (remove "" (ppcre:split "\\r\\n" text) :test #'string=))
         (request (uiop:split-string (first lines) :separator " ")))
    (values (first request) (second request)
            (loop for line in (rest lines)
                  for colon = (position #\: line)
                  when colon
                    collect (cons (subseq line 0 colon)
                                  (string-trim '(#\Space #\Tab) (subseq line (1+ colon))))))))

(defun http-header (headers name)
  "The value of header NAME in HEADERS, any case."
  (cdr (assoc name headers :test #'string-equal)))

(defun read-request (stream)
  "(values METHOD TARGET HEADERS BODY) of one request off STREAM, or NIL at EOF."
  (let ((head (read-head stream)))
    (when head
      (multiple-value-bind (method target headers) (parse-head head)
        (let ((length (or (ignore-errors (parse-integer (or (http-header headers "content-length") "0"))) 0)))
          (when (> length +body-limit+) (error "request body over ~d bytes" +body-limit+))
          (let ((body (make-array length :element-type '(unsigned-byte 8))))
            (unless (= length (read-sequence body stream))
              (error "request ended before its ~d bytes" length))
            (values method target headers body)))))))

(defun http-respond (stream status reason &optional body)
  "Answer STATUS with the JSON BODY (none when NIL) and close the exchange."
  (let* ((octets (sb-ext:string-to-octets (or body "") :external-format :utf-8))
         (crlf (coerce '(#\Return #\Linefeed) 'string))
         (head (with-output-to-string (out)
                 (format out "HTTP/1.1 ~d ~a~a" status reason crlf)
                 (when body (format out "Content-Type: application/json~a" crlf))
                 (format out "Content-Length: ~d~aConnection: close~a~a" (length octets) crlf crlf crlf))))
    (write-sequence (sb-ext:string-to-octets head :external-format :latin-1) stream)
    (write-sequence octets stream)
    (finish-output stream)))

(defun rpc-result (id result)
  "A JSON-RPC answer carrying RESULT."
  (nlk:json-object "jsonrpc" "2.0" "id" id "result" result))

(defun rpc-error (id code text)
  "A JSON-RPC error answer."
  (nlk:json-object "jsonrpc" "2.0" "id" id "error" (nlk:json-object "code" code "message" text)))

(defun handle-rpc (link message)
  "Answer one MCP MESSAGE for LINK; NIL for a notification."
  (let ((id (gethash "id" message))
        (method (nlk:json-value message :string "method"))
        (params (or (gethash "params" message) (nlk:json-object))))
    (cond ((null method) nil)
          ((null id)
           (when (equal method "notifications/cancelled")
             (log-line "~a: agy cancelled MCP request ~a" (link-key link) (gethash "requestId" params))
             (cancel-held link (gethash "requestId" params)))
           nil)
          ((equal method "initialize")
           (rpc-result id (nlk:json-object
                           "protocolVersion" (or (nlk:json-value params :string "protocolVersion") "2025-06-18")
                           "capabilities" (nlk:json-object "tools" (nlk:json-object "listChanged" nil))
                           "serverInfo" (nlk:json-object "name" +server-name+
                                                         "version" (princ-to-string nlk::*binary-version*)))))
          ((equal method "ping") (rpc-result id (nlk:json-object)))
          ((equal method "tools/list") (rpc-result id (nlk:json-object "tools" (link-tools link))))
          ((equal method "tools/call") (rpc-result id (hold-call link id params)))
          (t (rpc-error id -32601 (format nil "~a is not served" method))))))

(defun handle-http (stream method target body)
  "Serve one request: POST /mcp/<token> carries MCP; nothing else is served."
  (let* ((path (subseq target 0 (or (position #\? target) (length target))))
         (link (and (uiop:string-prefix-p "/mcp/" path) (link-for-token (subseq path 5)))))
    (cond ((null link) (http-respond stream 404 "Not Found" "{\"error\":\"not found\"}"))
          ((equal method "DELETE") (http-respond stream 200 "OK" "{}"))
          ((not (equal method "POST")) (http-respond stream 405 "Method Not Allowed" "{\"error\":\"POST only\"}"))
          (t (let ((message (ignore-errors (nlk:decode-json (sb-ext:octets-to-string body :external-format :utf-8)))))
               (flet ((answer (answers)
                        (if answers
                            (http-respond stream 200 "OK" (nlk:encode-json-object answers))
                            (http-respond stream 202 "Accepted"))))
                 (cond ((hash-table-p message) (answer (handle-rpc link message)))
                       ((vectorp message)
                        (answer (let ((answers (remove nil (map 'list (lambda (one) (and (hash-table-p one) (handle-rpc link one)))
                                                               message))))
                                  (and answers (coerce answers 'vector)))))
                       (t (http-respond stream 400 "Bad Request"
                                        (nlk:encode-json-object (rpc-error :null -32700 "parse error")))))))))))

(defun handle-connection (connection)
  "Read one request off CONNECTION within 30 s, serve it (a held call waits
as long as it is held), and close it."
  (unwind-protect
       (handler-case
           (let ((stream (usocket:socket-stream connection)))
             (multiple-value-bind (method target headers body)
                 (sb-sys:with-deadline (:seconds 30) (read-request stream))
               (declare (ignore headers))
               (when method (handle-http stream method target body))))
         ((or error sb-sys:deadline-timeout) (condition)
           (log-line "MCP exchange failed: ~a" condition)))
    (ignore-errors (usocket:socket-close connection))))

(defun mcp-accept-loop (server)
  "Accept connections until SERVER stops, each served on a thread of its own:
a held call must not hold up the next request."
  (loop until (mcp-server-stopping server)
        do (handler-case
               (when (usocket:wait-for-input (mcp-server-listener server) :timeout 0.25 :ready-only t)
                 (let ((connection (usocket:socket-accept (mcp-server-listener server)
                                                          :element-type '(unsigned-byte 8))))
                   (bt2:make-thread (lambda () (handle-connection connection)) :name "agy mcp exchange")))
             (error (condition)
               (log-line "MCP accept failed: ~a" condition)
               (sleep 0.25)))))

(defun open-mcp ()
  "An MCP-SERVER listening on a free loopback port."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t :backlog 32
                                                         :element-type '(unsigned-byte 8)))
         (server (make-mcp-server listener (usocket:get-local-port listener))))
    (setf (mcp-server-thread server)
          (bt2:make-thread (lambda () (mcp-accept-loop server)) :name "agy mcp listener"))
    (log-line "MCP endpoint on 127.0.0.1:~d" (mcp-server-port server))
    server))

(defun close-mcp (server)
  "Stop SERVER listening."
  (setf (mcp-server-stopping server) t)
  (ignore-errors (bt2:join-thread (mcp-server-thread server)))
  (ignore-errors (usocket:socket-close (mcp-server-listener server))))

(defun mcp-servers (link)
  "The mcpServers a session of LINK gets: nodecode's endpoint, LINK's path."
  (vector (nlk:json-object "type" "http" "name" +server-name+
                           "url" (format nil "http://127.0.0.1:~d/mcp/~a" (mcp-server-port *mcp*) (link-token link))
                           "headers" (vector))))

(defun mcp-tools (tools)
  "The round's TOOLS (chat function wrappers) as MCP tools/list entries."
  (coerce (loop for tool across (coerce (or tools #()) 'vector)
                for function = (and (hash-table-p tool) (gethash "function" tool))
                when (hash-table-p function)
                  collect (nlk:json-object
                           "name" (nlk:json-value function :string "name")
                           "description" (or (nlk:json-value function :string "description") "")
                           "inputSchema" (let ((schema (gethash "parameters" function)))
                                           (if (hash-table-p schema)
                                               schema
                                               (nlk:json-object "type" "object" "properties" (nlk:json-object))))))
          'vector))

;;; --- agy sessions --------------------------------------------------------------------

(defun system-append (system cwd)
  "What a fresh agy session appends to its system prompt: the lane's preface
and nodecode's SYSTEM."
  (format nil "~?~%~%# The nodecode system prompt~%~%~a"
          +preface+ (list cwd (coerce (or (setting :allow-builtin) #()) 'list)) (or system "")))

(defun new-session (agent link system cwd)
  "A fresh agy session for LINK, nodecode's SYSTEM appended to agy's own."
  (let* ((result (call-agent agent "session/new"
                             (nlk:json-object
                              "cwd" (namestring (workspace-directory))
                              "mcpServers" (mcp-servers link)
                              "_meta" (nlk:json-object
                                       "antigravity" (nlk:json-object
                                                      "systemPrompt" (nlk:json-object
                                                                      "append" (system-append system cwd)))))
                             :timeout 120))
         (acp-id (nlk:json-value result :string "sessionId")))
    (unless acp-id (lane-fail 502 "agy's session/new named no session"))
    (let ((tier (ignore-errors (gethash "tier" (gethash "antigravity" (gethash "_meta" result))))))
      (when tier
        (setf (agent-tier agent) (cond ((stringp tier) tier)
                                       ((hash-table-p tier) (or (nlk:json-value tier :string "name") (nlk:encode-json-object tier)))
                                       (t (princ-to-string tier))))))
    (learn-roster result)
    (bind-acp-id link acp-id)
    (setf (link-generation link) (agent-generation agent)
          (link-model link) nil (link-level link) nil
          (link-digest link) (nlk:short-digest (or system "") 16))
    (log-line "~a: new agy session ~a" (link-key link) acp-id)))

(defun resume-session (agent link)
  "Resume LINK's agy session in AGENT; => true when agy still had it."
  (handler-case
      (progn
        (call-agent agent "session/resume"
                    (nlk:json-object "sessionId" (link-acp-id link)
                                     "cwd" (namestring (workspace-directory))
                                     "mcpServers" (mcp-servers link))
                    :timeout 120)
        (setf (link-generation link) (agent-generation agent)
              (link-model link) nil (link-level link) nil)
        (log-line "~a: resumed agy session ~a" (link-key link) (link-acp-id link))
        t)
    (nle::provider-error (condition)
      (log-line "~a: agy session ~a not resumed: ~a" (link-key link) (link-acp-id link)
                (ignore-errors (nle::provider-error-detail condition)))
      (bind-acp-id link nil)
      nil)))

(defun ensure-session (agent link system cwd)
  "LINK's agy session on AGENT: => :same, :resumed or :fresh."
  (cond ((and (link-acp-id link) (eql (link-generation link) (agent-generation agent))) :same)
        ((and (link-acp-id link) (resume-session agent link)) :resumed)
        (t (new-session agent link system cwd) :fresh)))

(defun roster-levels (model)
  "The thinking levels agy offers MODEL."
  (third (assoc model *roster* :test #'string=)))

(defun roster-file ()
  "Where the roster agy last offered is kept."
  (merge-pathnames "roster.json" (state-directory)))

(defun roster-from (result)
  "The roster a session/new RESULT offers: each value of its model config
option, with the levels its availableModels ids (VALUE-LEVEL) give it; NIL
when it offers none."
  (let* ((options (find "model" (coerce (or (gethash "configOptions" result) #()) 'list)
                        :key (lambda (option) (nlk:json-value option :string "id")) :test #'equal))
         (ids (map 'list (lambda (entry) (nlk:json-value entry :string "modelId"))
                   (or (nlk:json-value result :array "models" "availableModels") #()))))
    (when options
      (loop for option across (or (nlk:json-value options :array "options") #())
            for value = (nlk:json-value option :string "value")
            when value
              collect (list value (or (nlk:json-value option :string "name") value)
                            (loop for level in '("low" "medium" "high" "xhigh")
                                  when (member (format nil "~a-~a" value level) ids :test #'equal)
                                    collect level))))))

(defun learn-roster (result)
  "Take the roster session/new's RESULT offers, when it differs: /models
shows it from the next read, and roster.json keeps it."
  (let ((roster (ignore-errors (roster-from result))))
    (when (and roster (not (equal roster *roster*)))
      (setf *roster* roster)
      (forget-catalog)
      (ignore-errors
       (write-text (roster-file)
                   (nlk:encode-json-object
                    (map 'vector (lambda (row) (nlk:json-object "id" (first row) "name" (second row)
                                                                "levels" (coerce (third row) 'vector)))
                         roster))))
      (log-line "agy offers ~d models now" (length roster)))))

(defun load-roster ()
  "The roster roster.json keeps, else +ROSTER+."
  (setf *roster*
        (or (ignore-errors
             (let ((rows (nlk:decode-json (uiop:read-file-string (roster-file)))))
               (and (vectorp rows) (plusp (length rows))
                    (map 'list (lambda (row) (list (nlk:json-value row :string "id")
                                                   (nlk:json-value row :string "name")
                                                   (coerce (or (nlk:json-value row :array "levels") #()) 'list)))
                         rows))))
            +roster+)))

(defun thought-level (model effort)
  "agy's thinking level for nodecode's EFFORT on MODEL, or NIL to leave agy's."
  (let ((levels (roster-levels model)))
    (when (and levels (stringp effort))
      (let ((wanted (cond ((member effort '("off" "minimal" "low") :test #'string-equal) "low")
                          ((string-equal effort "medium") "medium")
                          ((string-equal effort "high") "high")
                          ((member effort '("xhigh" "max") :test #'string-equal) "xhigh"))))
        (when wanted
          (or (find wanted levels :test #'string=) (car (last levels))))))))

(defun apply-config (agent link model effort)
  "Set LINK's agy session to MODEL at EFFORT, where it is not already: the
model first, since a model change puts the level back to high."
  (unless (equal (link-model link) model)
    (call-agent agent "session/set_config_option"
                (nlk:json-object "sessionId" (link-acp-id link) "configId" "model" "value" model) :timeout 60)
    (setf (link-model link) model (link-level link) nil))
  (let ((level (thought-level model effort)))
    (when (and level (not (equal (link-level link) level)))
      (call-agent agent "session/set_config_option"
                  (nlk:json-object "sessionId" (link-acp-id link) "configId" "thought_level" "value" level)
                  :timeout 60)
      (setf (link-level link) level))))

(defun settle-link (agent link)
  "Make LINK ready for a fresh prompt: further calls refused meanwhile, its
held call answered as cancelled, agy's turn in flight cancelled and awaited,
whatever queued dropped."
  (bt2:with-lock-held ((link-lock link)) (setf (link-refuse link) t))
  (cancel-held link)
  (when (link-busy link)
    (when (and agent (agent-alive agent) (link-acp-id link))
      (notify-agent agent "session/cancel" (nlk:json-object "sessionId" (link-acp-id link))))
    (let ((deadline (+ (get-internal-real-time) (* 30 internal-time-units-per-second))))
      (loop while (link-busy link)
            do (let* ((left (/ (- deadline (get-internal-real-time)) internal-time-units-per-second))
                      (event (and (plusp left) (sb-concurrency:receive-message (link-mailbox link) :timeout left))))
                 (cond ((null event) (return))
                       ((member (first event) '(:prompt-done :process-exit)) (setf (link-busy link) nil))
                       ((eq (first event) :tool-call) (cancel-held link)))))))
  (setf (link-busy link) nil)
  (loop while (sb-concurrency:receive-message-no-hang (link-mailbox link)))
  (bt2:with-lock-held ((link-lock link)) (setf (link-refuse link) nil (link-held link) nil)))

(defun abandon-turn (link)
  "Stop agy's turn for LINK: its held call answered as cancelled, its turn
cancelled. What agy still sends is dropped when the link is next settled."
  (cancel-held link)
  (let ((agent *agent*))
    (when (and (link-busy link) agent (agent-alive agent) (link-acp-id link)
               (eql (link-generation link) (agent-generation agent)))
      (notify-agent agent "session/cancel" (nlk:json-object "sessionId" (link-acp-id link)))
      (log-line "~a: cancelled agy's turn" (link-key link)))))

(defun send-prompt (agent link blocks)
  "Prompt LINK's agy session with BLOCKS; its answer comes to the link's
mailbox as :prompt-done when agy's turn ends."
  (let ((id (register-waiter agent (link-mailbox link) :prompt-done)))
    (setf (link-busy link) t)
    (unless (send-line agent (nlk:json-object "jsonrpc" "2.0" "id" id "method" "session/prompt"
                                              "params" (nlk:json-object "sessionId" (link-acp-id link)
                                                                        "prompt" (coerce blocks 'vector))))
      (take-waiter agent id)
      (setf (link-busy link) nil)
      (lane-fail 502 "agy is not running"))
    (log-line "~a: prompt ~d, ~d blocks, to ~a (~a ~a)" (link-key link) id (length blocks) (link-acp-id link)
              (link-model link) (or (link-level link) "-"))))

;;; --- what goes to agy ---------------------------------------------------------------

(defun parts-of (content)
  "CONTENT's parts, none for a null one."
  (if (or (null content) (eq content :null)) '() (nle::message-content-parts content)))

(defun message-text (message)
  "MESSAGE's text, its images as [image]."
  (with-output-to-string (out)
    (dolist (part (parts-of (gethash "content" message)))
      (let ((type (nle::content-part-type part)))
        (cond ((equal type "text") (write-string (or (nlk:json-value part :string "text") "") out))
              ((equal type "image_url") (write-string "[image]" out)))))))

(defun image-of (part)
  "(values MEDIA-TYPE BASE64) of an image PART carried as a data URI, or NIL."
  (let ((url (nlk:json-value part :string "image_url" "url")))
    (and url (nle::parse-data-uri url))))

(defun content-blocks (content &optional prefix)
  "CONTENT as ACP content blocks, PREFIX (a text) first."
  (let ((blocks (if prefix (list (nlk:json-object "type" "text" "text" prefix)) '())))
    (dolist (part (parts-of content))
      (let ((type (nle::content-part-type part)))
        (cond ((equal type "text")
               (let ((text (nlk:json-value part :string "text")))
                 (when (and text (plusp (length text)))
                   (push (nlk:json-object "type" "text" "text" text) blocks))))
              ((equal type "image_url")
               (multiple-value-bind (media data) (image-of part)
                 (push (if data
                           (nlk:json-object "type" "image" "mimeType" media "data" data)
                           (nlk:json-object "type" "text" "text" "[an image nodecode could not pass on]"))
                       blocks))))))
    (nreverse blocks)))

(defun mcp-content (content)
  "CONTENT as MCP result content: text, and images from data URIs."
  (let ((blocks '()))
    (dolist (part (parts-of content))
      (let ((type (nle::content-part-type part)))
        (cond ((equal type "text")
               (push (nlk:json-object "type" "text" "text" (or (nlk:json-value part :string "text") "")) blocks))
              ((equal type "image_url")
               (multiple-value-bind (media data) (image-of part)
                 (when data (push (nlk:json-object "type" "image" "mimeType" media "data" data) blocks)))))))
    (or (nreverse blocks) (list (nlk:json-object "type" "text" "text" "(no output)")))))

(defun tool-name-for (messages id)
  "The tool the call ID in MESSAGES named."
  (loop for message across messages
        for calls = (gethash "tool_calls" message)
        when (vectorp calls)
          do (loop for call across calls
                   when (equal (nlk:json-value call :string "id") id)
                     do (return-from tool-name-for (or (nlk:json-value call :string "function" "name") "tool"))))
  "tool")

(defun tool-result (messages id)
  "(values MESSAGE INDEX) of the last tool result for the call ID in MESSAGES."
  (let ((index (position-if (lambda (message)
                              (and (equal "tool" (nlk:json-value message :string "role"))
                                   (equal id (nlk:json-value message :string "tool_call_id"))))
                            messages :from-end t)))
    (values (and index (aref messages index)) index)))

(defun steering (messages index)
  "The user messages after INDEX: what someone said while the tool ran."
  (loop for position from (1+ index) below (length messages)
        for message = (aref messages position)
        when (member (nlk:json-value message :string "role") '("user" "developer") :test #'equal)
          collect message))

(defun images-from (messages index)
  "How many images the tool result at INDEX in MESSAGES and what came in
behind it carry: LOOK's images ride a user message behind the result."
  (loop for position from index below (length messages)
        sum (count "image_url" (parts-of (gethash "content" (aref messages position)))
                   :key #'nle::content-part-type :test #'equal)))

(defun tool-result-object (message steering)
  "The MCP result for the nodecode tool result MESSAGE, what STEERING said
meanwhile after it."
  (let ((blocks (mcp-content (gethash "content" message))))
    (dolist (said steering)
      (setf blocks (append blocks (list (nlk:json-object
                                         "type" "text"
                                         "text" (format nil "~%[While this tool ran, the person added:]~%~a"
                                                        (message-text said)))))))
    (nlk:json-object "content" (coerce blocks 'vector)
                     "isError" (and (uiop:string-prefix-p "ERROR" (string-left-trim '(#\Space #\Newline) (message-text message)))
                                    t))))

(defun tail-start (messages)
  "Where the messages after the last assistant message start."
  (let ((last (position "assistant" messages :key (lambda (message) (nlk:json-value message :string "role"))
                                             :test #'equal :from-end t)))
    (if last (1+ last) 0)))

(defun text-bytes (text)
  "How many UTF-8 bytes TEXT takes."
  (length (sb-ext:string-to-octets text :external-format :utf-8)))

(defun last-bytes (text budget)
  "The end of TEXT that fits in BUDGET UTF-8 bytes, from the start of a line,
and whether anything was cut."
  (let ((octets (sb-ext:string-to-octets text :external-format :utf-8)))
    (if (<= (length octets) budget)
        (values text nil)
        (let ((start (- (length octets) (max budget 0))))
          (loop while (and (< start (length octets)) (= (logand (aref octets start) #xC0) #x80))
                do (incf start))
          (let* ((rest (sb-ext:octets-to-string octets :external-format :utf-8 :start start))
                 (line (position #\Newline rest)))
            (values (if line (subseq rest (1+ line)) rest) t))))))

(defun transcript-text (messages end budget)
  "MESSAGES before END as a transcript a fresh agy session reads first, its
start cut so the whole block fits in BUDGET UTF-8 bytes, or NIL."
  (let ((text (with-output-to-string (out)
                (loop for index from 0 below end
                      for message = (aref messages index)
                      for role = (nlk:json-value message :string "role")
                      do (cond ((equal role "assistant")
                                (format out "~&[assistant]~%~a~%" (message-text message))
                                (let ((calls (gethash "tool_calls" message)))
                                  (when (vectorp calls)
                                    (loop for call across calls
                                          do (format out "[assistant called ~a: ~a]~%"
                                                     (nlk:json-value call :string "function" "name")
                                                     (cut-text (or (nlk:json-value call :string "function" "arguments") "") 2000))))))
                               ((equal role "tool")
                                (format out "[tool result]~%~a~%" (cut-text (message-text message) 4000)))
                               ((equal role "system"))
                               (t (format out "~&[~a]~%~a~%" role (message-text message))))))))
    (when (plusp (length (string-trim '(#\Space #\Newline) text)))
      (multiple-value-bind (kept cut) (last-bytes text (- budget 256))
        (if (plusp (length (string-trim '(#\Space #\Newline) kept)))
            (format nil "<nodecode_history>~%~a~%</nodecode_history>~%That was this conversation before this agy session joined it~:[~;, its start cut to fit~]. Continue from it.~%"
                    kept cut)
            (format nil "[This conversation had earlier turns before this agy session joined it; they did not fit its prompt.]~%"))))))

(defun blocks-bytes (blocks)
  "How many UTF-8 bytes the text of BLOCKS takes."
  (loop for block in blocks
        for text = (nlk:json-value block :string "text")
        sum (if text (text-bytes text) 0)))

(defun prompt-blocks (messages start fresh)
  "What a fresh prompt sends: the history before START when FRESH, cut from its
start to fit +prompt-limit+ beside what follows it, then each message from
START on (a tool result named as one)."
  (let ((blocks '()))
    (loop for index from start below (length messages)
          for message = (aref messages index)
          for role = (nlk:json-value message :string "role")
          do (cond ((equal role "tool")
                    (let ((id (nlk:json-value message :string "tool_call_id")))
                      (dolist (block (content-blocks
                                      (gethash "content" message)
                                      (format nil "Result of the nodecode tool ~a (call ~a), in after your turn ended:"
                                              (tool-name-for messages id) id)))
                        (push block blocks))))
                   ((member role '("user" "developer") :test #'equal)
                    (dolist (block (content-blocks (gethash "content" message))) (push block blocks)))))
    (setf blocks (nreverse blocks))
    (when (and fresh (plusp start))
      (let ((history (transcript-text messages start (- +prompt-limit+ (blocks-bytes blocks)))))
        (when history (push (nlk:json-object "type" "text" "text" history) blocks))))
    (or blocks (list (nlk:json-object "type" "text" "text" "Continue.")))))

;;; --- what comes back ------------------------------------------------------------------

(defvar *round-blocks* nil "(TEXT-BLOCKS . NOTE-BLOCKS) of the round being folded.")

(defun emit-text (asm text)
  "Stream TEXT as the answer: a block after a note starts on a blank line."
  (unless (nle::lane-assembly-text-id asm)
    (when (plusp (car *round-blocks*)) (setf text (format nil "~%~%~a" text)))
    (incf (car *round-blocks*)))
  (nle::assembly-text-delta asm (format nil "agy-text-~d" (car *round-blocks*)) text :close-reasoning t))

(defun emit-note (asm text)
  "Stream TEXT as reasoning: what agy did on its own."
  (unless (nle::lane-assembly-reasoning-id asm)
    (incf (cdr *round-blocks*)))
  (nle::assembly-reasoning-delta asm (format nil "agy-note-~d" (cdr *round-blocks*)) text :close-text t))

(defun fold-update (link asm update)
  "Fold one session/update of agy's into the round."
  (let ((kind (nlk:json-value update :string "sessionUpdate")))
    (cond ((equal kind "agent_message_chunk")
           (let ((text (nlk:json-value update :string "content" "text")))
             (when (and text (plusp (length text))) (emit-text asm text))))
          ((equal kind "agent_thought_chunk")
           (let ((text (nlk:json-value update :string "content" "text")))
             (when (and text (plusp (length text))) (emit-note asm text))))
          ((equal kind "tool_call")
           (let ((name (or (nlk:json-value update :string "name") "")))
             (unless (search "mcp_nodecode" name)
               (emit-note asm (format nil "agy: ~a~%" (or (nlk:json-value update :string "title") name))))))
          ((equal kind "tool_call_update")
           (let ((output (nlk:json-value update :string "rawOutput")))
             (when (and (equal (nlk:json-value update :string "status") "failed")
                        output (search "denied by pre-tool hook" output))
               (emit-note asm (format nil "agy: denied, built-in tools are off in this lane~%")))))
          ((equal kind "usage_update")
           (setf (link-used link) (nlk:json-value update :integer "used")
                 (link-size link) (nlk:json-value update :integer "size"))))))

(defun prompt-usage (usage)
  "agy's prompt USAGE as nodecode's: what the agy turn wrote, and no prompt counts."
  ;; agy sums every count over all the model calls of its turn, so its input,
  ;; cached and total are no one request's prompt. The kernel reads a round's
  ;; usage as one request: input+cached over its own estimate becomes the
  ;; ratio every later estimate is scaled by, and the total a proven window
  ;; floor. A 49-call session made that ratio 167.9 and
  ;; the floor 2,533,216, and the next turn's first 26.5 KB tool result was
  ;; priced at 3,488,715 tokens: PROVIDER-NO-OUTPUT-ROOM in every room. So
  ;; the prompt side is left unmeasured: the kernel keeps chars/4 for this
  ;; lane, and agy keeps its own context. The sums go to the lane log.
  (when (hash-table-p usage)
    (nle::make-provider-usage :output-tokens (nlk:json-value usage :integer "outputTokens")
                              :reasoning-tokens (nlk:json-value usage :integer "thoughtTokens"))))

(defun usage-summary (usage)
  "agy's turn USAGE as one log phrase, or NIL."
  (when (hash-table-p usage)
    (format nil "turn sums: input ~:d, cached ~:d, output ~:d, total ~:d"
            (or (nlk:json-value usage :integer "inputTokens") 0)
            (or (nlk:json-value usage :integer "cachedReadTokens") 0)
            (or (nlk:json-value usage :integer "outputTokens") 0)
            (or (nlk:json-value usage :integer "totalTokens") 0))))

(defun pump-events (link asm)
  "Fold LINK's events into ASM until the round ends: => (values FINISH USAGE),
FINISH \"tool_calls\" when agy called a nodecode tool."
  (let ((idle (max 30 (or (setting :idle-seconds) 900))))
    (loop
      (let ((event (receive-event (link-mailbox link) idle)))
        (case (first event)
          ((nil) (abandon-turn link)
           (lane-fail 422 (format nil "agy said nothing for ~d s, so its turn was cancelled" idle)))
          (:update (fold-update link asm (second event)))
          (:tool-call
           (let ((call (second event)))
             (when (eq (held-state call) :held)
               (nle::assembly-close-spans asm :order '(:text :reasoning))
               (nle::open-tool-buffer asm 0 :id (held-id call) :name (held-name call) :arguments (held-arguments call))
               (return (values "tool_calls" nil)))))
          (:prompt-done
           (setf (link-busy link) nil)
           (let ((message (second event)))
             (when (gethash "error" message) (rpc-failure message "session/prompt"))
             (let* ((result (gethash "result" message))
                    (reason (nlk:json-value result :string "stopReason")))
               (log-line "~a: agy's turn ended: ~a~@[ (~a)~]" (link-key link) reason
                         (usage-summary (gethash "usage" result)))
               (return (values (if (equal reason "max_tokens") "length" "stop")
                               (prompt-usage (gethash "usage" result)))))))
          (:process-exit
           (setf (link-busy link) nil)
           (bt2:with-lock-held ((link-lock link)) (setf (link-held link) nil (link-refuse link) nil))
           (lane-fail 502 "agy exited in the middle of its turn")))))))

(defun round-message (asm)
  "The round as the chat-shaped assistant message every lane answers."
  (let ((content (get-output-stream-string (nle::lane-assembly-content asm))))
    (nlk:json-object
     "role" "assistant"
     "content" (if (string= content "") :null content)
     :when (nle::lane-assembly-reasoning-seen-p asm) "reasoning_content"
     (get-output-stream-string (nle::lane-assembly-reasoning asm))
     :when (nle::lane-assembly-tool-buffers asm) "tool_calls"
     (map 'vector (lambda (pair &aux (buffer (cdr pair)))
                    (nle::chat-tool-call-object (or (getf buffer :id) "") (getf buffer :name) (getf buffer :arguments)))
          (sort (copy-list (nle::lane-assembly-tool-buffers asm)) #'< :key #'car)))))

;;; --- the lane ----------------------------------------------------------------------------

(defvar *side-call* nil
  "True while nodecode's COMPLETE runs: a side call -- a session's title, the
organism's note, a form's own (complete ...) -- that may carry a session's id
but is no round of that session's turns.")

(defun side-call (next &rest arguments)
  "COMPLETE advice: the call is a side call, so its round on agy runs on an
agy session of its own, never on its session's (STREAM-ROUND)."
  (let ((*side-call* t))
    (apply next arguments)))

(defun stream-round (context &key (on-part nle::*turn-part-fn*))
  "One round on agy: answer the call agy holds open with this round's tool
result and read on, else prompt agy's session with what is new; => (values
MESSAGE USAGE FINISH-REASON REQUEST-OCTETS)."
  (let* ((config (nle::compiled-turn-context-provider-config context))
         (model (nle::effective-provider-config-model config))
         (effort (nle::effective-provider-config-reasoning-effort config))
         (session-id (nle::compiled-turn-context-session-id context))
         ;; A side call names its session but is none of its turns: a fresh
         ;; session's title, asked beside its first turn, on the session's link
         ;; would open or prompt agy's session over that turn, read its events,
         ;; and leave the session paired with the title's agy session.
         (ephemeral (or (null session-id) *side-call*))
         (key (if ephemeral (format nil "ephemeral-~a" (hex-token 6)) session-id))
         (messages (coerce (nle::request-messages context) 'vector))
         (system (nle::compiled-turn-context-system-prompt context))
         (cwd (or (and session-id (ignore-errors (namestring (nlk:find-session-cwd session-id))))
                  (namestring (user-homedir-pathname))))
         (asm (nle::make-lane-assembly :on-part on-part))
         (*round-blocks* (cons 0 0))
         (link (ensure-link key))
         (sent nil)
         (settled nil))
    (unless (assoc model *roster* :test #'string=)
      (lane-fail 400 (format nil "agy offers no model ~a" model)))
    (nle::emit-stream-part on-part :stream-start)
    (setf (link-tools link) (mcp-tools (nle::compiled-turn-context-tools context)))
    (unwind-protect
         (let ((agent (ensure-agent)))
           (multiple-value-bind (finish usage)
               (let ((held (link-held link)))
                 (multiple-value-bind (result index)
                     (and held (eq (held-state held) :held)
                          (eql (link-generation link) (agent-generation agent))
                          (tool-result messages (held-id held)))
                   ;; agy 1.5 hands an MCP result's image to its model as a
                   ;; file path, never as pixels ("[Resource offloaded to
                   ;; file://...]"), while a prompt's image reaches it whole: a
                   ;; result that carries one answers the call with a note,
                   ;; and goes, image and all, as the next prompt below.
                   (let ((images (if result (images-from messages index) 0)))
                     (when (and (plusp images) (deliver-result link held (error-result +image-handoff-text+ nil)))
                       (log-line "~a: answered ~a; its ~d image~:p go~:[es~;~] as the next prompt"
                                 key (held-id held) images (/= images 1))
                       (setf result nil)))
                   (if (and result
                            (deliver-result link held (setf sent (tool-result-object result (steering messages index)))))
                       (progn
                         (log-line "~a: answered ~a" key (held-id held))
                         (pump-events link asm))
                       (let* ((start (tail-start messages))
                              (state (progn (settle-link agent link) (ensure-session agent link system cwd)))
                              (blocks (prompt-blocks messages start (eq state :fresh)))
                              (digest (nlk:short-digest (or system "") 16)))
                         (when (and (eq state :same) (link-digest link) (string/= digest (link-digest link)))
                           (log-line "~a: nodecode's system prompt changed, sent along" key)
                           (push (nlk:json-object "type" "text"
                                                  "text" (format nil "[nodecode's system prompt changed; from now on it reads:]~%~a~%[end of the system prompt]" system))
                                 blocks))
                         (setf (link-digest link) digest)
                         (apply-config agent link model effort)
                         (setf sent blocks)
                         (send-prompt agent link blocks)
                         (pump-events link asm)))))
             (nle::assembly-close-spans asm :order '(:text :reasoning :tools))
             (nle::flush-thinking-tag asm)
             (let ((message (round-message asm)))
               (nle::emit-stream-part on-part :finish)
               (setf settled t)
               (when (and ephemeral (equal finish "stop")) (forget-link key))
               (values message usage finish
                       (sb-ext:string-to-octets (nlk:encode-json-object (if (listp sent) (coerce sent 'vector) sent))
                                                :external-format :utf-8)))))
      (unless settled
        (abandon-turn link)
        (when ephemeral (ignore-errors (forget-link key)))))))

(defun register-lane ()
  "The agy lane: rounds as agy turns over ACP."
  (nle::register-provider-lane
   (nle::make-provider-lane :name +provider+
                            :stream-symbol 'stream-round
                            :family :openai-completions
                            :reasoning-carry :text
                            :default-endpoint "acp://agy"
                            :path ""
                            :npm +npm+)))

(defun unregister-lane ()
  "Take the agy lane back out."
  (setf nle::*provider-lanes*
        (remove +provider+ nle::*provider-lanes* :key #'nle::provider-lane-name :test #'equal)))

;;; --- /models -------------------------------------------------------------------------------

(defun catalog-row ()
  "agy as a models.dev provider: the roster, each model with its levels, no price."
  (let ((models (make-hash-table :test 'equal)))
    (loop for (id name levels) in *roster*
          do (setf (gethash id models)
                   (nle::make-catalog-model name +context-window+ +output-limit+ #("text" "image") #("text")
                                            levels (and levels t) nil t nil)))
    (nlk:json-object "name" "Antigravity (agy)" "npm" +npm+ "api" "acp://agy" "env" #() "models" models)))

(defvar *catalog* (cons nil nil)
  "(BASE . MERGED): the last catalog the core answered, and that catalog with agy's row.")

(defun catalog (next &aux (base (funcall next)) (memo *catalog*))
  "MODELS-CATALOG-TABLE advice: the catalog with agy's row, made once per
catalog the core reads."
  (if (and (car memo) (eq (car memo) base))
      (cdr memo)
      (let ((merged (make-hash-table :test 'equal)))
        (when (hash-table-p base)
          (maphash (lambda (id provider) (setf (gethash id merged) provider)) base))
        (setf (gethash +provider+ merged) (catalog-row))
        (setf *catalog* (cons base merged))
        merged)))

(defun forget-catalog ()
  "Drop the merged catalog, so the next read builds it again."
  (setf *catalog* (cons nil nil)))

(defun credential (op next)
  "The :CREDENTIAL answer for agy: a placeholder, since the login is the CLI's."
  (if (equal (getf op :provider) +provider+)
      (nle:make-credential +provider+ :oauth)
      (funcall next op)))

(defun inventory (next &rest arguments)
  "CONFIGURED-PROVIDER-INVENTORY advice: agy among the connected providers."
  (multiple-value-bind (ids models) (apply next arguments)
    (values (sort (adjoin +provider+ ids :test #'string-equal) #'string<) models)))

(defun price (next model-id provider)
  "MODEL-PRICE advice: agy's models run on the CLI's Google plan, so a round
costs the balance nothing."
  (if (equal provider +provider+) nil (funcall next model-id provider)))

;;; --- /agy -----------------------------------------------------------------------------------

(defun status-summary ()
  "One-line status of the running agy process for dialogs."
  (let ((agent *agent*)
        (links (bt2:with-lock-held (*links-lock*) (loop for link being the hash-values of *links* collect link))))
    (if (and agent (agent-alive agent))
        (format nil "running (pid ~a, ~d session~:p, ~d active)"
                (agent-pid agent) (length links) (count-if #'link-busy links))
        (format nil "idle (~d session~:p paired; starts on next agy/ round)" (length links)))))

(defun status-text (session-id)
  "What /agy says: the process, the account, the sessions, this one's."
  (let ((agent *agent*)
        (link (and session-id (bt2:with-lock-held (*links-lock*) (gethash session-id *links*))))
        (links (bt2:with-lock-held (*links-lock*) (loop for link being the hash-values of *links* collect link))))
    (with-output-to-string (out)
      (if (and agent (agent-alive agent))
          (format out "agy acp running: pid ~a, up ~d min~@[, ~a~]~%" (agent-pid agent)
                  (round (- (get-universal-time) (agent-started agent)) 60) (agent-tier agent))
          (format out "agy acp not running: it starts on the next round on an agy/ model~%"))
      (format out "~d session~:p on the lane, ~d in a turn; MCP endpoint ~:[off~;on~]~%"
              (length links) (count-if #'link-busy links) *mcp*)
      (if (and link (link-acp-id link))
          (format out "this session: agy session ~a, ~a at ~a~@[, ~:d of ~:d tokens in context~]~%"
                  (link-acp-id link) (or (link-model link) "-") (or (link-level link) "agy's level")
                  (link-used link) (link-size link))
          (format out "this session: no agy conversation yet~%"))
      (format out "Pick an agy/<model> in /models to use this lane."))))

(defun agy-command (args session-id)
  "/agy => status and interactive actions (reset, restart)."
  (let ((word (string-downcase (string-trim " " (or args "")))))
    (cond ((string= word "reset")
           (if (and session-id (forget-link session-id))
               "This session's agy conversation is dropped: its next round on agy starts a fresh one."
               "This session had no agy conversation."))
          ((string= word "restart")
           (stop-agent)
           "agy stopped: it starts again on the next round, and each session resumes its conversation.")
          (t
           (let ((text (status-text session-id)))
             (values text
                     (nle:list-dialog
                      :title "Antigravity (agy)"
                      :summary (status-summary)
                      :rows (list (nle:run-row "Reset conversation" "/agy reset"
                                               :detail "Start this session's agy conversation over")
                                  (nle:run-row "Restart agy" "/agy restart"
                                               :detail "Restart agy acp (every session resumes)")))))))))

;;; --- settings validation --------------------------------------------------------------------

(defun refuse (control &rest arguments)
  "Refuse the section with a NLK:CONFIG-REFUSAL."
  (error 'nlk:config-refusal :detail (apply #'format nil control arguments)))

(defun read-settings (values table)
  "Check section bounds and string-array elements; => VALUES."
  (let ((command (getf values :command))
        (arguments (getf values :arguments))
        (allow-builtin (getf values :allow-builtin))
        (handoff (getf values :handoff-seconds)))
    (multiple-value-bind (raw-cmd present) (and (hash-table-p table) (gethash "command" table))
      (when (and present (or (not (stringp raw-cmd))
                             (zerop (length (string-trim '(#\Space #\Tab) raw-cmd)))))
        (refuse "agy: command must be a non-empty string")))
    (unless (and (stringp command) (plusp (length (string-trim '(#\Space #\Tab) command))))
      (refuse "agy: command must be a non-empty string"))
    (unless (every #'stringp (coerce arguments 'list))
      (refuse "agy: arguments must be an array of strings"))
    (unless (every #'stringp (coerce allow-builtin 'list))
      (refuse "agy: allow_builtin must be an array of strings"))
    (when (and (integerp handoff) (> handoff 175))
      (refuse "agy: handoff_seconds must be at most 175 (agy drops MCP calls at 180)"))
    values))

;;; --- the cell -----------------------------------------------------------------------------------

(defun agy-stop ()
  "Undo the start: every held call answered, agy ended, the endpoint closed."
  (dolist (link (bt2:with-lock-held (*links-lock*) (loop for link being the hash-values of *links* collect link)))
    (ignore-errors (cancel-held link)))
  (stop-agent)
  (when *mcp* (close-mcp *mcp*) (setf *mcp* nil))
  (bt2:with-lock-held (*links-lock*)
    (clrhash *links*) (clrhash *tokens*) (clrhash *acp-ids*) (clrhash *saved*))
  (setf *roster* +roster+))

(defun agy-start ()
  "Open the MCP endpoint and register the lane; agy itself starts on the
first round that needs it."
  (rotate-log)
  (load-links)
  (load-roster)
  (setf *mcp* (open-mcp))
  (nle:on-stop #'agy-stop)
  (forget-catalog)
  (register-lane)
  (nle:on-stop #'unregister-lane)
  (nle:on-stop #'forget-catalog)
  (unless (command-on-path-p (setting :command))
    (nle:notice (format nil "agy: no ~a on PATH, so agy/ models cannot run; install the Antigravity CLI and sign in with `agy`"
                        (setting :command))
                :level :warning :key +npm+)
    (nle:on-stop (lambda () (nle:notice nil :key +npm+))))
  (unless (gate-runner)
    (let ((py-key (concatenate 'string +npm+ "-python")))
      (nle:notice #+win32 "agy: no python that runs and no powershell on PATH; one is needed by the PreToolUse hook that keeps agy built-ins switched off"
                  #-win32 "agy: no python3/python that runs on PATH; needed by the PreToolUse hook that keeps agy built-ins switched off"
                  :level :warning :key py-key)
      (nle:on-stop (lambda () (nle:notice nil :key py-key))))))

(nle:define-cell agy
  (:section ("agy")
    (:guide "agy is Google's Antigravity CLI, signed in once with `agy` in a terminal: /models lists its models as agy/<model>")
    ("command" :string :default "agy"
     :doc "the Antigravity CLI: a name on PATH or a path")
    ("arguments" :list :default (vector "--disable-telemetry")
     :doc "flags after `agy acp`")
    ("allow_builtin" :list :default (vector "search_web" "update_steps")
     :doc "agy built-in tools the lane lets run; every other built-in is denied, so the lane acts through nodecode's tools")
    ("idle_seconds" :integer :default 900 :min 30
     :doc "how long a round waits for agy's next word before it cancels agy's turn")
    ("handoff_seconds" :integer :default 170 :min 10
     :doc "how long agy's call of a nodecode tool is held open for its result (10 to 175: agy gives up at 180); past it agy ends its turn and gets the result as the next message"))
  (:settings #'read-settings)
  (:start #'agy-start)
  (:hook 'nle::models-catalog-table #'catalog)
  (:hook :credential #'credential)
  (:hook 'nle::configured-provider-inventory #'inventory)
  (:hook 'nle::model-price #'price)
  (:hook 'nle::complete #'side-call)
  (:command "agy" 'agy-command
            :description "Antigravity (agy) lane: status, reset conversation, or restart agy"))
