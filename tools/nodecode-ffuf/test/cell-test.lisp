;;;; cell-test.lisp --- the ffuf cell against a stubbed ffuf CLI.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test installs ffuf or touches the network: every run goes through
;;;; NODECODE-FFUF::*RUN*, a stub that records the command line it was handed
;;;; and answers the JSON lines the test chose.

(in-package #:nodecode.test)

(define-test-slice "ffuf" "FFUF-CELL-" :start nodecode-ffuf:start-cell)

(define-cell-lifecycle-tests "ffuf"
  (:help :ffuf)
  (:command "ffuf")
  (:running
   (is (equal '("ffuf") (nodecode-ffuf::setting :command)) "the section's default command is ffuf on PATH")
   (is (null (nodecode-ffuf::setting :scope)) "the scope is empty until the operator sets it")
   (is (nle::find-tool "ffuf_fuzz") "the tool is registered"))
  (:stopped
   (is (null (nle::find-tool "ffuf_fuzz")) "and stop takes it back"))
  (:refused ("command" 5)
            ("scope" 5)
            ("rate" 0)
            ("threads" 0)
            ("max_time" 0)))

(defvar *ffuf-calls* nil
  "The command lines the stub was handed, newest first.")

(defvar *ffuf-wordlist* nil
  "What the wordlist the last run named held while it ran.")

(defmacro with-ffuf-cli ((&key (out "") (err "") (status 0)
                               (start '(ffuf-start "scope" (vector "app.example.com" "*.example.org"))))
                         &body body)
  "BODY with the cell started by START (a scope by default) and every ffuf
run answered by a stub that records the argv and the wordlist's words."
  `(let* ((*ffuf-calls* nil)
          (*ffuf-wordlist* nil)
          (nodecode-ffuf::*run*
            (lambda (argv)
              (push argv *ffuf-calls*)
              (let ((w (find-if (lambda (word) (eql 0 (search "-w=" word))) argv)))
                (when (and w (probe-file (subseq w 3)))
                  (setf *ffuf-wordlist* (uiop:read-file-lines (subseq w 3)))))
              (values ,out ,err ,status))))
     (with-cell-stop (,start)
       ,@body)))

(defun ffuf-call (arguments)
  "ffuf_fuzz called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "ffuf-call" "ffuf_fuzz" arguments)))

(defun ffuf-wordlist-file ()
  "A real wordlist file for a test => its path."
  (let ((path (uiop:native-namestring (merge-pathnames (format nil "ffuf-test-~d.txt" (random 1000000))
                                                       (uiop:temporary-directory)))))
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (format stream "admin~%backup~%"))
    path))

(deftest ffuf-cell-the-scope-decides-the-target ()
  (with-ffuf-cli (:start (ffuf-start))
    (is (search "scope is empty" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"a\"]}")) "an empty scope refuses every run"))
  (with-ffuf-cli ()
    (is (search "outside" (ffuf-call "{\"url\": \"https://other.example.com/FUZZ\", \"words\": [\"a\"]}")) "a host the scope does not list is refused")
    (is (search "outside" (ffuf-call "{\"url\": \"http://127.0.0.1:8080/FUZZ\", \"words\": [\"a\"]}")) "and so is loopback")
    (is (search "host or port" (ffuf-call "{\"url\": \"https://FUZZ.example.org/\", \"words\": [\"dev\"]}")) "FUZZ never picks the host a request reaches")
    (is (search "host or port" (ffuf-call "{\"url\": \"https://app.example.com:FUZZ/\", \"words\": [\"1\"]}")) "nor its port")
    (is (search "host or port" (ffuf-call "{\"url\": \"https://FUZZ@app.example.com/\", \"words\": [\"x\"]}")) "nor hides in userinfo")
    (is (search "http:// or https://" (ffuf-call "{\"url\": \"ftp://app.example.com/FUZZ\", \"words\": [\"a\"]}")) "the url is http or https")
    (is (null *ffuf-calls*) "and ffuf never ran")
    (ffuf-call "{\"url\": \"https://app.example.com/\", \"words\": [\"dev\"], \"headers\": [\"Host: FUZZ.example.com\"]}")
    (is *ffuf-calls* "a virtual-host run keeps the url on a scoped host and fuzzes the Host header")
    (ffuf-call "{\"url\": \"HTTPS://app.example.com/FUZZ\", \"words\": [\"a\"]}")
    (is (= 2 (length *ffuf-calls*)) "an upper-case scheme is read")))

(deftest ffuf-cell-a-run-builds-its-command-line ()
  (let ((file (ffuf-wordlist-file)))
    (unwind-protect
         (with-ffuf-cli ()
           (ffuf-call (format nil "{\"url\": \"https://app.example.com/FUZZ\", \"wordlist\": ~s}" file))
           (is (equal (list "ffuf" "-u=https://app.example.com/FUZZ" (format nil "-w=~a" file)
                            "-json" "-s" "-noninteractive" "-rate=50" "-t=10" "-maxtime=600")
                      (first *ffuf-calls*)) "JSON lines, silent, no console, and the section's ceilings")
           (ffuf-call (format nil "{\"url\": \"https://app.example.com/FUZZ\", \"wordlist\": ~s, \"extensions\": [\".php\", \".bak\"], \"method\": \"POST\", \"data\": \"q=1\", \"match_codes\": \"200, 301\", \"match_size\": \"100-200\", \"filter_codes\": \"404\", \"filter_size\": \"1234\", \"filter_words\": \"12\", \"filter_lines\": \"3\", \"filter_regex\": \"not found\", \"auto_calibrate\": true, \"recursion_depth\": 2, \"rate\": 5, \"threads\": 2, \"timeout\": 3, \"max_time\": 60}" file))
           (is (equal (list "ffuf" "-u=https://app.example.com/FUZZ" (format nil "-w=~a" file)
                            "-json" "-s" "-noninteractive" "-e=.php,.bak" "-X=POST" "-d=q=1"
                            "-mc=200,301" "-ms=100-200" "-fc=404" "-fs=1234" "-fw=12" "-fl=3" "-fr=not found"
                            "-ac" "-recursion" "-recursion-depth=2" "-rate=5" "-t=2" "-timeout=3" "-maxtime=60")
                      (first *ffuf-calls*)) "every matcher and filter rides its flag as one argument"))
      (delete-file file))))

(deftest ffuf-cell-inline-words-ride-a-temporary-file ()
  (with-ffuf-cli ()
    (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"admin\", \"\", \"login\"]}")
    (is (equal '("admin" "login") *ffuf-wordlist*) "the words were in the file while ffuf ran")
    (let ((w (find-if (lambda (word) (eql 0 (search "-w=" word))) (first *ffuf-calls*))))
      (is (null (probe-file (subseq w 3))) "and the file is gone after"))))

(deftest ffuf-cell-a-bad-call-is-refused-before-anything-runs ()
  (with-ffuf-cli (:start (ffuf-start "scope" (vector "app.example.com") "max_inline_words" 2))
    (is (search "FUZZ where the words go" (ffuf-call "{\"url\": \"https://app.example.com/\", \"words\": [\"a\"]}")) "FUZZ is needed somewhere")
    (is (search "exactly one" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\"}")) "a wordlist or words")
    (is (search "at most 2" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"a\", \"b\", \"c\"]}")) "inline words are bounded")
    (is (search "absolute" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"wordlist\": \"words.txt\"}")) "a wordlist is an absolute path")
    (is (search "does not exist" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"wordlist\": \"/nonexistent/words.txt\"}")) "that exists")
    (is (search "full http" (ffuf-call "{\"url\": \"app.example.com/FUZZ\", \"words\": [\"a\"]}")) "the URL carries its scheme")
    (is (search "line break" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"a\\rb\"]}")) "a word holds no carriage return")
    (is (search "line break" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"a\"], \"headers\": [\"X-A: 1\\r\\nX-B: 2\"]}")) "a header is one line")
    (is (search "ceiling of 50" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"a\"], \"rate\": 1000}")) "a call cannot raise the rate")
    (is (search "ceiling of 600" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"a\"], \"max_time\": 7200}")) "nor the running time")
    (is (search "numbers and ranges" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"a\"], \"filter_codes\": \"404 -o /tmp/x\"}")) "a filter is numbers only")
    (is (search "dash" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"a\"], \"filter_regex\": \"-config=/tmp/x\"}")) "a value never opens with a dash")
    (is (search "ends in FUZZ" (ffuf-call "{\"url\": \"https://app.example.com/FUZZ/x\", \"words\": [\"a\"], \"recursion_depth\": 1}")) "recursion needs FUZZ last")
    (is (null *ffuf-calls*) "and ffuf never ran")
    (is (null (directory (merge-pathnames "nodecode-ffuf-*.txt" (uiop:temporary-directory)))) "and no inline wordlist was left behind")))

(deftest ffuf-cell-header-values-never-reach-the-answer ()
  (with-ffuf-cli (:err "Authorization: Bearer ffuf-visible-6621 rejected")
    (let ((answer (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"a\"], \"headers\": [\"Authorization: Bearer ffuf-visible-6621\", \"X-Probe: FUZZ\", \"X-Key: k1z\", \"Host: app.example.com\"]}")))
      (is (null (search "k1z" answer)) "a value too short to scrub is still masked where the command is shown")
      (is (search "-H=Host: app.example.com" answer) "while a Host value is shown and never scrubbed out of the answer")
      (is (member "-H=Authorization: Bearer ffuf-visible-6621" (first *ffuf-calls*) :test #'equal) "ffuf gets the header")
      (is (null (search "ffuf-visible-6621" answer)) "the answer never carries its value")
      (is (search "-H=X-Probe: FUZZ" answer) "while FUZZ itself is shown"))))

(defparameter *ffuf-lines*
  (format nil "~{~a~%~}"
          (mapcar (lambda (line) (substitute #\" #\' line))
                  '("{'input':{'FFUFHASH':'abc','FUZZ':'YWRtaW4='},'position':1,'status':301,'length':169,'words':5,'lines':8,'content-type':'text/html','redirectlocation':'https://app.example.com/admin/','url':'https://app.example.com/admin','duration':1200}"
                    "{'input':{'FUZZ':'Y2Fmw6k='},'position':2,'status':200,'length':42,'words':3,'lines':1,'redirectlocation':'','url':'https://app.example.com/caf%C3%A9'}"
                    ":: Progress: [2/2]")))
  "Two ffuf -json results, the second word UTF-8, and a stray progress line.")

(deftest ffuf-cell-results-are-read-and-their-words-decoded ()
  (with-ffuf-cli (:out *ffuf-lines*)
    (let ((answer (ffuf-call "{\"url\": \"https://app.example.com/FUZZ\", \"words\": [\"admin\", \"café\"]}")))
      (is (search "2 results" answer) "counted")
      (is (search "301 169B 5w 8l \"admin\" https://app.example.com/admin -> https://app.example.com/admin/" answer) "status, size, words, lines, the decoded word, the URL and the redirect")
      (is (search "200 42B 3w 1l \"café\"" answer) "a UTF-8 word decodes")
      (is (null (search "Progress" answer)) "a line that is not a result is dropped")))
  (is (equal "admin" (nodecode-ffuf::base64-decode "YWRtaW4=")) "base64 decodes")
  (is (null (nodecode-ffuf::base64-decode "not base64!")) "and refuses what is not"))

(deftest ffuf-cell-the-command-and-a-missing-cli ()
  (with-ffuf-cli (:out (format nil "ffuf version: 2.3.0~%"))
    (is (search "2.3.0" (nodecode-ffuf::run-command "" nil)) "the version")
    (is (equal '("ffuf" "-V") (first *ffuf-calls*)) "from ffuf -V"))
  (with-ffuf-cli ()
    (multiple-value-bind (out err status) (nodecode-ffuf::run-cli '("ffuf-not-installed-in-this-image" "-V"))
      (declare (ignore out))
      (is (eql 127 status) "a missing CLI is a shell's 127")
      (is (search "Install ffuf" err) "with the install"))))

(deftest ffuf-cell-the-manual-says-scope ()
  (with-ffuf-cli ()
    (let ((text (cddr (assoc :ffuf nle::*help-topics*))))
      (is (search "ffuf_fuzz" text) "the tool is named")
      (is (search "scope" text) "with the scope rule")
      (is (search "authorized" text) "and whose targets"))))

(deftest ffuf-cell-scrub-ends-when-a-secret-is-inside-the-mark ()
  (is (equal "x [redacted] y" (nodecode-ffuf::scrub "x redacted y" '("redacted"))) "a secret that is the mark itself is replaced once")
  (is (equal "x r[redacted]ted" (nodecode-ffuf::scrub "x redacted" '("edac"))) "and one inside it does not loop"))
